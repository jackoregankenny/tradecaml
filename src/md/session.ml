type status =
  | Stopped
  | Connecting
  | Syncing
  | Live
  | Stale
  | Waiting of { until : float; reason : string }
  | Failed of string

type clock = {
  now : unit -> float;
  after : float -> (unit -> unit) -> (unit -> unit);
  random : unit -> float;
}

type link = {
  opened : unit -> unit;
  closed : string -> unit;
  heard : unit -> unit;
  book : (Resync.t -> unit) -> unit;
  trades : (Trades.t -> unit) -> unit;
}

type venue = {
  connect : link -> (unit -> unit);
  snapshot : (((Resync.t -> unit) -> unit) -> (string -> unit) -> (unit -> unit)) option;
}

(* Each slot owns at most one job. Invalidate before invoking foreign
   cleanup: even disconnect can call back. Nested events wait until the
   current event (in particular, installation of its cleanup) returns. *)
type job = { mutable valid : bool; mutable cancel : unit -> unit }
type slot = job ref

let empty () = ref { valid = false; cancel = ignore }

type t = {
  clock : clock;
  venue : venue;
  feed : Resync.t;
  tape : Trades.t;
  retry : Retry.policy;
  stale_after : float;
  snapshot_timeout : float;
  connection : slot;
  silence : slot;
  deadline : slot;
  request : slot;
  reconnect : slot;
  mutable attempt : int;
  mutable last_heard : float;
  mutable live_since : float;
  mutable state : status;
  mutable observer : status -> unit;
  mutable busy : bool;
  events : (unit -> unit) Queue.t;
}

let create ?(retry = Retry.default) ?(stale_after = 15.) ?(snapshot_timeout = 10.) clock venue ~depth ~tape =
  let duration x = Float.is_finite x && x > 0. in
  if not (duration stale_after && duration snapshot_timeout) then
    invalid_arg "Session.create: expected finite positive durations";
  { clock; venue; feed = Resync.create depth; tape; retry; stale_after; snapshot_timeout;
    connection = empty (); silence = empty (); deadline = empty (); request = empty (); reconnect = empty ();
    attempt = 0; last_heard = 0.; live_since = 0.; state = Stopped; observer = ignore;
    busy = false; events = Queue.create () }

let dispatch t f =
  if t.busy then Queue.add f t.events
  else begin
    t.busy <- true;
    f ();
    while not (Queue.is_empty t.events) do (Queue.take t.events) () done;
    t.busy <- false
  end

let cancel slot =
  let job = !slot in
  job.valid <- false;
  let cleanup = job.cancel in
  job.cancel <- ignore;
  cleanup ()

let install slot register =
  cancel slot;
  let job = { valid = true; cancel = ignore } in
  slot := job;
  job.cancel <- register job

let later t slot delay f =
  install slot (fun job ->
      t.clock.after delay (fun () ->
          dispatch t (fun () ->
              if job.valid then (cancel slot; f ()))))

let on_status t f = t.observer <- f

let publish t state =
  if t.state != state then begin
    t.state <- state;
    (match state with Live -> t.live_since <- t.clock.now () | _ -> ());
    try t.observer state with _ -> ()
  end

let stale_at t = t.last_heard +. t.stale_after
let silent t = t.clock.now () >= stale_at t

let status t =
  match t.state with
  | (Connecting | Syncing | Live) when silent t -> Stale
  | Live when not (!(t.connection).valid && Resync.synced t.feed) -> Syncing
  | state -> state

let disconnect t =
  !(t.connection).valid <- false;
  cancel t.silence;
  cancel t.deadline;
  cancel t.request;
  cancel t.connection;
  Resync.reset t.feed

let stop t =
  !(t.connection).valid <- false;
  !(t.reconnect).valid <- false;
  dispatch t (fun () ->
      cancel t.reconnect;
      disconnect t;
      publish t Stopped)

let reason = function
  | Failure s | Invalid_argument s -> s
  | exn -> Obj.Extension_constructor.(name (of_val exn))

let delay t attempt = Retry.delay t.retry ~attempt ~rand:(t.clock.random ())
let successor n = if n < max_int then n + 1 else n

(* A single alarm follows the moving deadline. A busy stream never needs
   to cancel or allocate a timer per message. *)
let rec watch t fail =
  let now = t.clock.now () and stale = stale_at t in
  if now < stale then
    later t t.silence (stale -. now) (fun () -> watch t fail)
  else begin
    publish t Stale;
    let left = stale +. t.stale_after -. now in
    if left <= 0. then fail "silent connection"
    else later t t.silence left (fun () -> watch t fail)
  end

let make_link t connection fail =
  let opened = ref false in
  let receive f = dispatch t (fun () -> if connection.valid then f ()) in
  let refresh () =
    if silent t then publish t Stale
    else if Resync.synced t.feed then publish t Live
    else publish t Syncing
  in
  let decode f arg =
    try f arg with exn -> fail (reason exn)
  in
  let rec request fetch attempt =
    install t.request (fun pending ->
        let once f =
          receive (fun () -> if pending.valid then (cancel t.request; f ()))
        in
        let reply image =
          once (fun () ->
              decode image t.feed;
              if connection.valid then
                if Resync.synced t.feed then synced ()
                else if Retry.give_up t.retry ~attempt then fail "snapshot did not sync"
                else later t t.request (delay t attempt) (fun () -> request fetch (successor attempt)))
        in
        try fetch reply (fun s -> once (fun () -> fail s))
        with exn -> fail (reason exn); ignore)
  and synced () =
    cancel t.deadline;
    cancel t.request;
    refresh ()
  in
  let sync () =
    if Resync.synced t.feed then synced ()
    else begin
      refresh ();
      (* One deadline for the entire gap. New diffs and inadequate
         snapshots must not keep an unsynchronised link alive forever. *)
      if connection.valid && not !(t.deadline).valid then begin
        later t t.deadline t.snapshot_timeout (fun () -> fail "snapshot timeout");
        match t.venue.snapshot with None -> () | Some fetch -> request fetch 0
      end
    end
  in
  let activity f =
    receive (fun () ->
        if !opened then begin
          let now = t.clock.now () in
          (match t.state with
           | Live when now >= stale_at t -> publish t Stale
           | Live when now -. t.live_since >= t.stale_after -> t.attempt <- 0
           | _ -> ());
          if connection.valid then begin
            t.last_heard <- now;
            f ()
          end
        end)
  in
  { opened = (fun () ->
        receive (fun () ->
            if not !opened then begin
              opened := true;
              t.last_heard <- t.clock.now ();
              sync ()
            end));
    closed = (fun s -> receive (fun () -> fail s));
    heard = (fun () -> activity refresh);
    book = (fun f -> activity (fun () -> decode f t.feed; if connection.valid then sync ()));
    trades = (fun f -> activity (fun () -> decode f t.tape; if connection.valid then refresh ())) }

let rec connect t =
  install t.connection (fun connection ->
      let fail reason =
        if connection.valid then begin
          disconnect t;
          if Retry.give_up t.retry ~attempt:t.attempt then publish t (Failed reason)
          else begin
            let wait = delay t t.attempt in
            t.attempt <- successor t.attempt;
            later t t.reconnect wait (fun () -> connect t);
            publish t (Waiting { until = t.clock.now () +. wait; reason })
          end
        end
      in
      t.last_heard <- t.clock.now ();
      publish t Connecting;
      if not connection.valid then ignore
      else begin
        watch t fail;
        let link = make_link t connection fail in
        try t.venue.connect link with exn -> fail (reason exn); ignore
      end)

let start t =
  dispatch t (fun () ->
      match t.state with
      | Stopped | Failed _ -> t.attempt <- 0; connect t
      | Connecting | Syncing | Live | Stale | Waiting _ -> ())
