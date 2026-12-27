module Iarray = Stdlib_stable.Iarray
module TLS = Domain.Safe.TLS

let count = Multicore.max_domains
let nested = TLS.new_key (fun () -> false)

(* The caller works too. Only it waits, and only the last helper wakes it. *)
let run workers (work : unit -> unit @ portable) =
  let mutex = Mutex.create () and finished = Condition.create () in
  let left = Atomic.make 0 in
  let trace = Printexc.backtrace_status () in
  let finish () =
    Mutex.protect mutex (fun () ->
      if Atomic.fetch_and_add left (-1) = 1 then Condition.signal finished)
  in
  let worker @ portable = fun () ->
    Fun.protect ~finally:finish (fun () ->
      Printexc.record_backtrace trace;
      TLS.set nested true;
      work ())
  in
  let here = Multicore.current_domain () in
  for k = 1 to workers - 1 do
    let domain = (here + k) mod count () in
    Atomic.incr left;
    (* If a thread cannot start, the others take its share. *)
    match Multicore.spawn_on ~domain worker () with
    | Spawned -> ()
    | Failed _ | exception Sys_error _ -> Atomic.decr left
  done;
  work ();
  Mutex.protect mutex (fun () ->
    while Atomic.get left > 0 do Condition.wait finished mutex done)

type 'a outcome = Pending | Done of 'a | Raised of exn * Printexc.raw_backtrace

let parallel (type a : value mod portable contended) (type b : value mod portable contended)
    workers (f : a -> b @ portable) (xs : a array) =
  let n = Array.length xs in
  let inputs = Iarray.of_array xs in
  let results : b outcome Atomic.t iarray = Iarray.init n (fun _ -> Atomic.make Pending) in
  (* Claims and cancellation share one counter. No claim after a failure
     can return an index below [n]. *)
  let next = Atomic.make_contended 0 in
  let rec work @ portable = fun () ->
    let i = Atomic.fetch_and_add next 1 in
    if i < n then
      match f (Iarray.get inputs i) with
      | result ->
          Atomic.set (Iarray.get results i) (Done result);
          work ()
      | exception exn ->
          Atomic.set next n;
          Atomic.set (Iarray.get results i) (Raised (exn, Printexc.get_raw_backtrace ()))
  in
  run workers work;
  (* Every index before the first failure was claimed and has finished. *)
  Array.init n (fun i ->
    match Atomic.get (Iarray.get results i) with
    | Done result -> result
    | Raised (exn, trace) -> Printexc.raise_with_backtrace exn trace
    | Pending -> assert false)

let map ~cores f xs =
  if cores < 1 then invalid_arg "Cores.map: cores must be positive";
  if TLS.get nested then Array.map f xs
  else begin
    TLS.set nested true;
    Fun.protect ~finally:(fun () -> TLS.set nested false) (fun () ->
      let workers = min cores (Array.length xs) in
      if workers <= 1 || count () = 1 then Array.map f xs
      else parallel (min workers (count ())) f xs)
  end
