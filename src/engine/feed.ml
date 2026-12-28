(* Data feeds: where a chart gets its bars.

   A feed answers two questions, asynchronously: "the [count] bars of this
   symbol and interval before time T" (history, paged backwards as the user
   scrolls left) and "tell me about trades as they happen" (live). A
   session drives one model from a feed: it loads the latest page, fetches
   older pages when the view nears the left edge, drops answers that
   arrive after the user switched symbol or interval, and folds live trades
   into the forming bar.

   No timers or promises here: feeds take callbacks, and the synthetic
   feed is given its clock and scheduler, so all of this runs headless. *)

type symbol = { name : string; description : string }

type live = {
  trade_with_side : side:Md.Trades.side -> time:float -> price:float -> volume:float -> unit;
  trade : time:float -> price:float -> volume:float -> unit;
  bar : time:float -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit;
}

type t = {
  symbols : symbol list;
  history :
    symbol:string -> interval:Interval.t -> before:float -> count:int -> (Bars.t -> unit) -> unit;
      (* the last [count] bars strictly before [before], oldest first;
         fewer than [count] means there are no more *)
  subscribe : symbol:string -> interval:Interval.t -> live -> unit -> unit;
      (* live trades or bar updates; returns the unsubscribe function *)
}

(* Copy of bars [i, j). *)
let slice b i j =
  let out = Bars.create () in
  for k = i to j - 1 do
    Bars.append out ~time:(Bars.time b k) ~open_:(Bars.open_ b k) ~high:(Bars.high b k)
      ~low:(Bars.low b k) ~close:(Bars.close b k) ~volume:(Bars.volume b k)
  done;
  out

(* ---- Synthetic feed ---- *)

let find key l = List.find_opt (fun (k, _) -> String.equal k key) l |> Option.map snd

let seed_of name =
  let h = ref 7 in
  String.iter (fun c -> h := ((!h * 31) + Char.code c) land 0x3fffffff) name;
  Int32.of_int (!h lor 1)

(* Per symbol: one-minute history ending at [now] (weekends skipped), and
   coarser intervals resampled from it on demand. Live trades extend the
   one-minute bars, so switching interval keeps what formed meanwhile. *)
let synthetic ?(minutes = 200_000) ?(trade_every = 0.25) ?(trade_step = 5.) ~now ~defer ~every
    (symbols : (symbol * float) list) =
  let base = ref [] and derived = ref [] in
  let minute_bars name =
    match find name !base with
    | Some b -> b
    | None ->
        let p0 = match List.find_opt (fun (s, _) -> String.equal s.name name) symbols with
          | Some (_, p) -> p | None -> 100. in
        (* Weekdays only: about 7/5 calendar time per minute of bars. *)
        let start = Interval.bar_start (Minutes 1) (now -. (float_of_int minutes *. 60. *. 7. /. 5.)) in
        let b = Gen.bars ~seed:(seed_of name) ~start ~step:60. ~p0 minutes in
        base := (name, b) :: !base;
        b
  in
  let bars_for name interval =
    match interval with
    | Interval.Minutes 1 -> minute_bars name
    | _ -> (
        let key = name ^ "/" ^ Interval.label interval in
        match find key !derived with
        | Some b -> b
        | None ->
            let b = Interval.resample interval (minute_bars name) in
            derived := (key, b) :: !derived;
            b)
  in
  let history ~symbol ~interval ~before ~count k =
    let b = bars_for symbol interval in
    let j = if before = infinity then Bars.length b else Bars.index_at_or_after b before in
    let page = slice b (Int.max 0 (j - count)) j in
    defer (fun () -> k page)
  in
  let subscribe ~symbol ~interval:_ (live : live) =
    let b = minute_bars symbol in
    let r = Gen.rng (Int32.add (seed_of symbol) 99l) in
    (* Simulated time: each trade is [trade_step] seconds after the last.
       A symbol without history has nothing to continue from: no trades. *)
    let clock = ref (if Bars.length b = 0 then neg_infinity else Bars.last_time b) in
    let active = ref true in
    let cancel = every trade_every (fun () ->
        if !active && Bars.length b > 0 then begin
        clock := Float.max !clock (Bars.last_time b) +. trade_step;
        let time = !clock in
        let price = Gen.tick r ~last:(Bars.last_close b) ~vol:0.0004 in
        let volume = Float.round (1. +. (Gen.next r *. 40.)) in
        let minute = Interval.bar_start (Minutes 1) time in
        if minute > Bars.last_time b then begin
          Bars.append b ~time:minute ~open_:price ~high:price ~low:price ~close:price ~volume
        end
        else Bars.tick b ~price ~volume;
        (* A tick changes the forming bar of every coarser interval too. *)
        if not (List.is_empty !derived) then
          derived := List.filter (fun (k, _) -> not (String.starts_with ~prefix:(symbol ^ "/") k)) !derived;
        live.trade ~time ~price ~volume
        end)
    in
    fun () -> active := false; cancel ()
  in
  { symbols = List.map fst symbols; history; subscribe }

(* Fictional agrichem symbols for the synthetic feed, with starting prices. *)
let samples =
  [ ({ name = "UREA"; description = "Granular urea · synthetic" }, 380.);
    ({ name = "DAP"; description = "Diammonium phosphate · synthetic" }, 560.);
    ({ name = "AMMONIA"; description = "Ammonia · synthetic" }, 450.);
    ({ name = "POTASH"; description = "Potash (MOP) · synthetic" }, 310.);
    ({ name = "GLYPHO"; description = "Glyphosate technical · synthetic" }, 4200.) ]

(* ---- Session ---- *)

type event =
  | Loading  (** a symbol or interval was requested *)
  | Loaded  (** its latest bars replaced the model's data *)
  | Prepended of int  (** older bars were added on the left *)
  | Live  (** a live trade changed or added the last bar *)

type session = {
  feed : t;
  on_trade : side:Md.Trades.side -> time:float -> price:float -> volume:float -> unit;
  model : Model.t;
  page : int;
  mutable symbol : string;
  mutable interval : Interval.t;
  mutable gen : int;  (* bumped on every load; answers for older ones are dropped *)
  mutable loading : bool;
  mutable exhausted : bool;  (* no older history *)
  mutable unsubscribe : unit -> unit;
  mutable on_event : event -> unit;
}

let session ?(page = 2000) ?(on_trade = fun ~side:_ ~time:_ ~price:_ ~volume:_ -> ()) feed model =
  { feed; on_trade; model; page; symbol = ""; interval = Minutes 1; gen = 0; loading = false;
    exhausted = false; unsubscribe = ignore; on_event = ignore }

let symbol s = s.symbol
let interval s = s.interval
let loading s = s.loading
let exhausted s = s.exhausted
let set_on_event s f = s.on_event <- f

let last_time b = if Bars.length b = 0 then neg_infinity else Bars.last_time b

(* A bar as the feed has it now: the forming bar's new values, or the next
   bar. Older bars are ignored. *)
let bar s ~time ~open_ ~high ~low ~close ~volume =
  match Model.data s.model with
  | Model.Bars b ->
      let last = last_time b in
      if time > last then begin
        Model.append_bar s.model ~time ~open_ ~high ~low ~close ~volume;
        s.on_event Live
      end
      else if time = last then begin
        Bars.set b (Bars.length b - 1) ~open_ ~high ~low ~close ~volume;
        s.on_event Live
      end
  | Model.Line _ -> ()

(* A trade: into the forming bar, or opening the next one. [on_trade] may
   load something else, and this trade must not reach its bars. *)
let trade s ~side ~time ~price ~volume =
  match Model.data s.model with
  | Model.Bars b ->
      let start = Interval.bar_start s.interval time in
      let last = last_time b in
      if start >= last then begin
        let gen = s.gen in
        s.on_trade ~time ~price ~volume ~side;
        if s.gen = gen then begin
          if start > last then
            Model.append_bar s.model ~time:start ~open_:price ~high:price ~low:price ~close:price ~volume
          else Model.tick s.model ~price ~volume;
          s.on_event Live
        end
      end
  | Model.Line _ -> ()

let close s =
  let unsubscribe = s.unsubscribe in
  s.gen <- s.gen + 1;
  s.unsubscribe <- ignore;
  unsubscribe ()

(* The feed and [on_event] are the caller's code, and may load something else
   or close the session before they return. Check [current] after each one. *)
let load s ~symbol ~interval =
  close s;
  let g = s.gen in
  let current () = g = s.gen in
  s.symbol <- symbol;
  s.interval <- interval;
  s.loading <- true;
  s.exhausted <- false;
  s.on_event Loading;
  let trade_with_side ~side ~time ~price ~volume =
    if current () then trade s ~time ~price ~volume ~side
  in
  let live =
    { trade_with_side; trade = trade_with_side ~side:Unknown;
      bar =
        (fun ~time ~open_ ~high ~low ~close ~volume ->
          if current () then bar s ~time ~open_ ~high ~low ~close ~volume) }
  in
  let subscribe () =
    let unsubscribe = s.feed.subscribe ~symbol ~interval live in
    if current () then s.unsubscribe <- unsubscribe else unsubscribe ()
  in
  let loaded b =
    s.loading <- false;
    s.exhausted <- Bars.length b < s.page;
    Model.set_data s.model (Model.Bars b);
    s.on_event Loaded;
    if current () then subscribe ()
  in
  if current () then
    s.feed.history ~symbol ~interval ~before:infinity ~count:s.page (fun b -> if current () then loaded b)

(* Fetch an older page once the view's left edge is within a screen of the
   first bar. Cheap to call every frame. *)
let backfill s =
  if not (s.loading || s.exhausted) then
    match Model.data s.model with
    | Model.Bars b when Bars.length b > 0 ->
        let v = Model.view s.model in
        if v.x0 < View.span_x v then begin
          s.loading <- true;
          let g = s.gen in
          s.feed.history ~symbol:s.symbol ~interval:s.interval ~before:(Bars.first_time b)
            ~count:s.page (fun older ->
              if g = s.gen then begin
                s.loading <- false;
                let k = Bars.length older in
                if k < s.page then s.exhausted <- true;
                if k > 0 then begin
                  Model.prepend_bars s.model older;
                  s.on_event (Prepended k)
                end
              end)
        end
    | _ -> ()
