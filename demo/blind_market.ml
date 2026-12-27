open Tradecaml

type quote = { bid : int; ask : int; bids : int; asks : int }
type rule = { limit : int; thin : int; lean : int }

(* As in examples/sweep.ml, join a queue only if it is at least [thin] %
   of the opposite queue. Raise that bar for each lot already held. With no
   delay a cancel can't be too late, so the position alone keeps the limit. *)
let maker { limit; thin; lean } =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask; bids; asks } = Blind.Past.seen past in
    let held = Blind.Past.position past in
    let join size other position =
      position < limit && size > 0 && 100 * size >= (thin + lean * position) * other
    in
    #{ bid; bid_size = (if join bids asks held then 1 else 0);
       ask; ask_size = (if join asks bids (-held) then 1 else 0) })

(* Compress a simulated day to one event every two seconds, 09:00–15:00.
   Keep the quotes outside the strategy for marking positions on the chart. *)
let noon = 5400

let record seed =
  let market = Hindsight_market.create ~seed () in
  let recorder = Blind.Recorder.create market.history and book = market.book in
  let quotes = Array.make (2 * noon) { bid = 0; ask = 0; bids = 0; asks = 0 } in
  let next = ref 0 in
  (* Let the page yield between batches of events. *)
  fun () ->
    let stop = min (Array.length quotes) (!next + 256) in
    for time = !next to stop - 1 do
      Hindsight_market.step market;
      let bid = Lob.best_bid book and ask = Lob.best_ask book in
      let quote = { bid; ask; bids = Lob.depth book Buy bid; asks = Lob.depth book Sell ask } in
      Blind.Recorder.see recorder ~time quote;
      quotes.(time) <- quote
    done;
    next := stop;
    if stop = Array.length quotes then Some (recorder, quotes) else None

(* Mark at the touch during the day and use the exact closing trade at the end.
   Log.event still counts from the open when we test the afternoon. *)
let line quotes log result ~first ~length =
  let module Log = Blind.Log in
  let trade = ref 0 and held = ref 0 and cash = ref 0 and last = ref 0 in
  Array.init length (fun i ->
      let event_id = first + i in
      while !trade < Log.length log && Log.event log !trade = event_id do
        let lots = Log.lots log !trade in
        let qty = match Log.side log !trade with Buy -> lots | Sell -> -lots in
        last := Log.price log !trade;
        held := !held + qty;
        cash := !cash - qty * !last;
        incr trade
      done;
      let q = quotes.(event_id) in
      let mark = if !held > 0 then q.bid else q.ask in
      let mark = if mark = Blind.no_bid || mark = Blind.no_ask then !last else mark in
      if i + 1 = length then Blind.Result.worth result else !cash + !held * mark)

(* The rejected array read never runs, but Blind can't tell where an immutable
   list came from. So capture the quotes from one minute on, and join a side
   only if its price won't have moved against us by then. *)
let minute = 30

let dishonest (quotes : quote array) =
  let later = Array.(to_list (sub quotes minute (length quotes - minute))) in
  let open Pure in
  Blind.strategy ~start:(fun () -> ref later) (fun later past ->
    let now = Blind.Past.seen past and held = Blind.Past.position past in
    match !later with
    | [] -> #{ bid = Blind.no_bid; bid_size = 0; ask = Blind.no_ask; ask_size = 0 }
    | soon :: rest ->
        later := rest;
        #{ bid = now.bid; bid_size = (if held < 3 && soon.bid >= now.bid then 1 else 0);
           ask = now.ask; ask_size = (if held > -3 && soon.ask <= now.ask then 1 else 0) })

let comparison (recorder, quotes) =
  let day = Blind.finish recorder in
  let replay strategy =
    let log = Blind.Log.create () in
    let result = Blind.run ~log day ~delay:0 ~post_only:true strategy in
    line quotes log result ~first:0 ~length:(Blind.Day.length day)
  in
  replay (maker { limit = 3; thin = 0; lean = 0 }), replay (dishonest quotes)

(* A click handler can run many times. Only exchange can read this box,
   and it empties it in the same operation. The ordinary Atomic signatures
   would lose [unique once], so keep these two primitives private. *)
module Once : sig
  type 'a t
  val create : 'a @ unique once -> 'a t
  val take : 'a t -> 'a option @ unique once
end = struct
  type 'a t = 'a option Atomic.t
  external make : 'a option @ unique once -> 'a t = "%makemutable"
  external exchange : 'a t -> 'a option @ unique once -> 'a option @ unique once = "%atomic_exchange"
  let create (x @ unique once) = make (Some x)
  let take box = exchange box None
end

type day = {
  quotes : quote array;
  morning : quote Blind.Day.t;
  afternoon : quote Blind.Sealed.t Once.t;
}

let create (recorder, quotes) =
  let #(morning, afternoon) = Blind.split recorder ~from:noon in
  { quotes; morning; afternoon = Once.create afternoon }

let run ?log day rule =
  Blind.run ?log day.morning ~delay:0 ~post_only:true (maker rule)

let morning day rule =
  let log = Blind.Log.create () in
  let result = run ~log day rule in
  line day.quotes log result ~first:0 ~length:noon

let test day rule =
  match Once.take day.afternoon with
  | None -> None
  | Some afternoon ->
      let log = Blind.Log.create () in
      let result = Blind.test ~log afternoon ~delay:0 ~post_only:true (maker rule) in
      Some (result, line day.quotes log result ~first:noon ~length:noon)

(* One more day, a step at a time so the page can yield: find the best of
   [rules] that morning, then test it that afternoon. *)
let trial seed rules =
  let batch = record seed in
  let day = ref None and tried = ref 0 and best = ref 0 and most = ref min_int in
  fun () ->
    match !day with
    | None -> day := Option.map create (batch ()); None
    | Some day when !tried < Array.length rules ->
        let profit = Blind.Result.worth (run day rules.(!tried)) in
        if profit > !most then begin
          most := profit;
          best := !tried
        end;
        incr tried;
        None
    | Some day ->
        test day rules.(!best) |> Option.map (fun (result, _) -> !most, Blind.Result.worth result)
