open Tradecaml

type quote = { bid : int; ask : int; bids : int; asks : int }
type rule = { limit : int; thin : int; lean : int }

(* As in examples/sweep.ml, join a queue only if it is at least [thin] %
   of the opposite queue. Raise that bar for each lot already held. *)
let maker { limit; thin; lean } =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask; bids; asks } = Blind.Past.seen past in
    let held = Blind.Past.position past in
    let join size other position =
      position < limit && size > 0 && 100 * size >= (thin + lean * position) * other
    in
    #( (if join bids asks held then bid else Blind.no_bid),
       if join asks bids (-held) then ask else Blind.no_ask ))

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

(* Mark each position at the price to close it, just as Result.worth does.
   Log.event still counts from the open when we test the afternoon. *)
let line quotes log ~first ~length =
  let module Log = Blind.Log in
  let trade = ref 0 and held = ref 0 and cash = ref 0 and last = ref 0 in
  Array.init length (fun i ->
      let event_id = first + i in
      while !trade < Log.length log && Log.event log !trade = event_id do
        let qty = match Log.side log !trade with Buy -> 1 | Sell -> -1 in
        last := Log.price log !trade;
        held := !held + qty;
        cash := !cash - qty * !last;
        incr trade
      done;
      let q = quotes.(event_id) in
      let mark = if !held > 0 then q.bid else q.ask in
      let mark = if mark = Blind.no_bid || mark = Blind.no_ask then !last else mark in
      !cash + !held * mark)

(* The rejected array read never runs. Blind cannot tell where an immutable
   list came from. Deliberately capture the next quote, one event
   ahead, and pull a quote just before that side moves against us. *)
let dishonest (quotes : quote array) =
  let future = List.tl (Array.to_list quotes) in
  let open Pure in
  Blind.strategy ~start:(fun () -> ref future) (fun remaining past ->
    let q = Blind.Past.seen past and held = Blind.Past.position past in
    match !remaining with
    | [] -> #(Blind.no_bid, Blind.no_ask)
    | next :: rest ->
        remaining := rest;
        #( (if held < 3 && next.bid >= q.bid then q.bid else Blind.no_bid),
           if held > -3 && next.ask <= q.ask then q.ask else Blind.no_ask ))

let comparison (recorder, quotes) =
  let day = Blind.finish recorder in
  let replay strategy =
    let log = Blind.Log.create () in
    ignore (Blind.run ~log day ~delay:0 ~post_only:true strategy);
    line quotes log ~first:0 ~length:(Blind.Day.length day)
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
  ignore (run ~log day rule);
  line day.quotes log ~first:0 ~length:noon

let test day rule =
  match Once.take day.afternoon with
  | None -> None
  | Some afternoon ->
      let log = Blind.Log.create () in
      let result = Blind.test ~log afternoon ~delay:0 ~post_only:true (maker rule) in
      Some (result, line day.quotes log ~first:noon ~length:noon)
