(* Parsed fields for a small market covered in full by the REST image.
   Rebase large ids to one int range per connection before this point.
   https://github.com/binance/binance-spot-api-docs/blob/master/web-socket-streams.md#how-to-manage-a-local-order-book-correctly
   https://github.com/binance/binance-spot-api-docs/blob/master/web-socket-streams.md#trade-streams *)
open Md

type levels = (string * string) list
type diff = { first : int (* U *); u : int; b : levels; a : levels }
type image = { lastUpdateId : int; bids : levels; asks : levels }
type trade = { time_ms : float (* T *); p : string; q : string; m : bool }

type t = {
  instrument : Instrument.t;
  link : Session.link;
  ranges : (int * int) Queue.t;
}

let subscribe instrument link = { instrument; link; ranges = Queue.create () }

let apply t book bids asks =
  let level side (p, q) =
    Resync.level book side ~price:(Instrument.to_ticks t.instrument (float_of_string p))
      ~size:(Instrument.to_lots t.instrument (float_of_string q))
  in
  List.iter (level Bid) bids;
  List.iter (level Ask) asks;
  Resync.commit book

let depth t { first; u; b; a } =
  t.link.book (fun book ->
      if first > u then failwith "reversed range";
      if Resync.synced book then begin
        let prev = Resync.seq book in
        if u > prev && first > prev + 1 then failwith "depth gap"
      end
      else begin
        (* Resync holds the levels. Keep just the ranges for the stricter
           initial bridge, with the same bound as its message buffer. *)
        if Queue.length t.ranges >= 4096 then failwith "bridge buffer full";
        Queue.add (first, u) t.ranges
      end;
      Resync.diff book ~first ~last:u;
      apply t book b a)

let snapshot t { lastUpdateId = seq; bids; asks } book =
  (* The REST reply can beat the very first diff. Leave the book waiting
     then, or when S < initial U (even U - 1). Of the events with u > S,
     the first must contain S. No survivors means the image covers all. *)
  let bridges () =
    match Seq.find (fun (_, u) -> u > seq) (Queue.to_seq t.ranges) with
    | None -> true
    | Some (first, _) -> first <= seq
  in
  match Queue.peek_opt t.ranges with
  | Some (initial, _) when initial <= seq && bridges () ->
      Resync.snapshot book ~seq;
      apply t book bids asks;
      if Resync.synced book then Queue.clear t.ranges
  | _ -> ()

let trade t { time_ms; p; q; m } =
  t.link.trades (fun tape ->
      (* m means the buyer was maker. *)
      Trades.append tape ~time:(time_ms /. 1000.) ~price:(float_of_string p) ~size:(float_of_string q)
        ~side:(if m then Sell else Buy))
