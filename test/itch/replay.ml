(* Shared input and dispatch for the data check and benchmark. *)
open Md

let name = "itch/12302019.head.itch"
let path () = Testdata.path name
let with_file f = Testdata.with_file name ~fetch:"itch-head" f

let map path =
  In_channel.with_open_bin path (fun ic ->
      Unix.map_file (Unix.descr_of_in_channel ic) Bigarray.char Bigarray.c_layout false [| -1 |]
      |> Bigarray.array1_of_genarray)

let[@zero_alloc] apply b m born =
  match Itch.kind m with
  | 'A' | 'F' ->
      let side = match Itch.side m with 'B' -> Depth.Bid | 'S' -> Ask | _ -> invalid_arg "bad side" in
      Orders.add b ~id:(Itch.order_id m) ~side ~price:(Itch.price m) ~qty:(Itch.qty m) ~born
  | 'E' | 'C' -> Orders.execute b ~id:(Itch.order_id m) ~qty:(Itch.qty m)
  | 'X' -> Orders.reduce b ~id:(Itch.order_id m) ~qty:(Itch.qty m)
  | 'D' -> Orders.remove b ~id:(Itch.order_id m)
  | 'U' -> Orders.replace b ~id:(Itch.order_id m) ~new_id:(Itch.new_id m) ~price:(Itch.price m) ~qty:(Itch.qty m) ~born
  | _ -> ()

(* Report one message to a Hindsight record as well as the book. Each book
   message is an event, so an order's birth is the event that placed it.
   C trades an order away from its own limit, but only after everyone with a
   better limit, so its limit is what matters. P is hidden and names no side. *)
let record h b m =
  let side = function Depth.Bid -> Hindsight.Buy | Ask -> Sell in
  let rested id = Hindsight.rested h ~side:(side (Orders.side b id)) ~price:(Orders.price b id) in
  match Itch.kind m with
  | 'A' | 'F' | 'E' | 'C' | 'X' | 'D' | 'U' | 'Q' as kind ->
      let event = Hindsight.begin_event h in
      if kind = 'E' || kind = 'C' then begin
        let id = Itch.order_id m in
        Hindsight.executed h ~side:(side (Orders.side b id)) ~price:(Orders.price b id) ~born:(Orders.born b id)
      end;
      apply b m event;
      (match kind with
       | 'A' | 'F' -> rested (Itch.order_id m)
       | 'U' -> rested (Itch.new_id m)
       | 'Q' when Itch.qty m > 0 -> Hindsight.crossed h ~price:(Itch.price m)
       | _ -> ());
      let d = Orders.depth b in
      Hindsight.touch h ~bid:(Depth.best_bid d) ~ask:(Depth.best_ask d)
  | _ -> ()
