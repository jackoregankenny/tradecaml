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
