open Md

let () =
  (* A, locate 7, timestamp 42 ns. Order 9 bids for 100 shares at $12.34. *)
  let frame =
    "\x00\x24A\x00\x07\x00\x00\x00\x00\x00\x00\x00\x2a\
     \x00\x00\x00\x00\x00\x00\x00\x09B\x00\x00\x00\x64TEST    \x00\x01\xe2\x08"
  in
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (String.length frame) in
  String.iteri (fun i c -> data.{i} <- c) frame;
  let m = Itch.create data in
  assert (Itch.decode m ~off:0 = Message);
  assert (Itch.kind m = 'A' && Itch.locate m = 7 && Itch.timestamp m = 42);
  assert (Itch.side m = 'B' && Itch.next m = String.length frame);
  let b = Orders.create () in
  Orders.add b ~id:(Itch.order_id m) ~side:Bid ~price:(Itch.price m) ~qty:(Itch.qty m) ~born:1;
  assert (Orders.price b 9 = 123_400 && Depth.size (Orders.depth b) Bid 123_400 = 100);
  Orders.reduce b ~id:9 ~qty:25;
  assert (Orders.born b 9 = 1 && Orders.qty b 9 = 75);
  Orders.replace b ~id:9 ~new_id:10 ~price:123_500 ~qty:50 ~born:2;
  assert (Orders.born b 10 = 2 && not (Orders.mem b 9));
  assert (Depth.best_bid (Orders.depth b) = 123_500);
  Orders.execute b ~id:10 ~qty:50;
  assert (Depth.count (Orders.depth b) Bid = 0)
