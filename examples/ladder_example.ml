open Md
open Micro
open Ui

let () =
  let book = Depth.create () and traded = At_price.create () in
  Depth.set book ~side:Bid ~price:100 ~size:5;
  Depth.set book ~side:Ask ~price:101 ~size:3;
  let t = Ladder.create ~rows:5 ~group:2 ~traded book in
  Ladder.set_own t ~side:Bid ~price:100 ~size:2;
  At_price.add traded ~side:Buy ~price:101 ~size:4;
  Ladder.sync t;
  assert (Ladder.price t 2 = 100 && Ladder.row_of t 101 = 2);
  assert (Ladder.bid t 2 = 5 && Ladder.ask t 2 = 3);
  assert (Ladder.own_bid t 2 = 2 && Ladder.bought t 2 = 4);
  let v = Ladder.version_of t 2 in
  Depth.set book ~side:Bid ~price:99 ~size:1;
  Ladder.sync t;
  assert (Ladder.bid_cum t 3 = 6 && Ladder.version_of t 2 = v)
