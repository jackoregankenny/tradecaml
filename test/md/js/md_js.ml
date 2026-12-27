open Md

let check name ok = if not ok then (print_endline ("FAIL " ^ name); exit 1)

let () =
  check "32-bit ints" (max_int = 2_147_483_647);
  let i = Instrument.make ~symbol:"X" ~tick:1. () and p = max_int lsr 2 in
  check "inclusive tick and lot limits"
    (Instrument.to_ticks i (float_of_int p) = p && Instrument.to_lots i (float_of_int (-p)) = -p)

let () =
  let d = Depth.create ~max_span:4 () and p = max_int lsr 2 in
  Depth.set d ~side:Bid ~price:(-p) ~size:1;
  Depth.set d ~side:Bid ~price:p ~size:max_int;
  check "full price jump" (Depth.next d Bid max_int = p && Depth.dropped d = 1);
  Depth.set d ~side:Bid ~price:(p - 1) ~size:1;
  check "sum overflow" (match Depth.cum d Bid 2 with _ -> false | exception Invalid_argument _ -> true)

let () =
  let b = Orders.create () and p = max_int lsr 2 in
  Orders.add b ~id:min_int ~side:Bid ~price:(-p) ~qty:max_int ~born:max_int;
  Orders.add b ~id:max_int ~side:Bid ~price:p ~qty:1 ~born:min_int;
  let d = Orders.depth b in
  check "sparse full price range" (Depth.next d Bid p = -p && Depth.dropped d = 0);
  check "level overflow" (match Orders.replace b ~id:max_int ~new_id:0 ~price:(-p) ~qty:1 ~born:0 with
      | exception Invalid_argument _ -> Orders.born b max_int = min_int && Orders.qty b min_int = max_int
      | () -> false);
  Orders.execute b ~id:min_int ~qty:max_int;
  check "full execution" (not (Orders.mem b min_int) && Depth.cum d Bid 2 = 1)

let () =
  let d = Depth.create ~max_span:4 () in
  let t = Resync.create ~messages:2 ~levels:2 d in
  let put price = Resync.level t Bid ~price ~size:1 in
  let snapshot seq = Resync.snapshot t ~seq; put 1; Resync.commit t in
  Resync.diff t ~first:(max_int - 1) ~last:max_int;
  put 2;
  Resync.commit t;
  snapshot (max_int - 1);
  check "overlap at max_int" (Resync.synced t && Resync.seq t = max_int && Depth.best_bid d = 2);
  Resync.diff t ~first:max_int ~last:max_int;
  put 3;
  Resync.commit t;
  check "stale at max_int" (Resync.stale t = 1 && Depth.best_bid d = 2);
  Resync.reset t;
  Resync.diff t ~first:max_int ~last:max_int;
  put 2;
  Resync.commit t;
  snapshot max_int;
  check "snapshot covers buffer" (Resync.synced t && Depth.best_bid d = 1);
  Resync.reset t;
  snapshot min_int;
  Resync.diff t ~first:max_int ~last:max_int;
  put 2;
  Resync.commit t;
  check "gap over full range" (not (Resync.synced t) && Resync.gaps t = 1);
  snapshot (max_int - 1);
  check "gap recovery" (Resync.synced t && Depth.best_bid d = 2);
  Resync.diff t ~first:max_int ~last:min_int;
  Resync.commit t;
  let w = Resync.wanted t in
  Resync.snapshot t ~seq:max_int;
  put 1;
  let rejected = match put max_int with () -> false | exception Invalid_argument _ -> true in
  Resync.commit t;
  check "invalid level abort" (rejected && not (Resync.synced t) && Resync.wanted t <> w);
  let p = Retry.policy ~factor:1.0001 () in
  check "retry" (Retry.delay p ~attempt:max_int ~rand:Float.nan = 30.
                 && Retry.delay p ~attempt:min_int ~rand:1. = 0.25 && not (Retry.give_up p ~attempt:max_int));
  print_endline "md in js: all checks passed"
