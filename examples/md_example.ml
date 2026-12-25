open Md

let () =
  let es = Instrument.make ~symbol:"ES" ~tick:0.25 () in
  let d = Depth.create () in
  let feed = Md.Resync.create d in
  let level side price size = Resync.level feed side ~price:(Instrument.to_ticks es price) ~size in
  assert (Resync.wanted feed = 1);
  Resync.snapshot feed ~seq:40;
  level Bid 5000.00 12;
  level Ask 5000.25 4;
  Resync.commit feed;
  assert (Resync.synced feed && Resync.seq feed = 40);
  assert (Depth.best_bid d = 20_000 && Depth.best_ask d = 20_001);

  (* Update 41 went missing. Keep 42 until the snapshot arrives. *)
  Resync.diff feed ~first:42 ~last:42;
  level Ask 5000.25 0;
  Resync.commit feed;
  assert (not (Resync.synced feed) && Resync.wanted feed = 2);
  Resync.snapshot feed ~seq:41;
  level Bid 4999.50 30;
  level Ask 5000.25 4;
  level Ask 5000.50 7;
  Resync.commit feed;
  assert (Resync.synced feed && Resync.seq feed = 42);
  assert (Instrument.of_ticks es (Depth.best_bid d) = 4999.50);
  assert (Instrument.of_ticks es (Depth.best_ask d) = 5000.50);

  let retry = Retry.policy ~jitter:0.5 () in
  assert (Retry.at retry ~attempt:2 ~now:10. ~rand:0.5 = 11.5)
