open Md
open Resync

(* After a reversed range, a snapshot older than its end must not publish. *)
let () =
  let t = create ~messages:1 ~levels:1 (Depth.create ()) in
  diff t ~first:10 ~last:10;
  commit t;
  diff t ~first:12 ~last:11;
  level t Bid ~price:1 ~size:3;
  commit t;
  assert (not (synced t) && gaps t = 1);
  snapshot t ~seq:10;
  commit t;
  if synced t then failwith "published snapshot 10 after rejecting a range ending at 11";
  snapshot t ~seq:11;
  commit t;
  assert (synced t && seq t = 11)
