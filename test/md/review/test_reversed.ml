open Md
open Resync

(* Conservative recovery requirement: if the end ID is trustworthy despite
   a bad first ID, an older in-flight response must not certify recovery. *)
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
  if synced t then failwith "published snapshot 10 after rejecting a range ending at 11"
