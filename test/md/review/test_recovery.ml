open Md
open Resync

let session () = create ~messages:2 ~levels:4 (Depth.create ~max_span:4 ())
let bid t price size = level t Bid ~price ~size
let image t seq = snapshot t ~seq; bid t 1 1; commit t
let range t first last = diff t ~first ~last; bid t 2 last; commit t

let () =
  (* The second hole invalidates the first chain before any replay. *)
  let t = session () in
  image t 0;
  range t 2 3;
  range t 5 6;
  assert (gaps t = 2 && buffered t = 1);
  image t 3;
  assert (not (synced t));
  image t 4;
  assert (synced t && seq t = 6 && Depth.size (depth t) Bid 2 = 6);
  image t 7;
  assert (seq t = 6);
  reset t;
  range t 8 9;
  image t 10;
  assert (synced t && seq t = 10 && Depth.count (depth t) Bid = 1)

let () =
  (* A late range after an interrupted write must not lower the floor. *)
  let t = session () in
  image t 5;
  diff t ~first:6 ~last:8;
  bid t 3 2;
  range t 1 2;
  image t 7;
  assert (not (synced t));
  image t 8;
  assert (synced t && seq t = 8);
  reset t;
  range t 10 11;
  reset t;
  image t min_int;
  assert (synced t && seq t = min_int)

let () =
  let t = session () in
  snapshot t ~seq:0;
  bid t 1 2;
  bid t 5 1;
  commit t;
  assert (not (synced t));
  diff t ~first:1 ~last:1;
  (match bid t 2 (-1) with () -> assert false | exception Invalid_argument _ -> ());
  commit t;
  image t 0;
  assert (not (synced t));
  image t 1;
  assert (synced t && seq t = 1)

let rejects f = match f () with _ -> false | exception Invalid_argument _ -> true

let () =
  assert (rejects (fun () -> create ~messages:1 ~levels:0 (Depth.create ())));
  assert (rejects (fun () -> create ~messages:0 ~levels:1 (Depth.create ())));
  let p = Retry.policy ~jitter:0. () in
  assert (Retry.delay p ~attempt:(-1) ~rand:1. = 0.5);
  assert (Retry.delay p ~attempt:1 ~rand:1. = 1.);
  assert (Retry.delay p ~attempt:max_int ~rand:1. = 30.)

let () =
  let t = session () in
  range t 1 1;
  range t 2 2;
  let before = wanted t in
  range t 1 2;
  assert (buffered t = 2 && stale t = 1 && wanted t = before);
  range t 1 3;
  assert (buffered t = 1 && gaps t = 0 && wanted t <> before);
  image t 0;
  assert (synced t && seq t = 3 && Depth.size (depth t) Bid 2 = 3);
  diff t ~first:4 ~last:4;
  bid t 2 4;
  snapshot t ~seq:3;
  commit t;
  assert (not (synced t));
  image t 4;
  assert (synced t && seq t = 4)

let () =
  (* The adapter may receive bad headers while a writer is open. *)
  List.iter (fun start ->
      let t = session () in
      start t;
      let before = wanted t in
      diff t ~first:2 ~last:1;
      bid t 2 3;
      commit t;
      assert (gaps t = 1 && wanted t <> before && buffered t = 0 && not (synced t));
      image t 2;
      assert (synced t && Depth.count (depth t) Bid = 1))
    [ (fun _ -> ());
      (fun t -> image t 0);
      (fun t -> image t 0; diff t ~first:1 ~last:1);
      (fun t -> diff t ~first:1 ~last:1);
      (fun t -> snapshot t ~seq:1) ]
