open Md
open Resync

let check name = QCheck.Test.make ~count:1 ~name:("resync: " ^ name) QCheck.unit
let fresh ?(messages = 4) ?(levels = 8) () = create ~messages ~levels (Depth.create ())
let bid t p = level t Bid ~price:p ~size:1
let has t p = Depth.size (depth t) Bid p = 1
let snap t seq = snapshot t ~seq; bid t 1; commit t
let update t n = diff t ~first:n ~last:n
let waiting t w = not (synced t) && wanted t <> w

let units =
  [ check "stray levels and commits are harmless" (fun () ->
        let t = fresh () in
        bid t 7; commit t;
        let initial = wanted t = 1 && not (synced t) && buffered t = 0 in
        snap t 3; bid t 7; commit t;
        initial && synced t && seq t = 3 && not (has t 7));
    check "partial live diff is never published, even on a new header" (fun () ->
        let t = fresh () in
        snap t 1; update t 2; bid t 2;
        let hidden = not (synced t) && seq t = 1 in
        update t 3; bid t 3; commit t;
        let lost = waiting t 1 && buffered t = 1 in
        snap t 2;
        hidden && lost && synced t && seq t = 3 && not (has t 2) && has t 3);
    check "diff interrupts snapshot and renews the request" (fun () ->
        let t = fresh () in
        snapshot t ~seq:3; bid t 9; update t 4; bid t 4; commit t;
        let lost = waiting t 1 && buffered t = 1 in
        snap t 3;
        lost && synced t && seq t = 4 && has t 4 && not (has t 9));
    check "replacement snapshot clears the partial one and replays the chain" (fun () ->
        let t = fresh () in
        update t 4; bid t 4; commit t;
        snapshot t ~seq:3; bid t 9; snap t 3;
        synced t && seq t = 4 && has t 4 && not (has t 9));
    check "abandoned buffered diff cannot be replayed" (fun () ->
        let t = fresh () in
        update t 2; bid t 9; snap t 1;
        let lost = waiting t 1 && buffered t = 0 in
        snap t 2;
        lost && synced t && seq t = 2 && not (has t 9));
    check "reset cancels snapshot, buffered and live diff" (fun () ->
        List.for_all (fun start ->
            let t = fresh () in
            start t; bid t 8; reset t; bid t 9; commit t;
            let lost = waiting t 1 && buffered t = 0 in
            snap t 0;
            lost && synced t && seq t = 0 && not (has t 8 || has t 9))
          [ (fun t -> update t 1); (fun t -> snapshot t ~seq:0); (fun t -> snap t 0; update t 1) ]);
    check "level buffer fills mid-message and refuses an older snapshot" (fun () ->
        let t = fresh ~levels:2 () in
        update t 2; bid t 2; commit t;
        update t 3; bid t 3; bid t 4; commit t;
        let lost = waiting t 1 && buffered t = 0 in
        let w = wanted t in
        snap t 2;
        let old = waiting t w in
        snap t 3;
        lost && old && synced t && not (has t 2 || has t 3));
    check "one oversized diff cannot poison later replay" (fun () ->
        let t = fresh ~levels:1 () in
        update t 7; bid t 7; bid t 8; bid t 9; commit t;
        let lost = waiting t 1 && buffered t = 0 in
        update t 8; bid t 2; commit t; snap t 7;
        lost && synced t && seq t = 8 && has t 2 && Depth.count (depth t) Bid = 2);
    check "message capacity restarts at the newest diff" (fun () ->
        let t = fresh ~messages:1 () in
        update t 1; bid t 1; commit t; update t 2; bid t 2; commit t;
        let restarted = waiting t 1 && buffered t = 1 in
        snap t 1;
        restarted && synced t && has t 2 && seq t = 2);
    check "snapshot inside a range, stale and overlapping diffs" (fun () ->
        let t = fresh () in
        diff t ~first:3 ~last:6; bid t 6; level t Bid ~price:1 ~size:0; commit t;
        snap t 4;
        let joined = synced t && seq t = 6 && has t 6 && not (has t 1) in
        update t 5; bid t 5; commit t;
        diff t ~first:6 ~last:8; bid t 8; commit t;
        joined && synced t && stale t = 1 && seq t = 8 && has t 8 && not (has t 5));
    check "sequence endpoints and reversed ranges" (fun () ->
        let t = fresh () in
        update t max_int; bid t 2; commit t; snap t max_int;
        let covered = synced t && seq t = max_int && not (has t 2) in
        update t max_int; commit t;
        diff t ~first:max_int ~last:min_int; commit t;
        let lost = waiting t 1 && stale t = 1 && gaps t = 1 in
        reset t; update t min_int; commit t; snap t min_int;
        covered && lost && synced t && seq t = min_int);
    check "invalid level aborts a live diff, snapshot or buffered diff" (fun () ->
        List.for_all (fun start ->
            let t = fresh () in
            start t; bid t 8;
            let failed = match bid t max_int with () -> false | exception Invalid_argument _ -> true in
            bid t 9; commit t;
            let lost = waiting t 1 && buffered t = 0 in
            snap t 1;
            failed && lost && synced t && not (has t 8 || has t 9))
          [ (fun t -> update t 1); (fun t -> snapshot t ~seq:0); (fun t -> snap t 0; update t 1) ]);
    check "a span drop during replay or live application prevents publication" (fun () ->
        List.for_all (fun live ->
            let t = create ~messages:1 ~levels:1 (Depth.create ~max_span:2 ()) in
            if live then snap t 1;
            update t 2; bid t 5; commit t;
            if not live then snap t 1;
            let lost = waiting t 1 in
            snap t 2;
            lost && synced t && seq t = 2)
          [ true; false ]) ]

(* Persistent venue history, independent of delivery. Each update changes
   one price. A range diff reports the final size at every touched price. *)
module Book = Map.Make (struct
  type t = Depth.side * int
  let compare = Stdlib.compare
end)

type message = Image of int | Delta of int * int

let channel seed =
  let r = Random.State.make [| seed |] in
  let rnd bound = Random.State.int r bound in
  let n = 100 in
  let t = fresh ~messages:(1 + rnd 6) ~levels:(1 + rnd 15) () in
  let changes = Array.init (n + 2) (fun _ ->
      let side : Depth.side = if rnd 2 = 0 then Bid else Ask in
      ((side, rnd 8), rnd 5))
  in
  let history = Array.make (n + 2) Book.empty in
  for i = 1 to n + 1 do
    let key, size = changes.(i) and prev = history.(i - 1) in
    history.(i) <- if size = 0 then Book.remove key prev else Book.add key size prev
  done;
  let payload = function
    | Image s -> history.(s)
    | Delta (first, last) ->
        let levels = ref Book.empty in
        for i = first to last do
          let key, size = changes.(i) in
          levels := Book.add key size !levels
        done;
        !levels
  in
  let served = ref 0 in
  let verify () =
    if synced t then begin
      let d = depth t and expected = history.(seq t) in
      if Depth.count d Bid + Depth.count d Ask <> Book.cardinal expected
         || not (Book.for_all (fun (side, p) size -> Depth.size d side p = size) expected)
      then QCheck.Test.fail_reportf "wrong book at sequence %d" (seq t)
    end
    else if wanted t = !served then QCheck.Test.fail_reportf "waiting without a new request"
  in
  let deliver ~cut msg =
    (match msg with
     | Image s -> served := wanted t; snapshot t ~seq:s
     | Delta (first, last) -> diff t ~first ~last);
    let levels = payload msg in
    let left = ref (if cut then rnd (1 + Book.cardinal levels) else Book.cardinal levels) in
    Book.iter (fun (side, price) size ->
        if !left > 0 then (decr left; level t side ~price ~size)) levels;
    if not cut then (commit t; verify ())
  in
  let delayed = ref None in
  let send msg = deliver ~cut:false msg in
  for i = 1 to n do
    let msg =
      if rnd 4 = 0 then Image (i - rnd (Int.min i 8))
      else Delta (i - rnd (Int.min i 6), i)
    in
    (match rnd 12 with
     | 0 -> () (* lost *)
     | 1 -> delayed := Some msg
     | 2 -> send msg; send msg
     | 3 -> deliver ~cut:true msg (* next header interrupts it *)
     | 4 -> reset t
     | _ -> send msg);
    if rnd 4 = 0 then (Option.iter send !delayed; delayed := None)
  done;
  (* Clean suffix: one next diff exposes any loss or truncated message.
     Only an unanswered request can produce the second message. *)
  send (Delta (n + 1, n + 1));
  if wanted t <> !served && not (synced t) then send (Image (n + 1));
  synced t && seq t = n + 1

let property =
  QCheck.Test.make ~name:"resync: venue book after each commit and recovery in at most two messages"
    ~count:500 (QCheck.int_range 0 1_000_000) channel

let () = QCheck_base_runner.run_tests_main (property :: units)
