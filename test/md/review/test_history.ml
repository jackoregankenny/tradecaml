open Md
open Resync

(* The venue is a table indexed by sequence offset and price slot. Derive
   snapshots and coalesced ranges from it. The oracle has no replay queue,
   capacity rules or snapshot floor: publication must reach the greatest
   diff end seen since reset and match that row of the table exactly. *)
let slots = 12
let steps = 80
let side i : Depth.side = if i mod 2 = 0 then Bid else Ask
let price i = (i / 2) - 3

let run seed =
  let random = Random.State.make [| seed |] in
  let draw n = Random.State.int random n in
  let base = match seed mod 3 with 0 -> min_int | 1 -> max_int - steps | _ -> -40 in
  let id offset = base + offset in
  let messages = 1 + draw 5 in
  let levels = 1 + draw 24 in
  let book = Depth.create ~max_span:8 () in
  let t = create ~messages ~levels book in
  let rows = Array.make_matrix (steps + 1) slots 0 in
  let touched = Array.make_matrix (steps + 1) slots false in
  for s = 1 to steps do
    Array.blit rows.(s - 1) 0 rows.(s) 0 slots;
    for _ = 1 to draw 6 do
      let i = draw slots in
      touched.(s).(i) <- true;
      rows.(s).(i) <- (match draw 6 with 0 | 1 -> 0 | 2 -> max_int | n -> n)
    done
  done;
  let latest = ref 0 and event = ref 0 in
  let check ~hidden =
    incr event;
    let fail what = Printf.ksprintf failwith "seed %d, event %d, offset %d: %s" seed !event !latest what in
    if synced t then begin
      if hidden then fail "visible before commit";
      if seq t <> id !latest then fail "wrong sequence";
      let bids = ref 0 and asks = ref 0 in
      Array.iteri (fun i size ->
          if Depth.size book (side i) (price i) <> size then fail "wrong size";
          if size <> 0 then incr (match side i with Bid -> bids | Ask -> asks))
        rows.(!latest);
      if Depth.count book Bid <> !bids || Depth.count book Ask <> !asks then fail "extra levels"
    end
  in
  let disconnect () =
    reset t;
    latest := 0;
    check ~hidden:true;
    level t Ask ~price:2 ~size:123;
    check ~hidden:true;
    commit t;
    check ~hidden:true
  in
  let deliver ~image ~first ~last ~cut =
    let ignored = synced t && (image || last <= !latest) in
    if image then snapshot t ~seq:(id last)
    else begin
      latest := Int.max !latest last;
      diff t ~first:(id first) ~last:(id last)
    end;
    check ~hidden:(not ignored);
    let remaining = ref (if cut then draw (slots + 1) else slots) in
    for i = 0 to slots - 1 do
      let send = ref (image && rows.(last).(i) <> 0) in
      if not image then
        for s = first to last do
          if touched.(s).(i) then send := true
        done;
      if !send && !remaining > 0 then begin
        decr remaining;
        level t (side i) ~price:(price i) ~size:rows.(last).(i);
        check ~hidden:(not ignored)
      end
    done;
    if not cut then begin
      commit t;
      if image && not ignored then latest := Int.max !latest last;
      check ~hidden:false
    end
  in
  check ~hidden:true;
  for s = 1 to steps do
    if draw 15 = 0 then disconnect ();
    let last = if draw 3 = 0 then draw (s + 1) else s in
    let first = Int.max 0 (last - draw 7) in
    let image = draw 4 = 0 in
    let cut = draw 5 = 0 in
    deliver ~image ~first ~last ~cut;
    if cut && draw 3 = 0 then disconnect ()
  done;
  deliver ~image:true ~first:0 ~last:steps ~cut:false;
  if not (synced t) then failwith (Printf.sprintf "seed %d failed recovery" seed)

let () = for seed = 0 to 999 do run seed done
