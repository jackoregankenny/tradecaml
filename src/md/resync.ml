(* Only Synced publishes the book at [seq]. Applying and Snapshot write
   in place, so neither can return to Synced without a complete commit.
   Waiting always has an outstanding snapshot request. Interrupting a
   writer, losing data or rejecting a snapshot renews that request.

   The first [msgs] committed diffs have strictly increasing [lasts]
   and no holes. Their validated levels occupy [0, levels), split at
   [ends] (exclusive), except for an uncommitted suffix in Buffering.
   A snapshot at or above [floor] covers all missing updates before
   the chain. Absolute sizes let replay skip every diff it covers and
   apply the rest in full, even if the first one overlaps. *)

type state = Waiting | Synced | Applying | Buffering | Snapshot

type t = {
  depth : Depth.t;
  mutable state : state;
  mutable seq : int;
  mutable pending : int;
  mutable floor : int;
  mutable wanted : int;
  mutable gaps : int;
  mutable stale : int;
  lasts : int array;
  ends : int array;
  mutable msgs : int;
  sides : Depth.side array;
  prices : int array;
  sizes : int array;
  mutable levels : int;
}

let create ?(messages = 4096) ?(levels = 65_536) depth =
  if messages < 1 || levels < 1 then invalid_arg "Resync.create: buffer sizes must be positive";
  { depth; state = Waiting; seq = 0; pending = 0; floor = min_int; wanted = 1; gaps = 0; stale = 0;
    lasts = Array.make messages 0; ends = Array.make messages 0; msgs = 0;
    sides = Array.make levels Depth.Bid; prices = Array.make levels 0; sizes = Array.make levels 0; levels = 0 }

let[@zero_alloc] depth t = t.depth
let[@zero_alloc] synced t = match t.state with Synced -> true | _ -> false
let[@zero_alloc] seq t = t.seq
let[@zero_alloc] wanted t = t.wanted
let[@zero_alloc] gaps t = t.gaps
let[@zero_alloc] stale t = t.stale
let[@zero_alloc] buffered t = t.msgs

let[@zero_alloc] clear t = t.msgs <- 0; t.levels <- 0

let[@zero_alloc] request t =
  t.state <- Waiting;
  t.wanted <- t.wanted + 1

let[@zero_alloc] reset t =
  clear t;
  t.floor <- min_int;
  request t

(* Keep the committed chain across a truncated snapshot. A lost diff,
   however, must be covered by the replacement snapshot. *)
let[@zero_alloc] interrupt t =
  match t.state with
  | Synced | Waiting -> ()
  | Snapshot -> request t
  | Applying | Buffering ->
      clear t;
      t.floor <- Int.max t.floor t.pending;
      request t

let[@zero_alloc] gap t =
  t.gaps <- t.gaps + 1;
  clear t;
  request t

let[@zero_alloc] diff t ~first ~last =
  interrupt t;
  let live = synced t in
  let have_prev = live || t.msgs > 0 in
  let prev = if live then t.seq else if t.msgs > 0 then t.lasts.(t.msgs - 1) else t.floor in
  if last < first then begin
    (* Something up to [last] may be lost, so an older snapshot won't do. *)
    t.floor <- Int.max t.floor (Int.max prev last);
    gap t
  end
  else if have_prev && last <= prev then t.stale <- t.stale + 1
  else begin
    (* [prev + 1] is evaluated only when [prev < last]. *)
    let hole = have_prev && first > prev + 1 in
    t.pending <- last;
    if live && not hole then t.state <- Applying
    else begin
      if hole then gap t
      else if t.msgs = Array.length t.lasts then (clear t; request t);
      if t.msgs = 0 && first > min_int then t.floor <- Int.max t.floor (first - 1);
      t.state <- Buffering
    end
  end

let[@zero_alloc] snapshot t ~seq =
  interrupt t;
  if not (synced t) then
    if seq < t.floor then request t
    else begin
      Depth.clear t.depth;
      t.pending <- seq;
      t.state <- Snapshot
    end

let[@zero_alloc] store t side price size =
  let k = t.levels in
  if k = Array.length t.sizes then interrupt t
  else begin
    t.sides.(k) <- side;
    t.prices.(k) <- price;
    t.sizes.(k) <- size;
    t.levels <- k + 1
  end

let[@zero_alloc] level t side ~price ~size =
  match t.state with
  | Synced | Waiting -> ()
  | Buffering ->
      if size < 0 || price < -(max_int lsr 2) || price > max_int lsr 2 then begin
        interrupt t;
        invalid_arg "Resync.level: negative size or price out of range"
      end;
      store t side price size
  | Applying | Snapshot ->
      let before = Depth.dropped t.depth in
      match Depth.set t.depth ~side ~price ~size with
      | () -> if Depth.dropped t.depth <> before then interrupt t
      | exception (Invalid_argument _ as exn) -> interrupt t; raise exn

let[@zero_alloc] publish t =
  t.seq <- t.pending;
  t.state <- Synced;
  t.floor <- min_int;
  clear t

let[@zero_alloc] replay t =
  let before = Depth.dropped t.depth in
  for i = 0 to t.msgs - 1 do
    if t.lasts.(i) > t.pending then begin
      for k = (if i = 0 then 0 else t.ends.(i - 1)) to t.ends.(i) - 1 do
        Depth.set t.depth ~side:t.sides.(k) ~price:t.prices.(k) ~size:t.sizes.(k)
      done;
      t.pending <- t.lasts.(i)
    end
  done;
  if Depth.dropped t.depth = before then publish t else interrupt t

let[@zero_alloc] commit t =
  match t.state with
  | Waiting | Synced -> ()
  | Applying -> publish t
  | Snapshot -> replay t
  | Buffering ->
      t.lasts.(t.msgs) <- t.pending;
      t.ends.(t.msgs) <- t.levels;
      t.msgs <- t.msgs + 1;
      t.state <- Waiting
