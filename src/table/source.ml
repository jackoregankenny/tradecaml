(* One record for the three kinds. A windowed source keeps row r in slot
   [r land mask]; [tags] says which row a slot holds and [asked] which row
   was requested for it (-1 for none). *)

type t = {
  win : bool;
  owned : bool;
  ncols : Column.t array;
  mutable tcols : string array array;
  mutable length : int;
  mask : int;
  tags : int array;
  asked : int array;
  stamps : int array;
  mutable clock : int;
  request : lo:int -> hi:int -> unit;
}

let make ?(win = false) ?(owned = false) ?(mask = 0) ?(request = fun ~lo:_ ~hi:_ -> ()) ncols tcols length =
  let slots = if win then mask + 1 else 0 in
  { win; owned; ncols; tcols; length; mask; tags = Array.make slots (-1); asked = Array.make slots (-1);
    stamps = Array.make slots 0; clock = 0; request }

let of_columns ~nums ~texts ~length = make nums texts length

let log ~nums ~texts () =
  make ~owned:true (Array.init nums (fun _ -> Column.create ())) (Array.init texts (fun _ -> Array.make 64 "")) 0

let rec pow2 n k = if k >= n then k else pow2 n (2 * k)

let windowed ~nums ~texts ?(cache = 4096) ~length ~request () =
  let n = pow2 cache 16 in
  let col _ =
    let c = Column.create () in
    Column.reserve c n;
    c
  in
  make ~win:true ~mask:(n - 1) ~request (Array.init nums col) (Array.init texts (fun _ -> Array.make n "")) length

let length s = s.length
let set_length s n = s.length <- n
let nums s = Array.length s.ncols
let texts s = Array.length s.tcols
let is_windowed s = s.win
let set_texts s f a = s.tcols.(f) <- a
let[@inline always] holds s r = Array.unsafe_get s.tags (r land s.mask) = r

(* Reads go to the slot for a windowed source; a row it doesn't hold
   reads as missing. *)
let[@inline always] num s f r =
  if not s.win then Column.get (Array.unsafe_get s.ncols f) r
  else if holds s r then Column.get (Array.unsafe_get s.ncols f) (r land s.mask)
  else Float.nan

let[@inline always] text s f r =
  if not s.win then Array.unsafe_get (Array.unsafe_get s.tcols f) r
  else if holds s r then Array.unsafe_get (Array.unsafe_get s.tcols f) (r land s.mask)
  else ""

let present s r = (not s.win) || (r >= 0 && holds s r)
let stamp s r = if s.win && present s r then s.stamps.(r land s.mask) else 0

(* ---- Writing ---- *)

let[@zero_alloc] blank s i =
  for f = 0 to Array.length s.ncols - 1 do
    Column.set (Array.unsafe_get s.ncols f) i Float.nan
  done;
  for f = 0 to Array.length s.tcols - 1 do
    Array.unsafe_set (Array.unsafe_get s.tcols f) i ""
  done

(* The slot for row [r], taken from whatever row held it. *)
let[@zero_alloc] claim s r =
  let k = r land s.mask in
  if not (holds s r) then (Array.unsafe_set s.tags k r; blank s k);
  if Array.unsafe_get s.asked k = r then Array.unsafe_set s.asked k (-1);
  s.clock <- s.clock + 1;
  Array.unsafe_set s.stamps k s.clock;
  k

let[@inline] slot s r = if s.win then claim s r else r
let[@zero_alloc] [@inline] set_num s ~row ~field v = Column.set (Array.unsafe_get s.ncols field) (slot s row) v
let[@zero_alloc] set_text s ~row ~field v = Array.unsafe_set (Array.unsafe_get s.tcols field) (slot s row) v

(* Doubling the owned text arrays when full: rare, hence assumed
   allocation-free. *)
let[@zero_alloc assume] [@inline never] grow_texts s n =
  let grown a =
    let b = Array.make (Int.max n (2 * Array.length a)) "" in
    Array.blit a 0 b 0 (Array.length a);
    b
  in
  s.tcols <- Array.map grown s.tcols

let[@zero_alloc] add_row s =
  if not s.owned then invalid_arg "Source.add_row: not a log";
  let r = s.length in
  if texts s > 0 && r >= Array.length (Array.unsafe_get s.tcols 0) then grow_texts s (r + 1);
  for f = 0 to nums s - 1 do
    Column.reserve (Array.unsafe_get s.ncols f) (r + 1)
  done;
  blank s r;
  s.length <- r + 1;
  r

(* ---- Windowed requests ---- *)

let wanted s r = (not (holds s r)) && s.asked.(r land s.mask) <> r

(* Ask for one span covering the rows not held and not yet asked for. *)
let ask s rows =
  match rows with
  | [] -> ()
  | a :: _ ->
      let b = List.fold_left Int.max a rows in
      for r = a to b do
        s.asked.(r land s.mask) <- r
      done;
      s.request ~lo:a ~hi:(b + 1)

let want s ~lo ~hi =
  let lo = Int.max 0 lo in
  let hi = Int.min s.length (Int.min hi (lo + s.mask + 1)) in
  if s.win then ask s (List.filter (wanted s) (List.init (Int.max 0 (hi - lo)) (fun i -> lo + i)))

let invalidate s =
  Array.fill s.tags 0 (Array.length s.tags) (-1);
  Array.fill s.asked 0 (Array.length s.asked) (-1);
  s.clock <- s.clock + 1

let serve s ~from ~lo ~hi =
  for r = Int.max 0 lo to Int.min hi from.length - 1 do
    for f = 0 to nums s - 1 do
      set_num s ~row:r ~field:f (num from f r)
    done;
    for f = 0 to texts s - 1 do
      set_text s ~row:r ~field:f (text from f r)
    done
  done
