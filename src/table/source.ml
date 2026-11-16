(* Row sources: see the interface. One record for all three kinds; a
   windowed source maps row r to slot (r land mask) and keeps the row in
   [tags] to tell whether the slot holds it. *)

type t = {
  win : bool;
  owned : bool;
  ncols : Column.t array;
  mutable tcols : string array array;
  mutable length : int;
  mask : int;
  tags : int array; (* slot -> row held, -1 *)
  pend : int array; (* slot -> row asked for, -1 *)
  stamps : int array;
  mutable clock : int;
  request : lo:int -> hi:int -> unit;
}

let no_request ~lo:_ ~hi:_ = ()

let of_columns ~nums ~texts ~length =
  { win = false; owned = false; ncols = nums; tcols = texts; length; mask = 0; tags = [||]; pend = [||];
    stamps = [||]; clock = 0; request = no_request }

let log ~nums ~texts () =
  { win = false; owned = true; ncols = Array.init nums (fun _ -> Column.create ());
    tcols = Array.init texts (fun _ -> Array.make 64 ""); length = 0; mask = 0; tags = [||]; pend = [||];
    stamps = [||]; clock = 0; request = no_request }

let windowed ~nums ~texts ?(cache = 4096) ~length ~request () =
  let n = ref 16 in
  while !n < cache do
    n := 2 * !n
  done;
  let n = !n in
  let ncols =
    Array.init nums (fun _ ->
        let c = Column.create () in
        Column.reserve c n;
        c)
  in
  { win = true; owned = false; ncols; tcols = Array.init texts (fun _ -> Array.make n ""); length; mask = n - 1;
    tags = Array.make n (-1); pend = Array.make n (-1); stamps = Array.make n 0; clock = 0; request }

let length s = s.length
let set_length s n = s.length <- n
let nums s = Array.length s.ncols
let texts s = Array.length s.tcols
let is_windowed s = s.win

let[@inline always] num s f r =
  if s.win then begin
    let k = r land s.mask in
    if Array.unsafe_get s.tags k = r then Column.get (Array.unsafe_get s.ncols f) k else Float.nan
  end
  else Column.get (Array.unsafe_get s.ncols f) r

let[@inline always] text s f r =
  if s.win then begin
    let k = r land s.mask in
    if Array.unsafe_get s.tags k = r then Array.unsafe_get (Array.unsafe_get s.tcols f) k else ""
  end
  else Array.unsafe_get (Array.unsafe_get s.tcols f) r

let present s r = (not s.win) || (r >= 0 && Array.unsafe_get s.tags (r land s.mask) = r)
let stamp s r = if s.win && present s r then Array.unsafe_get s.stamps (r land s.mask) else 0

(* Take row [r] into its slot, clearing what was there. *)
let[@zero_alloc] claim s r =
  let k = r land s.mask in
  if Array.unsafe_get s.tags k <> r then begin
    Array.unsafe_set s.tags k r;
    for f = 0 to Array.length s.ncols - 1 do
      Column.set (Array.unsafe_get s.ncols f) k Float.nan
    done;
    for f = 0 to Array.length s.tcols - 1 do
      Array.unsafe_set (Array.unsafe_get s.tcols f) k ""
    done
  end;
  if Array.unsafe_get s.pend k = r then Array.unsafe_set s.pend k (-1);
  s.clock <- s.clock + 1;
  Array.unsafe_set s.stamps k s.clock;
  k

let[@zero_alloc] [@inline] set_num s ~row ~field v =
  if s.win then Column.set (Array.unsafe_get s.ncols field) (claim s row) v
  else Column.set (Array.unsafe_get s.ncols field) row v

let[@zero_alloc] set_text s ~row ~field v =
  if s.win then Array.unsafe_set (Array.unsafe_get s.tcols field) (claim s row) v
  else Array.unsafe_set (Array.unsafe_get s.tcols field) row v

let set_texts s f a = s.tcols.(f) <- a

let[@zero_alloc assume] [@inline never] grow_texts s n =
  s.tcols <-
    Array.map
      (fun a ->
        let b = Array.make (Int.max n (2 * Array.length a)) "" in
        Array.blit a 0 b 0 (Array.length a);
        b)
      s.tcols

let[@zero_alloc] add_row s =
  if not s.owned then invalid_arg "Source.add_row: not a log";
  let r = s.length in
  if Array.length s.tcols > 0 && r >= Array.length (Array.unsafe_get s.tcols 0) then grow_texts s (r + 1);
  for f = 0 to Array.length s.ncols - 1 do
    let c = Array.unsafe_get s.ncols f in
    Column.reserve c (r + 1);
    Column.set c r Float.nan
  done;
  for f = 0 to Array.length s.tcols - 1 do
    Array.unsafe_set (Array.unsafe_get s.tcols f) r ""
  done;
  s.length <- r + 1;
  r

let want s ~lo ~hi =
  if s.win then begin
    let lo = Int.max 0 lo and hi = Int.min s.length (Int.min hi (lo + s.mask + 1)) in
    let a = ref (-1) and b = ref (-1) in
    for r = lo to hi - 1 do
      let k = r land s.mask in
      if s.tags.(k) <> r && s.pend.(k) <> r then begin
        if !a < 0 then a := r;
        b := r
      end
    done;
    if !a >= 0 then begin
      for r = !a to !b do
        s.pend.(r land s.mask) <- r
      done;
      s.request ~lo:!a ~hi:(!b + 1)
    end
  end

let invalidate s =
  if s.win then begin
    Array.fill s.tags 0 (Array.length s.tags) (-1);
    Array.fill s.pend 0 (Array.length s.pend) (-1);
    s.clock <- s.clock + 1
  end

let serve s ~from ~lo ~hi =
  for r = Int.max 0 lo to Int.min hi from.length - 1 do
    for f = 0 to Array.length s.ncols - 1 do
      set_num s ~row:r ~field:f (num from f r)
    done;
    for f = 0 to Array.length s.tcols - 1 do
      set_text s ~row:r ~field:f (text from f r)
    done
  done
