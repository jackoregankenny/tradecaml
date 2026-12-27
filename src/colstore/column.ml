open Pure

(* Chunked float column: see the interface. Chunks are allocated on first
   reservation, and the directory is the only thing ever copied. A chunk id
   is the position's arithmetic shift, so negative positions just work;
   [base] is the directory slot of chunk 0. Allocated chunks are contiguous
   (ids [ca, cb)), so reserving what's already there is one comparison. *)

type t = {
  mutable dir : Float.Array.t array;
  mutable base : int;
  mutable origin : int;
  mutable ca : int;
  mutable cb : int;
  bits : int;
  mask : int;
}

let create ?(bits = 12) () =
  if bits < 0 || bits >= Sys.int_size - 1 || 1 lsl bits > Sys.max_floatarray_length then
    invalid_arg "Column.create: chunk size";
  { dir = [||]; base = 0; origin = 0; ca = 0; cb = 0; bits; mask = (1 lsl bits) - 1 }

let[@inline] raw c p =
  Float.Array.unsafe_get (Array.unsafe_get c.dir ((p asr c.bits) + c.base)) (p land c.mask)

let[@inline] raw_set c p v =
  Float.Array.unsafe_set (Array.unsafe_get c.dir ((p asr c.bits) + c.base)) (p land c.mask) v

let[@inline] chunk c p = Array.unsafe_get c.dir ((p asr c.bits) + c.base)
let[@inline] offset c p = p land c.mask
let[@inline] chunk_size c = c.mask + 1
let[@inline] get c i = raw c (i + c.origin)
let[@inline] set c i v = raw_set c (i + c.origin) v

let grow_dir c first last =
  (* Only allocated ids need slots. In particular a first reservation can
     be far from zero. The offset [base] is used modulo the int width. *)
  let span = last - first + 1 in
  if span <= 0 || span > Sys.max_array_length then invalid_arg "Column.reserve_raw: span";
  let room = Int.min (Int.max 4 (span / 2)) ((Sys.max_array_length - span) / 2) in
  let dir = Array.make (room + span + room) (Float.Array.create 0) in
  let base = room - first in
  if c.ca < c.cb then Array.blit c.dir (c.ca + c.base) dir (c.ca + base) (c.cb - c.ca);
  c.dir <- dir;
  c.base <- base

(* Allocate chunks [first, last] and any between them and those there.
   This is the only allocation on the paths that write to a column, so it is
   assumed allocation-free to let those paths be checked with [@zero_alloc]
   (see Grow). *)
let[@zero_alloc assume] [@inline never] extend c first last =
  let empty = c.ca = c.cb in
  let lo = if empty then first else Int.min first c.ca
  and hi = if empty then last else Int.max last (c.cb - 1) in
  if empty || hi - lo < 0 || lo + c.base < 0 || hi + c.base < 0 || hi + c.base >= Array.length c.dir then
    grow_dir c lo hi;
  (* Slots for [lo, hi] now exist. Skip the entire old run, even for
     single-value chunks, so repeated growth stays amortised linear. *)
  let allocate a b =
    for id = a to b do
      Array.unsafe_set c.dir (id + c.base) (Float.Array.create (1 lsl c.bits))
    done
  in
  if empty then allocate lo hi
  else begin
    if lo < c.ca then allocate lo (c.ca - 1);
    allocate c.cb hi
  end;
  c.ca <- lo;
  c.cb <- hi + 1

let reserve_raw c a b =
  if a < b then begin
    let first = a asr c.bits and last = (b - 1) asr c.bits in
    if first < c.ca || last >= c.cb || c.ca = c.cb then extend c first last
  end

let reserve c n =
  if n < 0 then invalid_arg "Column.reserve";
  reserve_raw c c.origin (c.origin + n)

let prepend c k =
  if k < 0 || c.origin < min_int + k then invalid_arg "Column.prepend";
  reserve_raw c (c.origin - k) c.origin;
  c.origin <- c.origin - k

let origin c = c.origin

let footprint c =
  let bytes = ref 0 in
  for i = 0 to Array.length c.dir - 1 do
    bytes := !bytes + (8 * Float.Array.length c.dir.(i))
  done;
  !bytes
