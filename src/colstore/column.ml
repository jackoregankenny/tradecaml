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

let no_chunk = Float.Array.create 0

let create ?(bits = 12) () = { dir = [||]; base = 0; origin = 0; ca = 0; cb = 0; bits; mask = (1 lsl bits) - 1 }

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
  let len = Array.length c.dir in
  let lo = Int.min first (-c.base) and hi = Int.max last (len - 1 - c.base) in
  let span = hi - lo + 1 in
  let room = Int.max 4 (span / 2) in
  let front = if first + c.base < 0 then room else 0 in
  let back = if last + c.base >= len then room else 0 in
  let dir = Array.make (front + span + back) no_chunk in
  let base = front - lo in
  Array.blit c.dir 0 dir (base - c.base) len;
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
  if lo + c.base < 0 || hi + c.base >= Array.length c.dir then grow_dir c lo hi;
  for id = lo to hi do
    if Float.Array.length (Array.unsafe_get c.dir (id + c.base)) = 0 then
      Array.unsafe_set c.dir (id + c.base) (Float.Array.create (1 lsl c.bits))
  done;
  c.ca <- lo;
  c.cb <- hi + 1

let reserve_raw c a b =
  if a < b then begin
    let first = a asr c.bits and last = (b - 1) asr c.bits in
    if first < c.ca || last >= c.cb || c.ca = c.cb then extend c first last
  end

let reserve c n = reserve_raw c c.origin (c.origin + n)

let prepend c k =
  c.origin <- c.origin - k;
  reserve_raw c c.origin (c.origin + k)

let origin c = c.origin

let footprint c =
  Array.fold_left (fun f chunk -> f + (8 * Float.Array.length chunk)) 0 c.dir
