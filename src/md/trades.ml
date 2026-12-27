open Pure

(* Trade tape: four chunked columns (see Column). Column holds floats, so
   the side is stored as one (+1 buy, -1 sell, 0 unknown) and shares the
   other columns' chunking and prepend instead of needing its own.
   All four columns have [len] reserved entries. Appends and prepends
   check the new length before computing any unchecked column index. *)

type side = Buy | Sell | Unknown

type t = {
  time : Column.t;
  price : Column.t;
  size : Column.t;
  side : Column.t;
  mutable len : int;
  mutable version : int;
}

let create () =
  { time = Column.create (); price = Column.create (); size = Column.create (); side = Column.create ();
    len = 0; version = 0 }

let length t = t.len
let origin t = Column.origin t.time
let version t = t.version

let[@inline] encode = function Buy -> 1. | Sell -> -1. | Unknown -> 0.
let[@inline] decode x = if Float.(x > 0.) then Buy else if Float.(x < 0.) then Sell else Unknown

let[@zero_alloc] [@inline] check t i = if i < 0 || i >= t.len then invalid_arg "Trades: index out of bounds"
(* Not [@zero_alloc]: out of line, a float result is boxed. Inlined, as in
   a loop over the tape, the box goes away. *)
let[@inline] time t i = check t i; Column.get t.time i
let[@inline] price t i = check t i; Column.get t.price i
let[@inline] size t i = check t i; Column.get t.size i
let[@zero_alloc] [@inline] side t i = check t i; decode (Column.get t.side i)

let[@zero_alloc] [@inline] push c n x =
  Column.reserve c (n + 1);
  Column.set c n x

(* Written [not (time >= last)] so a NaN time is rejected too: it would
   break the order lower_bound relies on. *)
let[@zero_alloc] [@inline] append t ~time ~price ~size ~side =
  let n = t.len in
  if n = max_int then invalid_arg "Trades.append: tape full";
  let last = if n > 0 then Column.get t.time (n - 1) else Float.neg_infinity in
  if not Float.(time >= last) then invalid_arg "Trades.append: time is NaN or went backwards";
  push t.time n time;
  push t.price n price;
  push t.size n size;
  push t.side n (encode side);
  t.len <- n + 1;
  t.version <- t.version + 1

let push_front dst src k =
  Column.prepend dst k;
  for i = 0 to k - 1 do
    Column.set dst i (Column.get src i)
  done

let prepend t older =
  let k = older.len in
  if k > max_int - t.len then invalid_arg "Trades.prepend: tape too long";
  if older == t then invalid_arg "Trades.prepend: a tape can't be prepended to itself";
  if k > 0 && t.len > 0 && Float.(Column.get older.time (k - 1) > Column.get t.time 0) then
    invalid_arg "Trades.prepend: trades must end at or before the first trade";
  if k > 0 then begin
    push_front t.time older.time k;
    push_front t.price older.price k;
    push_front t.size older.size k;
    push_front t.side older.side k;
    t.len <- t.len + k;
    t.version <- t.version + 1
  end

let[@zero_alloc] lower_bound t v =
  let v = Float_u.to_float v and lo = ref 0 and hi = ref t.len in
  if Float.is_nan v then invalid_arg "Trades.lower_bound: NaN time";
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Float.(Column.get t.time mid < v) then lo := mid + 1 else hi := mid
  done;
  !lo
