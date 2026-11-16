(* Trade tape: four chunked columns (see Column). Column holds floats, so
   the side is stored as one (+1 buy, -1 sell, 0 unknown) and shares the
   other columns' chunking and prepend instead of needing its own. *)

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
let version t = t.version

let[@inline] encode = function Buy -> 1. | Sell -> -1. | Unknown -> 0.
let[@inline] decode x = if x > 0. then Buy else if x < 0. then Sell else Unknown

let check t i = if i < 0 || i >= t.len then invalid_arg "Trades: index out of bounds"
let[@inline] time t i = check t i; Column.get t.time i
let[@inline] price t i = check t i; Column.get t.price i
let[@inline] size t i = check t i; Column.get t.size i
let[@inline] side t i = check t i; decode (Column.get t.side i)

let[@zero_alloc] [@inline] push c n x =
  Column.reserve c (n + 1);
  Column.set c n x

let[@zero_alloc] [@inline] append t ~time ~price ~size ~side =
  let n = t.len in
  if n > 0 && time < Column.get t.time (n - 1) then invalid_arg "Trades.append: time went backwards";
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
  if k > 0 && t.len > 0 && Column.get older.time (k - 1) > Column.get t.time 0 then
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
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get t.time mid < v then lo := mid + 1 else hi := mid
  done;
  !lo
