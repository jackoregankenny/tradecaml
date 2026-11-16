(* Trade tape: four chunked columns (see Column). The side is stored as a
   float, +1 / -1 / 0, so it shares the columns' chunking and prepend, and
   signed volume is one multiply. *)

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
let origin t = Column.origin t.time

let[@inline] code = function Buy -> 1. | Sell -> -1. | Unknown -> 0.
let[@inline] decode x = if x > 0. then Buy else if x < 0. then Sell else Unknown

let check t i = if i < 0 || i >= t.len then invalid_arg "Trades: index out of bounds"
let[@inline] time t i = check t i; Column.get t.time i
let[@inline] price t i = check t i; Column.get t.price i
let[@inline] size t i = check t i; Column.get t.size i
let[@inline] side t i = check t i; decode (Column.get t.side i)

let[@zero_alloc] [@inline] append t ~time ~price ~size ~side =
  let n = t.len in
  if n > 0 && time < Column.get t.time (n - 1) then invalid_arg "Trades.append: time went backwards";
  Column.reserve t.time (n + 1);
  Column.reserve t.price (n + 1);
  Column.reserve t.size (n + 1);
  Column.reserve t.side (n + 1);
  Column.set t.time n time;
  Column.set t.price n price;
  Column.set t.size n size;
  Column.set t.side n (code side);
  t.len <- n + 1;
  t.version <- t.version + 1

let prepend t older =
  let k = older.len in
  if k > 0 then begin
    if t.len > 0 && Column.get older.time (k - 1) > Column.get t.time 0 then
      invalid_arg "Trades.prepend: trades must end at or before the first trade";
    let front dst src =
      Column.prepend dst k;
      for i = 0 to k - 1 do
        Column.set dst i (Column.get src i)
      done
    in
    front t.time older.time;
    front t.price older.price;
    front t.size older.size;
    front t.side older.side;
    t.len <- t.len + k;
    t.version <- t.version + 1
  end

let[@zero_alloc] lower_bound t v =
  let v = Float_u.to_float v in
  let lo = ref 0 and hi = ref t.len in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get t.time mid < v then lo := mid + 1 else hi := mid
  done;
  !lo

let footprint t =
  Column.footprint t.time + Column.footprint t.price + Column.footprint t.size + Column.footprint t.side

let unsafe_time t = t.time
let unsafe_price t = t.price
let unsafe_size t = t.size
let unsafe_side t = t.side
