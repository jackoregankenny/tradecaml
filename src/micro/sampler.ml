open Pure

(* All columns have [len] rows. Only the last can change. Its integral
   and valid duration run through [now], from which [last] holds. Bucket
   numbers are integer-valued floats: a 100 ms epoch index exceeds a
   browser int. Only bounded row counts are converted to ints. *)

type clock = {
  origin : float;
  width : float;
  frequency : float;
  mutable bucket : float;
  mutable now : float;
  mutable integral : float;
  mutable duration : float;
}

type t = {
  clock : clock;
  max_gap : int;
  mutable len : int;
  time : Column.t;
  last : Column.t;
  min : Column.t;
  max : Column.t;
  mean : Column.t;
}

let limit = 0x1p50

let create ?(origin = 0.) ?(max_gap = 4096) ~width () =
  if not Float.(width > 0. && is_finite width && abs (origin /. width) <= limit)
     || max_gap < 0 || max_gap = max_int then invalid_arg "Sampler.create: invalid grid or gap";
  let hz = Float.round (1. /. width) in
  let frequency = if Float.(hz > 0. && 1. /. hz = width) then hz else 0. in
  let clock = { origin; width; frequency; bucket = 0.; now = neg_infinity; integral = 0.; duration = 0. } in
  { clock; max_gap; len = 0; time = Column.create (); last = Column.create ();
    min = Column.create (); max = Column.create (); mean = Column.create () }

let[@inline] edge c k =
  c.origin +. (if Float.(c.frequency > 0.) then k /. c.frequency else k *. c.width)

(* Division can round across a boundary in either direction. At this
   scale the estimate is within one bucket. Compare the original stamp
   with the actual edges, never with an epsilon-shifted quotient. *)
let[@zero_alloc] bucket c time =
  let time = Float_u.to_float time in
  let x = (time -. c.origin) /. c.width in
  if not Float.(time >= c.now && abs x <= limit && abs (time /. c.width) <= limit) then
    invalid_arg "Sampler: time out of range or went backwards";
  let k = Float.floor x in
  let k = if Float.(time < edge c k) then k -. 1. else if Float.(time >= edge c (k +. 1.)) then k +. 1. else k in
  let lo = edge c k and hi = edge c (k +. 1.) in
  if not Float.(is_finite lo && is_finite hi && lo <= time && time < hi) then
    invalid_arg "Sampler: unrepresentable bucket";
  Float_u.of_float k

let[@zero_alloc] reserve t n =
  Column.reserve t.time n;
  Column.reserve t.last n;
  Column.reserve t.min n;
  Column.reserve t.max n;
  Column.reserve t.mean n

let[@zero_alloc] start t k value =
  let c = t.clock and i = t.len in
  c.bucket <- Float_u.to_float k;
  c.now <- edge c c.bucket;
  c.integral <- 0.;
  c.duration <- 0.;
  Column.set t.time i c.now;
  Column.set t.last i (Float_u.to_float value);
  Column.set t.min i nan;
  Column.set t.max i nan;
  Column.set t.mean i nan;
  t.len <- i + 1

let[@inline] observe t i v =
  let lo = Column.get t.min i and hi = Column.get t.max i in
  if Float.(is_nan lo || v < lo) then Column.set t.min i v;
  if Float.(is_nan hi || v > hi) then Column.set t.max i v

let[@zero_alloc] hold t until =
  let c = t.clock and i = t.len - 1 in
  let dt = Float_u.to_float until -. c.now and v = Column.get t.last i in
  if Float.(dt > 0.) && not (Float.is_nan v) then begin
    observe t i v;
    c.integral <- c.integral +. dt *. v;
    c.duration <- c.duration +. dt;
    Column.set t.mean i (c.integral /. c.duration)
  end;
  c.now <- Float_u.to_float until

let[@zero_alloc] rollover t target =
  let c = t.clock and k = Float_u.to_float target in
  let gap = k -. c.bucket -. 1. in
  let rows = if Float.(gap > of_int t.max_gap) then 1 else 1 + int_of_float gap in
  if rows > max_int - t.len then invalid_arg "Sampler: too many rows";
  reserve t (t.len + rows);
  let value = Float_u.of_float (Column.get t.last (t.len - 1)) in
  for left = rows - 1 downto 0 do
    hold t (Float_u.of_float (edge c (c.bucket +. 1.)));
    start t (Float_u.of_float (k -. float_of_int left)) value
  done

let[@zero_alloc] advance_to t time =
  let k = bucket t.clock time in
  if t.len = 0 then (reserve t 1; start t k (Float_u.of_float nan))
  else if Float.(Float_u.to_float k > t.clock.bucket) then rollover t k;
  hold t time

let[@zero_alloc] [@inline always] advance t ~time = advance_to t (Float_u.of_float time)

let[@zero_alloc] [@inline always] add t ~time v =
  if Float.is_infinite v then invalid_arg "Sampler.add: infinite value";
  advance t ~time;
  let i = t.len - 1 in
  Column.set t.last i v;
  if not (Float.is_nan v) then observe t i v

let[@zero_alloc] length t = t.len
let[@inline] read t column i =
  if i < 0 || i >= t.len then invalid_arg "Sampler: index out of bounds";
  Column.get column i

let[@inline] time t i = read t t.time i
let[@inline] last t i = read t t.last i
let[@inline] min t i = read t t.min i
let[@inline] max t i = read t t.max i
let[@inline] mean t i = read t t.mean i
let unsafe_time t = t.time
let unsafe_last t = t.last
let unsafe_min t = t.min
let unsafe_max t = t.max
let unsafe_mean t = t.mean
