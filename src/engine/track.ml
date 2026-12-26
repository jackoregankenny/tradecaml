(* Timestamped points placed on the bar axis.

   [data] keeps what the user added (x = time). [placed] holds the points
   placed so far (x = bar position), always a prefix of [data] in the same
   order, so it only grows: Lod's caches stay valid and a live point costs
   one append. Everything is placed again only when bar times move under
   it: different bars, or history added in front. *)

type style = Line | Step | Buys | Sells

type t = {
  name : string;
  style : style;
  overlay : bool;
  data : Series.t;
  mutable placed : Series.t;
  mutable lod : Lod.out;
  mutable owner : Bars.t;
  mutable org : int;
  mutable interval : float;
  mutable bars : int;
}

let no_bars = Bars.create ()

let create ~name ~overlay style =
  { name; style; overlay; data = Series.create (); placed = Series.create (); lod = Lod.out ();
    owner = no_bars; org = 0; interval = nan; bars = 0 }

let name t = t.name
let style t = t.style
let overlay t = t.overlay
let placed t = t.placed
let lod t = t.lod
let length t = Series.length t.data

let add t ~time y =
  if not (Float.is_finite time) || (Series.length t.data > 0 && time < Series.last_x t.data) then
    invalid_arg "Track.add: time before the last point";
  Series.append t.data time y

(* The lower bound is in [0,n]. Read j only below n, and its predecessor
   only if nonnegative. Both point columns cover [0, Series.length data). *)
(* Position of [time], or nan while no bar holds it yet. Unboxed: a float
   returned from a call that isn't inlined would be allocated. *)
let[@inline] position b ~interval time : float# =
  let n = Bars.length b and times = Bars.unsafe_time b in
  let j = Bars.index_at_or_after b time in
  let i = if j < n && Column.get times j = time then j else j - 1 in
  Float_u.of_float
    (if i < 0 then -0.5
     else begin
       let frac = (time -. Column.get times i) /. interval in
       if frac < 1. then float_of_int i -. 0.5 +. frac
       else if i < n - 1 then float_of_int i +. 0.5
       else nan
     end)

(* Place points from the first unplaced one until one has no bar yet.
   Each placed point boxes its two floats into Series.append: a few words
   per new point, nothing when there's none. *)
let place t b ~interval =
  let n = Series.length t.data in
  let xs = Series.unsafe_xs t.data and ys = Series.unsafe_ys t.data in
  let k = ref (Series.length t.placed) and go = ref true in
  while !go && !k < n do
    let x = Float_u.to_float (position b ~interval (Column.get xs !k)) in
    if Float.is_nan x then go := false
    else begin
      Series.append t.placed x (Column.get ys !k);
      incr k
    end
  done

let sync t b ~interval =
  let interval = if interval > 0. then interval else 1. in
  (* A shorter-than-expected bar can take points already placed in
     the old last slot. Only the last placed time needs checking. *)
  let n = Bars.length b and placed = Series.length t.placed in
  if t.owner != b || Bars.origin b <> t.org || interval <> t.interval
     || (n > t.bars && placed > 0 && Series.x t.data (placed - 1) >= Bars.time b t.bars)
  then begin
    t.interval <- interval;
    t.placed <- Series.create ();
    t.lod <- Lod.out ();
    t.owner <- b;
    t.org <- Bars.origin b
  end;
  t.bars <- n;
  if n > 0 then place t b ~interval
