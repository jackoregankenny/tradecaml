(* Bar intervals (TradingView's "resolutions"): alignment of a time to the
   start of its bar, and resampling of finer bars into coarser ones.
   Times are UTC seconds; days start at 00:00, weeks on Monday. *)

type t = Minutes of int | Hours of int | Day | Week

let all = [ Minutes 1; Minutes 5; Minutes 15; Minutes 30; Hours 1; Hours 4; Day; Week ]

let seconds = function
  | Minutes n | Hours n when n <= 0 -> invalid_arg "Interval: non-positive duration"
  | Minutes m -> 60. *. float_of_int m
  | Hours h -> 3600. *. float_of_int h
  | Day -> 86400.
  | Week -> 7. *. 86400.

let label = function
  | Minutes m -> string_of_int m ^ "m"
  | Hours h -> string_of_int h ^ "H"
  | Day -> "D"
  | Week -> "W"

let of_label s = List.find_opt (fun i -> String.equal (label i) s) all

(* 1970-01-01 was a Thursday: Monday 00:00 of that week was 3 days before. *)
let monday = -3. *. 86400.

let bar_start i t =
  if not (Float.is_finite t) then invalid_arg "Interval.bar_start: non-finite time";
  match i with
  | Week -> (Float.floor ((t -. monday) /. seconds Week) *. seconds Week) +. monday
  | _ -> Float.floor (t /. seconds i) *. seconds i

(* Weeks start on Monday, and so many hours on a Thursday, like the epoch. *)
let equal a b = Float.equal (seconds a) (seconds b) && Float.equal (bar_start a 0.) (bar_start b 0.)

(* Merge consecutive bars falling in the same interval bar: first open,
   highest high, lowest low, last close, summed volume, at the bar start. *)
let resample i src =
  ignore (seconds i : float);
  let n = Bars.length src in
  let out = Bars.create () in
  let k = ref 0 in
  while !k < n do
    let start = bar_start i (Bars.time src !k) in
    let open_ = Bars.open_ src !k in
    let high = ref (Bars.high src !k) and low = ref (Bars.low src !k) in
    let close = ref (Bars.close src !k) and volume = ref (Bars.volume src !k) in
    incr k;
    while !k < n && bar_start i (Bars.time src !k) = start do
      high := Float.max !high (Bars.high src !k);
      low := Float.min !low (Bars.low src !k);
      close := Bars.close src !k;
      volume := !volume +. Bars.volume src !k;
      incr k
    done;
    Bars.append out ~time:start ~open_ ~high:!high ~low:!low ~close:!close ~volume:!volume
  done;
  out
