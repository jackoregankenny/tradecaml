(* Axis tick generation: "nice" numeric steps and calendar-aware time
   steps. Times are seconds since the Unix epoch, interpreted in UTC. *)

(* ---- Numbers ---- *)

let[@inline] nice_step raw =
  if not (raw > 0.) then 1.
  else if raw <= 1e-323 then raw
  else if raw > 1e308 then Float.max_float
  else
    let b = 10. ** Float.floor (log10 raw) in
    let f = raw /. b in
    (if f <= 1. then 1. else if f <= 2. then 2. else if f <= 5. then 5. else 10.)
    *. b

let decimals_for step =
  if not (step > 0. && step < 1.) then 0 else Int.max 0 (int_of_float (Float.ceil (-.log10 step -. 1e-9)))

type numeric = { step : float; decimals : int; values : float array }

let numeric ~lo ~hi ~count =
  if not (Float.is_finite lo && Float.is_finite hi && lo <= hi) then
    { step = nan; decimals = 0; values = [||] }
  else begin
    let count = float_of_int (Int.max 1 (Int.min 1000 count)) in
    let span = hi -. lo in
    let raw = if Float.is_finite span then span /. count else (hi /. count) -. (lo /. count) in
    let step = nice_step (if raw = 0. then span else raw) in
    let first = Float.ceil (lo /. step) and last = Float.floor (hi /. step) in
    (* Bound the difference before conversion. Near the precision limit,
       adjacent multiples can round to the same tick or outside the view. *)
    let n = int_of_float (Float.min 1000. (Float.max 0. (last -. first +. 1.))) in
    let values = Array.make n 0. and used = ref 0 in
    for i = 0 to n - 1 do
      let x = (first +. float_of_int i) *. step in
      if x >= lo && x <= hi && (!used = 0 || values.(!used - 1) < x) then begin
        values.(!used) <- x;
        incr used
      end
    done;
    { step; decimals = decimals_for step; values = if !used = n then values else Array.sub values 0 !used }
  end

(* Log scale: positions evenly spaced in log space, each rounded to a nice
   value near the local step, so labels stay round and spacing stays even on
   screen. [lo] and [hi] are prices (> 0). *)
let log ~lo ~hi ~count =
  if not (lo > 0. && hi > lo && Float.is_finite hi) then { step = nan; decimals = 0; values = [||] }
  else begin
    let a = Stdlib.log lo and b = Stdlib.log hi in
    let n = Int.max 2 (Int.min 999 count) in
    let d = (b -. a) /. float_of_int n in
    let acc = ref [] and decimals = ref 0 and last = ref neg_infinity in
    for k = 0 to n do
      let p = exp (a +. (float_of_int k *. d)) in
      (* A quarter of the local spacing, at most half the value: round enough
         to read, fine enough that every interior candidate stays in range. *)
      let step = nice_step (Float.min (p *. (exp d -. 1.) /. 4.) (p /. 2.)) in
      let v = Float.round (p /. step) *. step in
      if v >= lo && v <= hi && v > !last *. (1. +. 1e-9) && v > 0. then begin
        acc := v :: !acc;
        last := v;
        decimals := Int.max !decimals (decimals_for step)
      end
    done;
    let values = Array.of_list (List.rev !acc) in
    { step = nan; decimals = !decimals; values }
  end

let format_number = Text.number

(* ---- Calendar (proleptic Gregorian, UTC) ---- *)

(* Howard Hinnant's days_from_civil / civil_from_days. *)
let days_of_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let mp = (m + 9) mod 12 in
  let doy = (((153 * mp) + 2) / 5) + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let civil_of_days z =
  let z = z + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) in
  ((if m <= 2 then y + 1 else y), m, d)

let day = 86400.
(* Keep whole seconds exact and leave headroom for the civil-date offsets
   on 32-bit ints. Validate before any float-to-int conversion or loop. *)
let valid_time t = Float.abs t <= 1e9 *. day

let days_of_time t =
  if not (valid_time t) then invalid_arg "Ticks: time outside calendar range";
  int_of_float (Float.floor (t /. day))
let time_of_days d = float_of_int d *. day

let days_in_month y m =
  match m with
  | 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

external get : ('a : value mod separable). 'a iarray -> int -> 'a @@ portable = "%array_safe_get"

let month_names =
  [: "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" :]

let weekday_names = [: "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" :]

(* ---- Time ticks ---- *)

type unit_ = Seconds of float | Days of int | Months of int | Years of int

type time_tick = {
  t : float;
  label : string;
  weight : int;  (* 0 time of day, 1 day, 2 month, 3 year *)
}

external length : ('a : value mod separable). 'a iarray -> int @@ portable = "%array_length"

let candidates =
  [: Seconds 1.; Seconds 2.; Seconds 5.; Seconds 10.; Seconds 15.; Seconds 30.;
     Seconds 60.; Seconds 120.; Seconds 300.; Seconds 600.; Seconds 900.;
     Seconds 1800.; Seconds 3600.; Seconds 7200.; Seconds 10800.;
     Seconds 21600.; Seconds 43200.; Days 1; Days 2; Days 5; Days 10;
     Months 1; Months 2; Months 3; Months 6; Years 1; Years 2; Years 5;
     Years 10; Years 25; Years 50; Years 100 :]

let approx_seconds = function
  | Seconds s -> s
  | Days d -> float_of_int d *. day
  | Months m -> float_of_int m *. 30.44 *. day
  | Years y -> float_of_int y *. 365.25 *. day

let choose_unit ~span ~px_per_sec ~min_px =
  let rec go i =
    if i >= length candidates - 1 then get candidates i
    else if approx_seconds (get candidates i) >= span /. 10000.
            && approx_seconds (get candidates i) *. px_per_sec >= min_px then get candidates i
    else go (i + 1)
  in
  go 0

let pad2 = Text.pad2

let label_for ~unit_ t =
  let dd = days_of_time t in
  let sod = int_of_float (t -. time_of_days dd) in
  let y, m, d = civil_of_days dd in
  if sod = 0 && d = 1 && m = 1 then { t; label = string_of_int y; weight = 3 }
  else if sod = 0 && d = 1 then { t; label = get month_names (m - 1); weight = 2 }
  else if sod = 0 then { t; label = string_of_int d; weight = 1 }
  else
    let hh = sod / 3600 and mm = sod / 60 mod 60 and ss = sod mod 60 in
    let label =
      match unit_ with
      | Seconds s when s < 60. -> pad2 hh ^ ":" ^ pad2 mm ^ ":" ^ pad2 ss
      | _ -> pad2 hh ^ ":" ^ pad2 mm
    in
    { t; label; weight = 0 }

(* Every tick of [unit_] in [x0, x1], in time order. *)
let ticks_of_unit ~unit_ ~x0 ~x1 =
  if not (valid_time x0 && valid_time x1) then invalid_arg "Ticks: time outside calendar range";
  let acc = ref [] in
  let add t = if t >= x0 && t <= x1 then acc := label_for ~unit_ t :: !acc in
  (match unit_ with
  | Seconds s ->
      let t = ref (Float.ceil (x0 /. s) *. s) in
      while !t <= x1 do
        add !t;
        t := !t +. s
      done
  | Days _ | Months _ | Years _ ->
      let y0, m0, _ = civil_of_days (days_of_time x0) in
      let y1, _, _ = civil_of_days (days_of_time x1) in
      (match unit_ with
      | Days step ->
          let y = ref y0 and m = ref m0 in
          while time_of_days (days_of_civil !y !m 1) <= x1 do
            let dim = days_in_month !y !m in
            let d = ref 1 in
            while !d <= dim - (step / 2) do
              add (time_of_days (days_of_civil !y !m !d));
              d := !d + step
            done;
            if !m = 12 then (incr y; m := 1) else incr m
          done
      | Months step ->
          let y = ref y0 and m = ref m0 in
          while time_of_days (days_of_civil !y !m 1) <= x1 do
            if (!m - 1) mod step = 0 then add (time_of_days (days_of_civil !y !m 1));
            if !m = 12 then (incr y; m := 1) else incr m
          done
      | Years step ->
          for y = y0 to y1 do
            if y mod step = 0 then add (time_of_days (days_of_civil y 1 1))
          done
      | Seconds _ -> ()));
  List.rev !acc

let time ~x0 ~x1 ~px_per_sec ~min_px =
  let unit_ = choose_unit ~span:(x1 -. x0) ~px_per_sec ~min_px in
  (* Calendar units have variable lengths. Check the actual spacing too. *)
  let last = ref neg_infinity in
  let spaced tick =
    if (tick.t -. !last) *. px_per_sec < min_px then false
    else (last := tick.t; true)
  in
  Array.of_list (List.filter spaced (ticks_of_unit ~unit_ ~x0 ~x1))

(* Label for a bar at time [t] standing in for a tick of [weight]: the bar's
   own year, month, day or time of day. *)
let label_at ~unit_ ~weight t =
  let dd = days_of_time t in
  let y, m, d = civil_of_days dd in
  match weight with
  | 3 -> string_of_int y
  | 2 -> get month_names (m - 1)
  | 1 -> string_of_int d
  | _ ->
      let sod = int_of_float (t -. time_of_days dd) in
      let hh = sod / 3600 and mm = sod / 60 mod 60 and ss = sod mod 60 in
      (match unit_ with
      | Seconds s when s < 60. -> pad2 hh ^ ":" ^ pad2 mm ^ ":" ^ pad2 ss
      | _ -> pad2 hh ^ ":" ^ pad2 mm)

let bars ~i0 ~i1 ~time ~index_at ~px_per_bar ~min_px =
  if i0 < 0 then invalid_arg "Ticks.bars: negative index";
  if i1 <= i0 || not (px_per_bar > 0.) then [||]
  else begin
    (* Typical bar interval: the median of a few sampled gaps, so session
       breaks don't make the bars look longer than they are. *)
    let samples = Int.min 15 (i1 - i0) in
    let span = i1 - i0 - 1 and divisor = Int.max 1 (samples - 1) in
    let gaps =
      Array.init samples (fun s ->
          (* Divide before multiplying so the sample stays in [i0, i1). *)
          let i = i0 + (s * (span / divisor)) + (s * (span mod divisor) / divisor) in
          time (i + 1) -. time i)
    in
    Array.sort Float.compare gaps;
    let interval = gaps.(samples / 2) in
    if not (interval > 0.) then [||]
    else begin
      let x0 = time i0 and x1 = time i1 in
      let unit_ = choose_unit ~span:(x1 -. x0) ~px_per_sec:(px_per_bar /. interval) ~min_px in
      let kept = ref [] in
      List.iter
        (fun (k : time_tick) ->
          let i = index_at k.t in
          if i >= i0 && i <= i1 then begin
            let tick =
              { t = float_of_int i; label = label_at ~unit_ ~weight:k.weight (time i);
                weight = k.weight }
            in
            match !kept with
            | prev :: rest when (tick.t -. prev.t) *. px_per_bar < min_px ->
                if tick.weight > prev.weight then kept := tick :: rest
            | _ -> kept := tick :: !kept
          end)
        (ticks_of_unit ~unit_ ~x0 ~x1);
      Array.of_list (List.rev !kept)
    end
  end

(* Full timestamp for crosshair labels, e.g. "Tue 14 Mar '23  09:31". *)
let format_time ~with_time t =
  let dd = days_of_time t in
  let y, m, d = civil_of_days dd in
  let wd = get weekday_names (((dd mod 7) + 7 + 3) mod 7) in
  let date =
    wd ^ " " ^ string_of_int d ^ " " ^ get month_names (m - 1) ^ " '" ^ pad2 (((y mod 100) + 100) mod 100)
  in
  if not with_time then date
  else
    let sod = int_of_float (t -. time_of_days dd) in
    date ^ "  " ^ pad2 (sod / 3600) ^ ":" ^ pad2 (sod / 60 mod 60)
