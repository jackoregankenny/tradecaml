(* Civil dates: Howard Hinnant's days_from_civil and civil_from_days.

   Invariant: [days] and the three parts of [civil] are inverse for every
   supported day number. The era arithmetic floors, so
   negative years and days work without special cases. *)

open Pure

let[@inline] check_month y m =
  if y < -5_000_000 || y > 5_000_000 || m < 1 || m > 12 then invalid_arg "Civil: year or month out of range"

let[@zero_alloc] days_in_month y m =
  check_month y m;
  match m with
  | 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let[@zero_alloc] days y m d =
  if d < 1 || d > days_in_month y m then invalid_arg "Civil.days: invalid date";
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = ((((153 * ((m + 9) mod 12)) + 2) / 5) + d) - 1 in
  (era * 146097) + (yoe * 365) + (yoe / 4) - (yoe / 100) + doy - 719468

let first = days (-5_000_000) 1 1
let last = days 5_000_000 12 31

let[@inline] check z =
  if z < first || z > last then invalid_arg "Civil: day out of range"

(* Shared Hinnant civil-from-days calculation, computed once. *)
let[@zero_alloc] [@inline] civil_parts z =
  check z;
  let z = z + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) + (if m <= 2 then 1 else 0) in
  #(y, m, d)

let[@zero_alloc] civil z = civil_parts z
let[@zero_alloc] year z = let #(y, _, _) = civil_parts z in y
let[@zero_alloc] month z = let #(_, m, _) = civil_parts z in m
let[@zero_alloc] day_of_month z = let #(_, _, d) = civil_parts z in d

let[@zero_alloc] weekday z = check z; (((z + 3) mod 7) + 7) mod 7

let[@inline] check_weekday wd =
  if wd < 0 || wd > 6 then invalid_arg "Civil: weekday out of range"

let[@zero_alloc] weekday_on_or_after day wd =
  check_weekday wd;
  let z = day + ((wd - weekday day + 7) mod 7) in
  check z;
  z

let[@zero_alloc] nth_weekday y m n wd =
  check_weekday wd;
  let last = days y m (days_in_month y m) in
  if n = -1 then last - ((weekday last - wd + 7) mod 7)
  else begin
    if n < 1 || n > 5 then invalid_arg "Civil.nth_weekday: invalid occurrence";
    let z = weekday_on_or_after (days y m 1) wd + (7 * (n - 1)) in
    if z > last then invalid_arg "Civil.nth_weekday: no such occurrence";
    z
  end

let seconds_per_day = 86400.
let[@zero_alloc] time_of_day d = check d; Float_u.of_float (float_of_int d *. seconds_per_day)

let[@zero_alloc] day_of_time t =
  let t = Float_u.to_float t in
  let d = Float.floor (t /. seconds_per_day) in
  if not Float.(d >= of_int first && d <= of_int last) then invalid_arg "Civil.day_of_time: out of range";
  (* A negative subnormal can divide to -0. *)
  if Float.(d = 0. && t < 0.) then -1 else int_of_float d
