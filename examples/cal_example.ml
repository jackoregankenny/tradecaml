open Cal
module F = Stdlib_upstream_compatible.Float_u

let () =
  let friday = Civil.days 2024 11 29 in
  let midnight = F.to_float (Civil.time_of_day friday) in
  let utc hour = F.of_float (midnight +. hour *. 3600.) in
  let s = Calendar.session_of Calendar.us_equities (utc 15.) in
  assert (s.#date = friday);
  assert (F.to_float s.#opens = F.to_float (utc 14.5));
  assert (F.to_float s.#closes = F.to_float (utc 18.));
  assert (not (Calendar.is_open Calendar.us_equities s.#closes))

let () =
  let monday = Civil.days 2024 3 11 in
  let sunday = F.of_float (F.to_float (Civil.time_of_day monday) -. 3600.) in
  assert (Calendar.trade_date Calendar.cme_globex sunday = monday);
  assert (Calendar.trade_date Calendar.always_open sunday = monday - 1);
  let custom = Calendar.with_exceptions Calendar.cme_globex [monday, Closed] in
  assert (not (Calendar.is_open custom sunday))
