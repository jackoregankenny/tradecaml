open Cal
module F = Stdlib_upstream_compatible.Float_u

let check ok = if not ok then failwith "cal_js"

let () =
  check (Sys.int_size = 32);
  List.iter (fun year ->
    let d = Civil.days year 12 31 in
    check (Civil.year d = year && Civil.month d = 12 && Civil.day_of_month d = 31);
    check (Civil.day_of_time (Civil.time_of_day d) = d);
    check (Calendar.trade_date Calendar.always_open (Civil.time_of_day d) = d))
    [-5_000_000; -400; 1900; 2000; 2099; 5_000_000];
  let d = Civil.days 2099 6 1 in
  check (Zone.offset_at Zone.new_york (Civil.time_of_day d) = -14400);
  let u = F.of_float (F.to_float (Civil.time_of_day (Civil.days 2024 11 29)) +. 54000.) in
  let s = Calendar.session_of Calendar.us_equities u in
  check (F.to_float s.#closes -. F.to_float u = 10800.);
  check (not (Calendar.is_open Calendar.us_equities s.#closes));
  check (Calendar.trade_date Calendar.cme_globex (Civil.time_of_day (Civil.days 2024 3 11)) = Civil.days 2024 3 11);
  check (Calendar.trade_date Calendar.always_open (F.of_float nan) = min_int);
  check (Float.is_nan (F.to_float (Calendar.next_close Calendar.always_open (F.of_float infinity))))

let () =
  let z = Option.get (Zone.find "America/New_York") in
  let day = Civil.days 2024 3 10 in
  let #(year, month, date) = Civil.civil day in
  check (year = 2024 && month = 3 && date = 10);
  let skipped = F.of_float (F.to_float (Civil.time_of_day day) +. 9000.) in
  check (Zone.is_skipped z skipped && not (Zone.is_repeated z skipped));
  let calendar = Calendar.with_exceptions Calendar.always_open [day, Closed] in
  check (F.to_float (Calendar.next_open calendar skipped) = F.to_float (Civil.time_of_day (day + 1)))
