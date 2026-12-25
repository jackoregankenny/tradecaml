(* scripts/bench.sh cal_bench *)
open Cal
module F = Stdlib_upstream_compatible.Float_u

let run label step (query : float# -> int) =
  let n = 2_000_000 and checksum = ref 0 in
  let start = F.to_float (Civil.time_of_day (Civil.days 2020 1 1)) in
  let t = Unix.gettimeofday () and w = Gc.minor_words () in
  for i = 0 to n - 1 do
    let u = F.of_float (start +. float_of_int i *. step) in
    checksum := !checksum lxor query u
  done;
  let words = Gc.minor_words () -. w and elapsed = Unix.gettimeofday () -. t in
  Printf.printf "%-32s %7.2f ns/op  %8.5f words/op  (%d)\n%!" label
    (elapsed *. 1e9 /. float_of_int n) (words /. float_of_int n) !checksum

let () =
  run "NY offset, minute" 60. (Zone.offset_at Zone.new_york);
  run "US equities open, second" 1. (fun u -> Bool.to_int (Calendar.is_open Calendar.us_equities u));
  run "US equities session, minute" 60. (fun u ->
    let s = Calendar.session_of Calendar.us_equities u in
    if s.#date = min_int then 0 else int_of_float (F.to_float s.#closes -. F.to_float s.#opens));
  run "Globex trade date, minute" 60. (Calendar.trade_date Calendar.cme_globex);
  run "US equities next open, minute" 60. (fun u ->
    int_of_float (F.to_float (Calendar.next_open Calendar.us_equities u) -. F.to_float u));
  run "UTC next close, minute" 60. (fun u ->
    int_of_float (F.to_float (Calendar.next_close Calendar.always_open u) -. F.to_float u))
