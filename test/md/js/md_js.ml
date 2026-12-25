open Md

let check name ok = if not ok then (print_endline ("FAIL " ^ name); exit 1)

let () =
  check "32-bit ints" (max_int = 2_147_483_647);
  let i = Instrument.make ~symbol:"X" ~tick:1. () and p = max_int lsr 2 in
  check "inclusive tick and lot limits"
    (Instrument.to_ticks i (float_of_int p) = p && Instrument.to_lots i (float_of_int (-p)) = -p)
