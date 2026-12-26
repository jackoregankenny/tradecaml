include Test_at_price
include Test_ladder

let () =
  assert (max_int = 2_147_483_647);
  print_endline "ui in js: all checks passed"
