open Scale

let () =
  Random.init 147;
  for d = 0 to 9 do
    for _ = 1 to 100 do
      (* Binary fractions exactly representable at this decimal precision. *)
      let v = Float.ldexp (float_of_int (Random.int 1000000)) (Random.int 45 - d) in
      let want = Printf.sprintf "%.*f" d v and got = Text.fixed d v in
      if want <> got then failwith (Printf.sprintf "fixed %d %.17g: got %s, expected %s" d v got want)
    done
  done;
  assert (Text.fixed 9 12345678.125 = "12345678.125000000");
  assert (Text.fixed 2 1e30 = "1000000000000000019884624838656.00");
  assert (String.length (Text.fixed 9 Float.max_float) = 319);
  assert (Text.fixed 4 nan = "NaN" && Text.fixed 1 neg_infinity = "-inf")
