module F = Stdlib_upstream_compatible.Float_u

let () =
  (* Daily profit in ticks. The backtest made one tick a day on average. *)
  let backtest = Float.Array.init 275 (fun i -> float (i mod 11 - 4)) in
  let t = Still.create backtest in
  assert (Still.wait t ~worse:4. = 16);
  for i = 0 to 109 do
    Still.add t (float (i mod 11 - 8))
  done;
  let #{ low; high } : Still.gap = Still.gap t in
  assert (F.to_float (Still.chance_at t 13) > 0.05);
  assert (F.to_float (Still.chance_at t 14) <= 0.05);
  let #{ from; worse } : Still.change = Still.change t in
  assert (from = 0 && worse);
  assert (F.to_float low <= -4. && F.to_float high >= -4.);
  assert (F.to_float low > -5.04 && F.to_float high < -2.99)
