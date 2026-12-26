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

let () =
  let check lo hi count =
    let t = Ticks.numeric ~lo ~hi ~count in
    let prev = ref neg_infinity in
    Array.iter (fun v ->
        if not (v >= lo && v <= hi && v > !prev && Float.is_finite v) then
          failwith (Printf.sprintf "tick %.17g after %.17g in [%.17g,%.17g]" v !prev lo hi);
        prev := v) t.values;
    assert (Array.length t.values <= 1000)
  in
  check 1.7e9 (1.7e9 +. 0.000001) 50;
  check (-.Float.max_float) Float.max_float 6;
  check 0. (Float.next_after 0. 1. *. 12.) 4;
  check nan 5. 10;
  check 5. infinity 10;
  check 1. 1. 5;
  check 0. 1. max_int;
  for i = 1 to 32 do
    let tiny = Float.next_after 0. 1. *. float_of_int i in
    assert (Ticks.nice_step tiny > 0.)
  done;
  assert (Array.length (Ticks.numeric ~lo:0. ~hi:1. ~count:max_int).values > 0);
  assert (Array.length (Ticks.log ~lo:1. ~hi:10. ~count:max_int).values <= 1000);
  for _ = 1 to 1000 do
    let lo = Float.ldexp (Random.float 2. -. 1.) (Random.int 2000 - 1000) in
    let hi = lo +. Float.ldexp (Float.abs lo) (Random.int 65 - 55) in
    check lo hi (1 + Random.int 50)
  done

let () =
  let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false in
  List.iter (fun t ->
      invalid (fun () -> Ticks.format_time ~with_time:true t);
      invalid (fun () -> Ticks.time ~x0:t ~x1:t ~px_per_sec:1. ~min_px:1.))
    [nan; infinity; neg_infinity; 1e20; -1e20];
  let wide = Ticks.time ~x0:0. ~x1:1e10 ~px_per_sec:1. ~min_px:1. in
  assert (Array.length wide > 0 && Array.length wide < 20000)

let () =
  let time i =
    assert (i >= 0);
    float_of_int i /. float_of_int max_int *. 86400.
  in
  ignore (Ticks.bars ~i0:0 ~i1:max_int ~time ~index_at:(fun _ -> 0) ~px_per_bar:1e-8 ~min_px:30.)

let () =
  let seconds y m = float_of_int (Ticks.days_of_civil y m 1) *. 86400. in
  let ticks = Ticks.time ~x0:(seconds 2025 1) ~x1:(seconds 2025 5) ~px_per_sec:(1. /. 86400.) ~min_px:30. in
  assert (Array.length ticks >= 3);
  Array.iteri (fun i (tick : Ticks.time_tick) ->
      if i > 0 then assert (tick.t -. ticks.(i - 1).t >= 30. *. 86400.)) ticks
