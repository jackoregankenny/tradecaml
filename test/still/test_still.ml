let f = Float_u.to_float
let invalid call = match call () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"
let close a b = a = b || abs_float (a -. b) <= 1e-12 *. abs_float b
let interval (#{ low; high } : Still.gap) = f low, f high
let guess (#{ from; worse } : Still.change) = from, worse

let rng = Random.State.make [| 31 |]
let draw () = Random.State.float rng 10. -. 5.

let check_grid (t : Inspect.t) careful exact n (low, high) =
  (* Both ends are nan when nothing fits, and then this never holds. *)
  let holds g = low <= g && g <= high and fits = ref false in
  let survives g = let w, b = Naive.money (exact, exact) n g in w +. b < 20. in
  let candidate k g =
    let w, b = Naive.money careful n g in
    assert (close (Float.Array.get t.worse k) w);
    assert (close (Float.Array.get t.better k) b);
    w, b
  in
  let a, b = candidate 0 neg_infinity and c, d = candidate Inspect.last infinity in
  if a +. b >= 20. then assert (low <> neg_infinity || f (Inspect.extremes t).#low = neg_infinity)
  else assert (low = neg_infinity);
  if c +. d >= 20. then assert (high <> infinity || f (Inspect.extremes t).#high = infinity)
  else assert (high = infinity);
  if t.replayed > 0 then begin
    let worse = ref a and previous = ref neg_infinity in
    for k = 1 to Inspect.last - 1 do
      let g = Float.Array.get t.grid k in
      assert (Float.is_finite g && g >= !previous);
      let w, b = candidate k g in
      (* What the bets either side can't rule out must be in the answer. *)
      if !worse +. b < 20. then begin
        fits := true;
        if k > 1 then assert (holds !previous);
        assert (holds g)
      end;
      worse := w;
      previous := g
    done;
    if !worse +. d < 20. then (fits := true; assert (holds !previous));
    assert (if !fits then low <= high else Float.is_nan low && Float.is_nan high)
  end;
  (* Even just outside, a shift the careful bets keep must be in it. *)
  List.iter (fun edge ->
      if Float.is_finite edge then
        List.iter (fun part ->
            List.iter (fun g ->
                let w, b = Naive.money careful n g in
                if w +. b < 20. then assert (holds g))
              [edge -. part *. abs_float edge; edge +. part *. abs_float edge])
          [0x1p-52; 0x1p-51; 0x1p-50; 0x1p-49]) [low; high];
  (* Shifts between the guesses, and ones that make two results equal. *)
  for _ = 1 to 6 do
    let k = 1 + Random.State.int rng (Inspect.last - 2) and p = Random.State.float rng 1. in
    let a = Float.Array.get t.grid k and b = Float.Array.get t.grid (k + 1) in
    let between = (1. -. p) *. a +. p *. b in
    let pick column n = Float.Array.get column (Random.State.int rng n) in
    let level = pick t.live n -. pick t.back (Float.Array.length t.back) in
    List.iter (fun g -> if Float.is_finite g && survives g then assert (holds g)) [between; level]
  done

let run back live =
  let input = Float.Array.of_list (Array.to_list back) in
  let t = Still.create input and copy = Inspect.create input in
  Float.Array.fill input 0 (Array.length back) nan;
  let chances = Array.make (Array.length live) 1. and gaps = Array.make (Array.length live) (neg_infinity, infinity) in
  let wait = Naive.wait back 1. and exact = Naive.exact back live and careful = Naive.careful back live in
  assert (interval (Still.gap t) = (neg_infinity, infinity));
  assert (guess (Still.change t) = (0, true) && f (Still.chance t) = 1.);
  Array.iteri (fun i x ->
      let n = i + 1 in
      Still.add t x;
      Inspect.add copy x;
      let chance, from, worse = Naive.monitor exact n in
      assert (Still.length t = n);
      assert (close (f (Still.chance t)) chance);
      assert (guess (Still.change t) = (from, worse));
      assert (Still.wait t ~worse:1. = wait);
      let gap = interval (Still.gap t) in
      check_grid copy careful exact n gap;
      chances.(i) <- f (Still.chance t);
      gaps.(i) <- gap;
      List.iter (fun v -> invalid (fun () -> Still.add t v)) [nan; infinity; neg_infinity];
      assert (Still.length t = n && compare (interval (Still.gap t)) gap = 0);
      for j = 0 to i do
        assert (Float.equal (f (Still.result t j)) live.(j));
        assert (f (Still.chance_at t j) = chances.(j));
        assert (compare (interval (Still.gap_at t j)) gaps.(j) = 0)
      done) live;
  copy.replayed

let bad_inputs () =
  invalid (fun () -> Still.create (Float.Array.create 0));
  let t = Still.create (Float.Array.make 1 4.) in
  List.iter (fun v ->
      invalid (fun () -> Still.create (Float.Array.of_list [1.; v]));
      invalid (fun () -> Still.add t v)) [nan; infinity; neg_infinity];
  List.iter (fun worse -> invalid (fun () -> Still.wait t ~worse)) [0.; -0.; -1.; nan; infinity; neg_infinity];
  assert (Still.wait t ~worse:max_float = max_int);
  for n = 0 to 3 do
    List.iter (fun i ->
        invalid (fun () -> let _ = Still.result t i in ());
        invalid (fun () -> let _ = Still.chance_at t i in ());
        invalid (fun () -> let _ = Still.gap_at t i in ())) [min_int; -1; n; max_int];
    Still.add t (-0.);
    assert (Float.sign_bit (f (Still.result t n)))
  done

let properties () =
  let back = Float.Array.init 200 (fun _ -> draw ()) in
  let create transform = Still.create (Float.Array.map transform back) in
  let t = create Fun.id and up = create exp and down = create ( ~-. ) in
  let both = create (( +. ) 8.) in
  let near a b = Float.equal a b || abs_float (a -. b) < 1e-10 in
  for _ = 1 to 500 do
    let x = draw () -. 2. in
    Still.add t x;
    Still.add up (exp x);
    Still.add down (-.x);
    Still.add both (x +. 8.);
    assert (f (Still.chance t) = f (Still.chance up));
    assert (guess (Still.change t) = guess (Still.change up));
    let i, worse = guess (Still.change t) in
    assert (f (Still.chance t) = 1. || guess (Still.change down) = (i, not worse));
    assert (close (f (Still.chance t)) (f (Still.chance down)));
    let low, high = interval (Still.gap t) in
    let a, b = interval (Still.gap both) in
    assert (near low a && near high b)
  done

let () =
  bad_inputs ();
  ignore (run [| -0. |] [| 0.; -0.; max_float; -.max_float; min_float; 5e-324 |]);
  ignore (run (Array.make 50 0.) (Array.make 50 (-2.)));
  ignore (run (Array.make 20 max_float) (Array.make 24 (-.max_float)));
  ignore (run (Array.make 20 5e-324) (Array.make 24 0.));
  for i = 1 to 5 do
    let sample _ = if i mod 2 = 0 then Float.round (draw ()) else draw () in
    ignore (run (Array.init (i * 11) sample) (Array.init 42 (fun j -> sample j -. 2.)))
  done;
  let replayed = run (Array.init 100 (fun i -> if i = 0 then 100. else draw ())) (Array.init 150 (fun _ -> draw () -. 2.)) in
  assert (replayed >= 20);
  ignore (run (Array.make 1000 0.) (Array.make 10 1.));
  (* It never stops rising, so no constant shift explains it. *)
  ignore (run [| 0. |] (Array.init 30 (fun i -> float (i + 1))));
  properties ()

(* Whole numbers, so every shift that could matter is a multiple of half. *)
let () =
  for _ = 1 to 20 do
    let whole _ = Float.round (draw ()) in
    let back = Array.init (1 + Random.State.int rng 60) whole in
    let live = Array.init 120 (fun i -> whole i -. (if i < 60 then 0. else 2.)) in
    let t = Still.create (Float.Array.of_list (Array.to_list back)) and exact = Naive.exact back live in
    Array.iteri (fun i x ->
        Still.add t x;
        if i mod 10 = 9 then
          let low, high = interval (Still.gap t) in
          for k = -40 to 40 do
            let g = float k /. 2. in
            let w, b = Naive.money (exact, exact) (i + 1) g in
            assert (w +. b >= 20. || (low <= g && g <= high))
          done) live
  done

let () =
  let backtest = Float.Array.init 275 (fun i -> float (i mod 11 - 4)) in
  let t = Still.create backtest and shifted = Still.create backtest in
  assert (close (f (Still.expected t)) 1.);
  for i = 0 to 109 do
    Still.add t (float (i mod 11 - 8));
    Still.add shifted (float (i mod 11 + 992))
  done;
  let a, b = interval (Still.gap t) and c, d = interval (Still.gap shifted) in
  assert (abs_float (a +. 1000. -. c) < 0.3 && abs_float (b +. 1000. -. d) < 0.3);
  (* Even the smallest result yet, every day for years, can't overflow. *)
  let t = Still.create (Float.Array.make 1000 0.) in
  for i = 1 to 3000 do
    Still.add t (-. float i);
    let p = f (Still.chance t) and lo, hi = interval (Still.gap t) in
    assert (p > 0. && p <= 1. && not (lo > hi))
  done;
  assert (f (Still.chance t) < 1e-290 && Float.is_nan (f (Still.gap t).#low))

let expected a = f (Still.expected (Still.create (Float.Array.of_list a)))

let () =
  assert (expected [1e20; 3.; -1e20; -1.] = 0.5);
  assert (expected [1e20; 2e20; -3e20] = 0.);
  assert (expected (List.init 20 (fun _ -> max_float)) = max_float);
  assert (close (expected (List.init 1000 (fun i -> float i *. 0.1))) 49.95)

(* Equal results say nothing, however many there are. *)
let () =
  List.iter (fun m ->
      let t = Still.create (Float.Array.make m 0.) in
      for _ = 1 to 500 do
        Still.add t 0.;
        assert (f (Still.chance t) = 1. && guess (Still.change t) = (0, true))
      done;
      let low, high = interval (Still.gap t) in
      assert (low <= 0. && high >= 0.)) [1; 50; 4461; 28457]

(* Rounding must not rule out the true shift: neither the user's own, nor
   ours when we take the shift away again. *)
let () =
  let t = Still.create (Float.Array.make 1000 0.95) and huge = Still.create (Float.Array.make 1000 1e16) in
  for i = 1 to 200 do
    Still.add t (0.95 +. 0.1);
    Still.add huge (if i land 1 = 0 then 1e16 else 1e16 +. 2.);
    let low, high = interval (Still.gap t) in
    assert (low <= 0.1 && high >= 0.1);
    let low, high = interval (Still.gap huge) in
    assert (low <= 0.25 && high >= 0.25)
  done;
  let low, high = interval (Still.gap t) in
  assert (low > 0.099 && high < 0.101)

(* One wild result costs a few days, not the answer. *)
let () =
  List.iter (fun wild ->
      let t = Still.create (Float.Array.init 1000 (fun i -> if i = 0 then wild else draw ())) in
      for _ = 1 to 200 do Still.add t (draw () -. 2.) done;
      let low, high = interval (Still.gap t) in
      assert (low > -4. && low <= -2. && high >= -2. && high < 0.)) [0.; 1e6; -1e15; 1e40; -.max_float]

(* The change goes with the strongest evidence, even after a recovery. *)
let () =
  let t = Still.create (Float.Array.make 1000 1.) in
  for i = 0 to 29 do Still.add t (if i < 20 then -1. else 3.) done;
  assert (f (Still.chance t) < 0.05 && guess (Still.change t) = (0, true));
  for _ = 1 to 60 do Still.add t 3. done;
  let from, worse = guess (Still.change t) in
  assert (from >= 20 && not worse)

let () =
  invalid (fun () -> Short_still.create (Float.Array.make 32 0.));
  let t = Short_still.create (Float.Array.make 7 0.) in
  for i = 0 to 23 do Short_still.add t (float i) done;
  let chance = f (Short_still.chance t) in
  invalid (fun () -> Short_still.add t 24.);
  assert (Short_still.length t = 24 && f (Short_still.chance t) = chance);
  for i = 0 to 23 do assert (f (Short_still.result t i) = float i) done
