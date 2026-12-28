let f = Float_u.to_float
let invalid call = match call () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"
let close a b = a = b || abs_float (a -. b) <= 1e-12 *. abs_float b
let interval (#{ low; high } : Still.gap) = f low, f high
let guess (#{ from; worse } : Still.change) = from, worse

let check_grid (t : Inspect.t) z n (low, high) =
  assert (low <= high);
  let candidate k g =
    let w, b = Naive.money z n g in
    assert (close (Float.Array.get t.worse k) w);
    assert (close (Float.Array.get t.better k) b);
    if w +. b < 20. then assert (low <= g && g <= high);
    w, b
  in
  let a, b = candidate 0 neg_infinity and c, d = candidate Inspect.last infinity in
  if a +. b >= 20. then assert (low > neg_infinity || f (Inspect.extremes t).#low = neg_infinity);
  if c +. d >= 20. then assert (high < infinity || f (Inspect.extremes t).#high = infinity);
  if t.replayed > 0 then begin
    let previous = ref neg_infinity in
    for k = 1 to Inspect.last - 1 do
      let g = Float.Array.get t.grid k in
      assert (Float.is_finite g && g >= !previous);
      let w, b = candidate k g in
      if w +. b < 20. then begin
        if k > 1 then assert (low <= !previous);
        if k + 1 < Inspect.last then assert (high >= Float.Array.get t.grid (k + 1))
      end;
      previous := g
    done
  end

let run back live =
  let input = Float.Array.of_list (Array.to_list back) in
  let t = Still.create input and copy = Inspect.create input in
  Float.Array.fill input 0 (Array.length back) nan;
  let chances = Array.make (Array.length live) 1. and gaps = Array.make (Array.length live) (neg_infinity, infinity) in
  let wait = Naive.wait back 1. in
  assert (interval (Still.gap t) = (neg_infinity, infinity));
  assert (guess (Still.change t) = (0, true) && f (Still.chance t) = 1.);
  Array.iteri (fun i x ->
      let n = i + 1 in
      Still.add t x;
      Inspect.add copy x;
      let z = Naive.scores back live n in
      let chance, from, worse = Naive.monitor z n in
      assert (Still.length t = n);
      assert (close (f (Still.chance t)) chance);
      assert (guess (Still.change t) = (from, worse));
      assert (Still.wait t ~worse:1. = wait);
      let gap = interval (Still.gap t) in
      check_grid copy z n gap;
      chances.(i) <- f (Still.chance t);
      gaps.(i) <- gap;
      List.iter (fun v -> invalid (fun () -> Still.add t v)) [nan; infinity; neg_infinity];
      assert (Still.length t = n && interval (Still.gap t) = gap);
      for j = 0 to i do
        assert (Float.equal (f (Still.result t j)) live.(j));
        assert (f (Still.chance_at t j) = chances.(j));
        assert (interval (Still.gap_at t j) = gaps.(j))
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

let rng = Random.State.make [| 31 |]
let draw () = Random.State.float rng 10. -. 5.

let properties () =
  let back = Float.Array.init 200 (fun _ -> draw ()) in
  let create transform = Still.create (Float.Array.map transform back) in
  let t = create Fun.id and up = create exp and down = create ( ~-. ) in
  let both = create (( +. ) 8.) and shift = create Fun.id in
  let near a b = a = b || abs_float (a -. b) < 1e-10 in
  for _ = 1 to 500 do
    let x = draw () -. 2. in
    Still.add t x;
    Still.add up (exp x);
    Still.add down (-.x);
    Still.add both (x +. 8.);
    Still.add shift (x +. 8.);
    assert (f (Still.chance t) = f (Still.chance up));
    assert (guess (Still.change t) = guess (Still.change up));
    let i, worse = guess (Still.change t) in
    assert (guess (Still.change down) = (i, not worse));
    assert (close (f (Still.chance t)) (f (Still.chance down)));
    let low, high = interval (Still.gap t) in
    let a, b = interval (Still.gap both) and c, d = interval (Still.gap shift) in
    assert (near low a && near high b && near (low +. 8.) c && near (high +. 8.) d)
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
  properties ()

let () =
  let backtest = Float.Array.init 275 (fun i -> float (i mod 11 - 4)) in
  let t = Still.create backtest and shifted = Still.create backtest in
  assert (close (f (Still.expected t)) 1.);
  assert (close (f (Still.expected (Still.create (Float.Array.make 20 max_float)))) max_float);
  for i = 0 to 109 do
    Still.add t (float (i mod 11 - 8));
    Still.add shifted (float (i mod 11));
    let a, b = interval (Still.gap t) and c, d = interval (Still.gap shifted) in
    assert (close (a +. 8.) c && close (b +. 8.) d)
  done;
  (* Even the smallest result yet, every day for years, can't overflow. *)
  let t = Still.create (Float.Array.make 1000 0.) in
  for i = 1 to 3000 do
    Still.add t (-. float i);
    let p = f (Still.chance t) and lo, hi = interval (Still.gap t) in
    assert (p > 0. && p <= 1. && lo <= hi)
  done;
  assert (f (Still.chance t) < 1e-290)

let () =
  invalid (fun () -> Short_still.create (Float.Array.make 32 0.));
  let t = Short_still.create (Float.Array.make 7 0.) in
  for i = 0 to 23 do Short_still.add t (float i) done;
  let chance = f (Short_still.chance t) in
  invalid (fun () -> Short_still.add t 24.);
  assert (Short_still.length t = 24 && f (Short_still.chance t) = chance);
  for i = 0 to 23 do assert (f (Short_still.result t i) = float i) done
