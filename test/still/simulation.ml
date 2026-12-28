let rng = Random.State.make [| 451 |]
let u () = Random.State.float rng 1.
let normal () = sqrt (-2. *. log (1. -. u ())) *. cos (2. *. Float.pi *. u ())
let median a = Array.sort Int.compare a; a.(Array.length a / 2)

(* Skip the interval for the longer timing trials. *)
let delay t draw start fall stop =
  let open Inspect in
  let rec loop i =
    if i = stop then max_int
    else begin
      grow t i;
      A.set t.live i (draw () -. (if i >= start then fall else 0.));
      insert t i;
      update t i;
      t.length <- i + 1;
      if box (chance t) <= 0.05 then t.length - start else loop (i + 1)
    end
  in
  loop 0

let waits () =
  List.iter (fun m ->
    List.iter (fun fall ->
        let guesses = Array.make 121 0 in
        let stop = min (10 * m) (int_of_float (100. /. (fall *. fall))) in
        let actual = Array.mapi (fun i _ ->
            let a = Float.Array.init m (fun _ -> normal ()) in
            guesses.(i) <- Still.wait (Still.create a) ~worse:fall;
            delay (Inspect.create a) normal 0 fall stop) guesses in
        let a = median actual and b = median guesses in
        Printf.printf "m=%d fall=%.3f hit=%d median=%d wait=%d ratio=%.3f\n%!" m fall
          (Array.fold_left (fun n x -> n + Bool.to_int (x < max_int)) 0 actual) a b (float b /. float a);
        (* If half never noticed, the guess must be a long wait too. *)
        assert (float (min a stop) <= 1.5 *. float b && (a = max_int || float b <= 1.5 *. float a)))
      (if m = 2000 then [0.1; 0.25; 0.5; 1.] else [0.25; 0.5; 1.]))
    [250; 500; 1000; 2000]

let tails () =
  let a = normal () and b = normal () and c = normal () in
  normal () /. sqrt (a *. a +. b *. b +. c *. c)

(* How near is the guess for other shapes and lengths of backtest? *)
let shapes () =
  let near = ref 0 and total = ref 0 in
  List.iter (fun (name, draw) -> List.iter (fun m -> List.iter (fun fall ->
      let guesses = Array.make 61 0 and stop = min 4000 (20 * m) in
      let actual = Array.mapi (fun i _ ->
          let a = Float.Array.init m (fun _ -> draw ()) in
          guesses.(i) <- Still.wait (Still.create a) ~worse:fall;
          delay (Inspect.create a) draw 0 fall stop) guesses in
      let a = median actual and b = median guesses in
      if a <= 500 then begin
        let ratio = float b /. float a in
        incr total;
        if ratio >= 2. /. 3. && ratio <= 4. /. 3. then incr near;
        Printf.printf "%s, m=%d fall=%.2f median=%d wait=%d ratio=%.2f\n%!" name m fall a b ratio
      end) [0.25; 0.5; 1.; 3.]) [20; 60; 250; 1000; 5000])
    ["normal", normal; "lopsided", (fun () -> log (1. -. u ())); "fat tails", tails;
     "ticks", (fun () -> Float.round (1.5 *. normal ()) /. 1.5)];
  Printf.printf "Within a third for %d of %d\n%!" !near !total;
  assert (4 * !near >= 3 * !total)

(* Many equal results, which the proof doesn't cover. *)
let ties () =
  let two p () = if u () < p then 1. else 0. in
  let three p () = let x = u () in if x < p /. 2. then -1. else if x < p then 1. else 0. in
  let draws =
    ["one in 2", two 0.5; "one in 5", two 0.2; "one in 50", two 0.02;
     "5% trade", three 0.05; "20% trade", three 0.2;
     "ticks", (fun () -> Float.round (normal ())); "coarse ticks", (fun () -> Float.round (normal () /. 2.));
     "steady, rare loss", (fun () -> if u () < 0.9 then 1. else -9.);
     "2% trade", (fun () -> if u () < 0.98 then 0. else normal ())] in
  List.iter (fun m -> List.iter (fun (name, draw) ->
      let alerts = ref 0 in
      for _ = 1 to 400 do
        if delay (Inspect.create (Float.Array.init m (fun _ -> draw ()))) draw 0 0. 600 < max_int then incr alerts
      done;
      Printf.printf "%s, m=%d, 400 trials, ever alerted %d\n%!" name m !alerts;
      assert (!alerts <= 20)) draws)
    [1; 10; 60; 250; 4461]

let promises (name, draw) =
  let alerts = ref 0 and misses = ref 0 in
  for _ = 1 to 100 do
    let back = Float.Array.init 250 (fun _ -> draw ()) in
    if delay (Inspect.create back) draw 0 0. 1000 < max_int then incr alerts;
    let t = Still.create back and missed = ref false in
    for _ = 1 to 1000 do
      Still.add t (draw () -. 0.5);
      let #{ low; high } : Still.gap = Still.gap t in
      if not (Float_u.to_float low <= -0.5 && Float_u.to_float high >= -0.5) then missed := true
    done;
    if !missed then incr misses
  done;
  Printf.printf "%s, 100 trials, ever alerted %d, ever missed gap %d\n%!" name !alerts !misses;
  assert (!alerts <= 5 && !misses <= 5)

let () =
  if Array.length Sys.argv > 1 then (ties (); shapes ())
  else begin
    waits ();
    let late = Array.init 101 (fun _ ->
        delay (Inspect.create (Float.Array.init 1000 (fun _ -> normal ()))) normal 1000 0.5 2000) in
    let days = median late in
    Printf.printf "Median delay after 1000 unchanged days: %d\n%!" days;
    assert (days > 50 && days < 160);
    List.iter promises ["normal", normal; "fat tails", tails; "skew", (fun () -> log (1. -. u ()));
                        "three ticks", (fun () -> floor (u () *. 3.));
                        "mostly flat", (fun () -> if u () < 0.9 then 0. else normal ())]
  end
