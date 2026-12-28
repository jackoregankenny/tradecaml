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
      update t i (coin (A.length t.back + i));
      t.length <- i + 1;
      if box (chance t) <= 0.05 then t.length - start else loop (i + 1)
    end
  in
  loop 0

let waits full =
  List.iter (fun m ->
    List.iter (fun fall ->
        let guesses = Array.make (if full then 151 else 121) 0 in
        let actual = Array.mapi (fun i _ ->
            let a = Float.Array.init m (fun _ -> normal ()) in
            guesses.(i) <- Still.wait (Still.create a) ~worse:fall;
            delay (Inspect.create a) normal 0 fall (min (10 * m) (int_of_float (100. /. (fall *. fall))))) guesses in
        let a = median actual and b = median guesses in
        Printf.printf "m=%d fall=%.3f hit=%d median=%d wait=%d ratio=%.3f\n%!" m fall
          (Array.fold_left (fun n x -> n + Bool.to_int (x < max_int)) 0 actual) a b (float b /. float a);
        assert (float a <= 1.5 *. float b && float b <= 1.5 *. float a))
      (if full then [0.1; 0.15; 0.2; 0.25; 0.5; 1.]
       else if m = 2000 then [0.1; 0.25; 0.5; 1.] else [0.25; 0.5; 1.]))
    [250; 500; 1000; 2000]

let tails () =
  let a = normal () and b = normal () and c = normal () in
  normal () /. sqrt (a *. a +. b *. b +. c *. c)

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
  if Array.length Sys.argv > 1 then waits true
  else begin
    waits false;
    let late = Array.init 101 (fun _ ->
        delay (Inspect.create (Float.Array.init 1000 (fun _ -> normal ()))) normal 1000 0.5 2000) in
    let days = median late in
    Printf.printf "Median delay after 1000 unchanged days: %d\n%!" days;
    assert (days > 50 && days < 160);
    List.iter promises ["normal", normal; "fat tails", tails; "skew", (fun () -> log (1. -. u ()));
                        "ties", (fun () -> floor (u () *. 3.))]
  end
