open Slice
module F = Stdlib_upstream_compatible.Float_u

let () =
  let spread = Axis.linear ~lo:0. ~hi:10. ~bins:20 in
  assert (Axis.bin spread 3.2 = 6);
  print_endline (Axis.label spread 6);
  let c = Axis.cuts [| 0.; 1.; 5. |] in
  Array.iter (fun v -> Printf.printf "%g->%d(%s) " v (Axis.bin c v) (Axis.label c (Axis.bin c v))) [| -1.; 0.; 0.5; 1.; 5.; 9. |];
  print_newline ();
  let t = Charts.create ~bins:[| 3; 2 |] in
  Charts.add t ~outcome:4. [| 0; 0 |];
  Charts.add t ~outcome:(-6.) [| 2; 0 |];
  Charts.add t ~outcome:2. [| 2; 1 |];
  Charts.select t ~chart:1 ~first:0 ~last:0;
  let #{ rows; total; _ } : Charts.group = Charts.kept t in
  assert (rows = 2 && F.to_float total = -2.)

(* Outcomes with runs (an AR(1)), facts that wander too: no link between them.
   A person takes the best range of any one chart. How often is the chance they
   are shown under 5%? *)
let gauss st = sqrt (-2. *. log (1. -. Random.State.float st 1.)) *. cos (6.283185307 *. Random.State.float st 1.)

let table st ~n ~phi ~planted =
  let bins = [| 24; 12; 20; 16 |] in
  let t = Charts.create ~bins in
  let facts = Array.make 4 0. and y = ref 0. and row = Array.make 4 0 in
  for i = 0 to n - 1 do
    y := (phi *. !y) +. (sqrt (1. -. (phi *. phi)) *. gauss st);
    Array.iteri (fun c b ->
        if c = 0 then row.(c) <- i * b / n
        else begin
          facts.(c) <- (phi *. facts.(c)) +. (sqrt (1. -. (phi *. phi)) *. gauss st);
          row.(c) <- max 0 (min (b - 1) (int_of_float ((facts.(c) +. 3.) /. 6. *. float b)))
        end) bins;
    let v = if planted <> 0. && row.(2) >= 12 then !y -. planted else !y in
    Charts.add t ~outcome:v row
  done;
  t

let best_pick t =
  let best = ref 0. and pick = ref (0, 0, 0) in
  let luck = Luck.create t in
  for chart = 0 to Charts.charts t - 1 do
    for first = 0 to Charts.bins t ~chart - 1 do
      for last = first to Charts.bins t ~chart - 1 do
        (* read the range off the bars, so it is one pass *)
        let rows = ref 0 and total = ref 0. in
        for i = first to last do
          let #{ rows = r; total = s; _ } : Charts.group = Charts.whole t ~chart i in
          rows := !rows + r; total := !total +. F.to_float s
        done;
        if !rows >= 30 then begin
          let #{ rows = n; mean; error; _ } : Charts.group = Charts.all t in
          let n = float n and r = float !rows in
          let score = if r = n then 0. else Float.abs ((!total /. r) -. F.to_float mean) /. (F.to_float error *. sqrt (n /. r -. 1.)) in
          if score > !best then (best := score; pick := (chart, first, last))
        end
      done
    done
  done;
  luck, !best, !pick

let () =
  List.iter (fun (phi, planted) ->
      let runs = 200 and under = ref 0 and naive = ref 0 in
      let t0 = Unix.gettimeofday () in
      for seed = 1 to runs do
        let st = Random.State.make [| seed |] in
        let t = table st ~n:2000 ~phi ~planted in
        let luck, best, (chart, first, last) = best_pick t in
        Charts.select t ~chart ~first ~last;
        assert (Float.abs (F.to_float (Luck.score luck) -. best) < 1e-9);
        while Luck.rounds luck < 99 do Luck.run luck ~rows:10_000 done;
        if F.to_float (Luck.chance luck) <= 0.05 then incr under;
        if best > 1.96 then incr naive
      done;
      Printf.printf "runs of trades %.2f, planted %.2f: chance <= 5%% in %d of %d; plain two-sigma test says real in %d (%.1f s)\n%!"
        phi planted !under runs !naive (Unix.gettimeofday () -. t0))
    [ (0., 0.); (0.9, 0.); (0.98, 0.); (0., 0.3); (0.9, 0.8) ]
