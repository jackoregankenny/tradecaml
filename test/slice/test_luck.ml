open Slice
module F = Stdlib_upstream_compatible.Float_u

(* The outcome and each chart have independent runs of good and bad values.
   In the daily case all charts also track the same 100-trade clock. *)
let gauss st = sqrt (-2. *. log (1. -. Random.State.float st 1.)) *. cos (6.283185307 *. Random.State.float st 1.)

let table st ~n ~phi ~planted ~daily =
  let bins = [| 24; 12; 20; 16 |] in
  let t = Charts.create ~bins in
  let facts = Array.make 4 0. and y = ref 0. and row = Array.make 4 0 in
  for i = 0 to n - 1 do
    y := (phi *. !y) +. (sqrt (1. -. (phi *. phi)) *. gauss st);
    let time = if daily then i mod 100 else i in
    let pattern = if daily then sin (6.283185307 *. float time /. 100.) else 0. in
    Array.iteri (fun c b ->
        if c = 0 then row.(c) <- time * b / (if daily then 100 else n)
        else begin
          facts.(c) <- (phi *. facts.(c)) +. (sqrt (1. -. (phi *. phi)) *. gauss st);
          row.(c) <- max 0 (min (b - 1) (int_of_float ((facts.(c) +. pattern +. 3.) /. 6. *. float b)))
        end) bins;
    let v = if planted <> 0. && row.(2) >= 12 then !y -. planted else !y in
    Charts.add t ~outcome:v row
  done;
  t

(* Take the best visible range, then try the remaining charts on the
   rows that survived. Stop if the second chart would not improve it. *)
let best_pick t previous =
  let best = ref previous and pick = ref None in
  let #{ rows = n; mean; error; _ } : Charts.group = Charts.all t in
  for chart = 0 to Charts.charts t - 1 do
    if Charts.first t ~chart < 0 then
      for first = 0 to Charts.bins t ~chart - 1 do
        let rows = ref 0 and total = ref 0. in
        for last = first to Charts.bins t ~chart - 1 do
          let #{ rows = r; total = s; _ } : Charts.group = Charts.bar t ~chart last in
          rows := !rows + r;
          total := !total +. F.to_float s;
          if !rows >= 30 && !rows < n then begin
            let r = float !rows in
            let score = Float.abs ((!total /. r) -. F.to_float mean)
                        /. (F.to_float error *. sqrt (float n /. r -. 1.)) in
            if score > !best then begin
              best := score;
              pick := Some (chart, first, last)
            end
          end
        done
      done
  done;
  match !pick with
  | None -> previous
  | Some (chart, first, last) ->
    Charts.select t ~chart ~first ~last;
    !best

(* 95% Wilson interval for the share at or below 5%. *)
let report label hits runs =
  let z = 1.96 and n = float runs in
  let p = float hits /. n in
  let d = 1. +. z *. z /. n in
  let centre = (p +. z *. z /. (2. *. n)) /. d in
  let half = z *. sqrt ((p *. (1. -. p) +. z *. z /. (4. *. n)) /. n) /. d in
  Printf.printf "  %s %d/%d (%.1f%%, 95%% interval %.1f-%.1f%%)\n%!" label hits runs
    (100. *. p) (100. *. (centre -. half)) (100. *. (centre +. half))

let () =
  let start = Unix.gettimeofday () in
  (* Nineteen slides plus the original give a smallest chance of 5%.
     The regular suite makes a few trials. For the README we made 3,000:
     scripts/build.sh ./test/slice/test_luck.exe
     _build/default/test/slice/test_luck.exe 3000 *)
  let smoke = Array.length Sys.argv > 1 && Sys.argv.(1) = "--smoke" in
  let runs = if smoke then 20 else if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 150 in
  let n = 1000 and rounds = 19 in
  List.iter (fun (phi, planted, daily) ->
      let one = ref 0 and two = ref 0 and naive = ref 0 in
      for seed = 1 to runs do
        let st = Random.State.make [| seed |] in
        let t = table st ~n ~phi ~planted ~daily in
        let luck = Luck.create t in
        let judge best hits =
          assert (Float.abs (F.to_float (Luck.score luck) -. best) < 1e-8);
          while Luck.rounds luck < rounds do Luck.run luck ~rows:n done;
          if F.to_float (Luck.chance luck) <= 0.05 then incr hits
        in
        let best = best_pick t 0. in
        judge best one;
        if best > 1.96 then incr naive;
        if planted = 0. then judge (best_pick t best) two
      done;
      if not smoke then begin
        Printf.printf "runs %.2f, planted %.2f, daily %b, plain two-sigma %d/%d\n" phi planted daily !naive runs;
        report "one" !one runs;
        if planted = 0. then report "up to two" !two runs
      end)
    [0., 0., false; 0.9, 0., false; 0.98, 0., false; 0.9, 0., true; 0., 0.3, false; 0.9, 0.8, false];
  Printf.printf "Luck honesty check, %d trials per case, %.2f s\n%!" runs (Unix.gettimeofday () -. start)
