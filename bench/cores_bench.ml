(* scripts/bench.sh cores_bench. Record the day and build strategies before timing. *)
let events = 200_000
let jobs = 200

(* One execution every 16 events, in runs of 64 on the same side. *)
let record n =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  for i = 0 to n - 1 do
    let born = Hindsight.begin_event h in
    if i mod 16 = 15 then begin
      if i / 1024 mod 2 = 0 then Hindsight.executed h ~lots:1 ~side:Buy ~price:100 ~born
      else Hindsight.executed h ~lots:1 ~side:Sell ~price:101 ~born
    end;
    if i = 0 then begin
      Hindsight.resized h ~side:Buy ~price:100 ~by:1;
      Hindsight.resized h ~side:Sell ~price:101 ~by:1
    end;
    Hindsight.touch h ~bid:100 ~ask:101;
    Blind.Recorder.see r ~time:i 100
  done;
  Blind.finish r

let join limit =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let bid = Blind.Past.seen past in
    #{ bid; bid_size = Int.min 1 (Blind.Past.can_buy past ~limit);
       ask = bid + 1; ask_size = Int.min 1 (Blind.Past.can_sell past ~limit) })

let arithmetic seed =
  let x = ref seed in
  for _ = 1 to 2_000_000 do
    x := (!x * 1_664_525 + 1_013_904_223) land 0xffff_ffff
  done;
  !x

let measure run expected =
  Gc.full_major ();
  let gc = Gc.quick_stat () in
  let before = Sys.time () in
  let start = Unix.gettimeofday () in
  let results = run () in
  let wall = Unix.gettimeofday () -. start in
  let used = Sys.time () -. before in
  let after = Gc.quick_stat () in
  assert (results = expected);
  wall, used /. wall, after.minor_collections - gc.minor_collections,
  after.major_collections - gc.major_collections

let bench name n run =
  let expected = run 1 in
  let baseline = ref 0. in
  List.iter (fun cores ->
    let samples = Array.init 3 (fun _ -> measure (fun () -> run cores) expected) in
    Array.sort compare samples;
    let wall, used, minor, major = samples.(1) in
    if cores = 1 then baseline := wall;
    Printf.printf "%-12s %2d  %9.3f ms  %11.1f ns/job  %5.2fx  %4.1f CPUs  GC %d/%d\n%!"
      name cores (wall *. 1e3) (wall *. 1e9 /. float n) (!baseline /. wall) used minor major)
    [1; 2; 4; 8]

let () =
  Printf.printf "%d domains, median of 3, GC minor/major\n%!" (Cores.count ());
  let trivial = Array.init 100_000 Fun.id in
  let seeds = Array.init jobs succ in
  bench "succ 100k" (Array.length trivial) (fun cores -> Cores.map ~cores succ trivial);
  bench "arithmetic" jobs (fun cores -> Cores.map ~cores arithmetic seeds);
  let day = record events in
  let strategies = Array.init jobs (fun i -> join (1 + i mod 64)) in
  let run s = Blind.run day ~delay:2 ~post_only:true s in
  Printf.printf "%d strategies, %d events\n%!" jobs (Blind.Day.length day);
  bench "Blind.run" jobs (fun cores -> Cores.map ~cores run strategies)
