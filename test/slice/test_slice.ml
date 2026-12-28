open Slice
module Model = Naive_charts

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

(* The simple version gets to a mean and an error by another route, so the
   last digits differ. Totals of whole numbers may not. *)
let near a b =
  assert ((Float.is_nan a && Float.is_nan b) || Float.abs (a -. b) <= 1e-9 *. Float.max 1. (Float.abs b))
let same a b = near (Float_u.to_float a) (Float_u.to_float b)

let group (a : Charts.group) (b : Model.group) =
  let #{ rows; total; mean; error } : Charts.group = a in
  let #{ rows = n; total = sum; mean = avg; error = se } : Model.group = b in
  assert (rows = n);
  assert (Float_u.to_float total = Float_u.to_float sum);
  same mean avg;
  same error se

let check t m =
  assert (Charts.length t = Model.length m);
  assert (Charts.charts t = Model.charts m);
  group (Charts.all t) (Model.all m);
  group (Charts.kept t) (Model.kept m);
  for chart = 0 to Charts.charts t - 1 do
    assert (Charts.first t ~chart = Model.first m ~chart);
    assert (Charts.last t ~chart = Model.last m ~chart);
    assert (Charts.bins t ~chart = Model.bins m ~chart);
    for bar = 0 to Charts.bins t ~chart - 1 do
      group (Charts.bar t ~chart bar) (Model.bar m ~chart bar);
      group (Charts.whole t ~chart bar) (Model.whole m ~chart bar)
    done;
    for row = 0 to Charts.length t - 1 do
      assert (Charts.place t ~chart row = Model.place m ~chart row)
    done
  done;
  for row = 0 to Charts.length t - 1 do
    assert (Charts.outcome t row = Model.outcome m row -. Model.outcome m 0)
  done

let bad_inputs t m =
  let bad f = invalid f; check t m in
  let n = Charts.charts t and width = Charts.bins t ~chart:0 in
  let bars = Array.make n 0 in
  List.iter (fun outcome -> bad (fun () -> Charts.add t ~outcome bars)) [nan; infinity; neg_infinity; 1e200; -1.1e100];
  bad (fun () -> Charts.add t ~outcome:1. [||]);
  bad (fun () -> Charts.add t ~outcome:1. (Array.make (n + 1) 0));
  List.iter (fun bar ->
      bars.(n - 1) <- bar;
      bad (fun () -> Charts.add t ~outcome:1. bars))
    [min_int; -2; Charts.bins t ~chart:(n - 1); 255; max_int];
  List.iter (fun chart ->
      bad (fun () -> Charts.focus t ~chart);
      bad (fun () -> Charts.clear t ~chart);
      bad (fun () -> Charts.select t ~chart ~first:0 ~last:0);
      bad (fun () -> Charts.first t ~chart);
      bad (fun () -> Charts.last t ~chart);
      bad (fun () -> Charts.bins t ~chart);
      bad (fun () -> let _ = Charts.bar t ~chart 0 in ());
      bad (fun () -> let _ = Charts.whole t ~chart 0 in ()))
    [min_int; -1; n; max_int];
  List.iter (fun bar ->
      bad (fun () -> let _ = Charts.bar t ~chart:0 bar in ());
      bad (fun () -> let _ = Charts.whole t ~chart:0 bar in ()))
    [min_int; -1; width; max_int];
  List.iter (fun (first, last) -> bad (fun () -> Charts.select t ~chart:0 ~first ~last))
    [min_int, 0; -1, -1; 0, width; 1, 0; 0, max_int]

let random_charts ?(from = 0.) bins steps =
  let t = Charts.create ~bins and m = Model.create ~bins in
  let rng = Random.State.make [| steps |] in
  let random n = Random.State.int rng n in
  let row = Array.make (Array.length bins) 0 in
  check t m;
  for i = 1 to steps do
    let chart = random (Array.length bins) in
    begin match random 10 with
    | 0 | 1 -> Charts.focus t ~chart; Model.focus m ~chart
    | 2 | 3 -> Charts.clear t ~chart; Model.clear m ~chart
    | 4 | 5 | 6 ->
      let first = random bins.(chart) in
      let last = first + random (bins.(chart) - first) in
      Charts.select t ~chart ~first ~last;
      Model.select m ~chart ~first ~last
    | _ ->
      Array.iteri (fun j width -> row.(j) <- if random 6 = 0 then -1 else random width) bins;
      let outcome = from +. float (random 201 - 100) in
      Charts.add t ~outcome row;
      Model.add m ~outcome row;
      Array.fill row 0 (Array.length row) max_int
    end;
    check t m;
    if i = 100 then bad_inputs t m
  done

let growth () =
  let bins = [| 255; 1; 4 |] in
  let t = Charts.create ~bins and m = Model.create ~bins in
  Charts.select t ~chart:0 ~first:254 ~last:254;
  Model.select m ~chart:0 ~first:254 ~last:254;
  for i = 0 to 17_000 do
    let row = [| i mod 256 - 1; 0; i mod 5 - 1 |] and outcome = float (i - 1000) in
    Charts.add t ~outcome row;
    Model.add m ~outcome row;
    if i mod 4096 <= 1 then check t m
  done;
  Charts.select t ~chart:2 ~first:1 ~last:3;
  Model.select m ~chart:2 ~first:1 ~last:3;
  check t m;
  Charts.clear t ~chart:0;
  Model.clear m ~chart:0;
  check t m

let axes () =
  let edges axis =
    let last = Axis.bins axis - 1 in
    let test v =
      let i = Axis.bin axis v in
      assert (i >= 0 && i <= last);
      assert (i = 0 || Axis.low axis i <= v);
      assert (i = last || v < Axis.high axis i)
    in
    assert (Axis.bin axis nan = -1);
    test neg_infinity;
    test infinity;
    for i = 0 to last do
      let lo = Axis.low axis i and hi = Axis.high axis i in
      assert (lo <= hi);
      if i > 0 then assert (Axis.high axis (i - 1) = lo);
      List.iter (fun v -> test (Float.pred v); test v; test (Float.succ v)) [lo; hi]
    done;
    List.iter (fun i ->
        invalid (fun () -> Axis.low axis i);
        invalid (fun () -> Axis.high axis i);
        invalid (fun () -> Axis.label axis i)) [-1; last + 1]
  in
  List.iter (fun (lo, hi) ->
      for bins = 1 to 255 do
        let a = Axis.linear ~lo ~hi ~bins in
        assert (Axis.low a 0 = lo && Axis.high a (bins - 1) = hi);
        edges a
      done)
    [0., 10.; -3.2, 0.1; 0., 1e-310; 0., Float.succ 0.; 1., Float.succ 1.;
     -.max_float, max_float; 0., max_float; -1e308, 1e307];
  let spread = Axis.linear ~lo:0. ~hi:10. ~bins:20 in
  assert (Axis.bin spread 3.2 = 6 && Axis.label spread 6 = "3 to 3.5");
  assert (Axis.span spread ~first:6 ~last:9 = "3 to 5" && Axis.edge spread 20 = "10");
  let cuts = [| 0.; 1.; 5. |] in
  let axis = Axis.cuts cuts in
  cuts.(1) <- 9.;
  edges axis;
  assert (Axis.low axis 2 = 1. && Axis.label axis 0 = "under 0" && Axis.label axis 3 = "5 or more");
  assert (Axis.span axis ~first:0 ~last:1 = "under 1" && Axis.span axis ~first:0 ~last:3 = "any");
  assert (List.init 5 (Axis.edge axis) = [""; "0"; "1"; "5"; ""]);
  let share = Axis.with_unit "%" (Axis.linear ~lo:(-10.) ~hi:30. ~bins:4) in
  assert (Axis.span share ~first:0 ~last:1 = "-10 to 10%" && Axis.edge share 4 = "30%");
  (* Neighbours never read the same. *)
  let words axis = List.init (Axis.bins axis + 1) (Axis.edge axis) in
  assert (words (Axis.cuts [| 1e-8; 2e-8 |]) = [""; "0.00000001"; "0.00000002"; ""]);
  assert (words (Axis.cuts [| 1000000000.1; 1000000000.2 |]) = [""; "1000000000.1"; "1000000000.2"; ""]);
  assert (words (Axis.linear ~lo:0. ~hi:1. ~bins:3) = ["0"; "0.333333"; "0.666667"; "1"]);
  List.iter (fun (lo, hi, bins) ->
      let words = words (Axis.linear ~lo ~hi ~bins) in
      assert (List.length (List.sort_uniq String.compare words) = bins + 1))
    [0., 1e-7, 3; 0., 1e-310, 7; -1e300, 1e300, 9; 1e6, 1e6 +. 1e-3, 11; -5., 5., 255];
  edges (Axis.cuts [||]);
  edges (Axis.cuts (Array.init 254 float));
  let names = [| "bid"; "ask" |] in
  let axis = Axis.names names in
  names.(0) <- "changed";
  assert (Axis.label axis 0 = "bid" && Axis.label axis 1 = "ask");
  assert (Axis.span axis ~first:0 ~last:1 = "bid to ask" && Axis.edge axis 1 = "");
  invalid (fun () -> Axis.span axis ~first:1 ~last:0);
  invalid (fun () -> Axis.span axis ~first:0 ~last:2);
  invalid (fun () -> Axis.edge axis (-1));
  invalid (fun () -> Axis.edge axis 3);
  for i = 0 to 1 do
    assert (Axis.low axis i = float i && Axis.high axis i = float (i + 1));
    assert (Axis.bin axis (float i) = i)
  done;
  List.iter (fun v -> assert (Axis.bin axis v = -1)) [nan; infinity; neg_infinity; -1.; 0.5; 2.];
  List.iter (fun bins -> invalid (fun () -> Axis.linear ~lo:0. ~hi:1. ~bins)) [min_int; 0; 256; max_int];
  List.iter (fun (lo, hi) -> invalid (fun () -> Axis.linear ~lo ~hi ~bins:2))
    [1., 1.; 1., 0.; nan, 0.; neg_infinity, 1.; 0., infinity];
  List.iter (fun a -> invalid (fun () -> Axis.cuts a))
    [[| nan |]; [| infinity |]; [| 0.; 0. |]; [| 1.; 0. |]; Array.init 255 float];
  invalid (fun () -> Axis.names [||]);
  invalid (fun () -> Axis.names (Array.make 256 ""))

(* Run both and compare every round, however the rows are split up. *)
let hunt_both ?least t m =
  let l = Luck.create ?least t and r = Naive_luck.create ?least m in
  let seen = ref 0 in
  let compare () =
    let rounds = Luck.rounds l in
    assert (rounds = Naive_luck.rounds r);
    if rounds > 0 && rounds <> !seen then near (Luck.found l (rounds - 1)) (Naive_luck.latest r);
    seen := rounds;
    near (Float_u.to_float (Luck.score l)) (Naive_luck.score r);
    near (Float_u.to_float (Luck.chance l)) (Naive_luck.chance r)
  in
  let run rows = Luck.run l ~rows; Naive_luck.run r ~rows; compare () in
  l, run, compare

let hunts () =
  let bins = [| 8; 5; 7 |] in
  let t = Charts.create ~bins and m = Model.create ~bins in
  let l, run, compare = hunt_both ~least:3 t m in
  let select chart first last =
    Charts.select t ~chart ~first ~last;
    Model.select m ~chart ~first ~last;
    compare ()
  in
  let rng = Random.State.make [| 117 |] in
  let random n = Random.State.int rng n in
  let add () =
    let row = Array.map (fun n -> random (n + 1) - 1) bins and outcome = float (random 31 - 15) in
    Charts.add t ~outcome row;
    Model.add m ~outcome row;
    compare ()
  in
  invalid (fun () -> Luck.create ~least:1 t);
  run 12;
  select 0 2 6;
  run 1;
  for _ = 1 to 103 do add () done;
  run 102;
  assert (Luck.rounds l = 0);
  run 1;
  assert (Luck.rounds l = 1);
  for round = 2 to 302 do
    let first = random 7 in
    select 0 first (first + 1);
    let split = random 104 in
    run split;
    run (103 - split);
    assert (Luck.rounds l = round)
  done;
  run 17;
  select 1 1 4;
  assert (Luck.rounds l = 0);
  for _ = 1 to 500 do run (random 104) done;
  select 2 0 5;
  for _ = 1 to 3000 do run 1 done;
  add ();
  assert (Luck.rounds l = 0);
  run 777;
  for chart = 0 to 2 do
    Charts.clear t ~chart;
    Model.clear m ~chart;
    run 512
  done

(* Slides that wrap round inside a block of rows and across its edge. The
   blocks are full, so reading one row too far raises. *)
let long_hunt () =
  let bins = [| 6; 1; 4 |] in
  let t = Charts.create ~bins and m = Model.create ~bins in
  for i = 0 to 8191 do
    let row = [| i mod 7 - 1; 0; i mod 5 - 1 |] and outcome = float (i * i mod 1009) in
    Charts.add t ~outcome row;
    Model.add m ~outcome row
  done;
  Charts.select t ~chart:2 ~first:1 ~last:3;
  Model.select m ~chart:2 ~first:1 ~last:3;
  let _, run, _ = hunt_both t m in
  List.iter run [4095; 1; 1; 4095; 7; 1; 8184; 100]

let chance ?least ~rounds t =
  let luck = Luck.create ?least t in
  while Luck.rounds luck < rounds do Luck.run luck ~rows:1000 done;
  luck, Float_u.to_float (Luck.chance luck)

(* Adding the same numbers up in another order must not look like news. *)
let ties () =
  (* All the same, and selected before they were added. *)
  List.iter (fun outcome ->
      let t = Charts.create ~bins:[| 3 |] in
      Charts.select t ~chart:0 ~first:0 ~last:1;
      for i = 0 to 59 do Charts.add t ~outcome [| i mod 3 |] done;
      let luck, before = chance t ~rounds:199 in
      Charts.select t ~chart:0 ~first:0 ~last:1;
      assert (before = 1. && Float_u.to_float (Luck.chance luck) = 1. && Float_u.to_float (Luck.score luck) = 0.))
    [1.; 0.1; -7.3; 1e100];
  (* Every slide puts 17 or 18 ones of 35 in the first bar. Both are as far
     from a half. The same again a long way from zero, and in tenths. *)
  List.iter (fun (from, step) ->
      let t = Charts.create ~bins:[| 2 |] in
      for i = 0 to 59 do Charts.add t ~outcome:(from +. (step *. float (i land 1))) [| if i < 35 then 0 else 1 |] done;
      Charts.select t ~chart:0 ~first:0 ~last:0;
      let _, chance = chance t ~rounds:199 in
      assert (chance = 1.))
    [0., 1.; 5e7, 1.; 0.3, 0.1; -1234.56, 0.01]

(* A few rows that couldn't line up better. Only leaving them where they are
   would score as well, and no slide may do that. *)
let always_moves () =
  for n = 4 to 70 do
    let t = Charts.create ~bins:[| 2 |] in
    for i = 0 to n - 1 do Charts.add t ~outcome:(if i < n / 2 then 1. else 0.) [| if i < n / 2 then 0 else 1 |] done;
    Charts.select t ~chart:0 ~first:0 ~last:0;
    let luck, _ = chance ~least:2 t ~rounds:300 in
    let mine = Float_u.to_float (Luck.score luck) in
    for round = 0 to 299 do
      (* Half-way round swaps winners for losers, which is as unusual. *)
      if n land 1 = 1 then assert (Luck.found luck round < mine -. 1e-6)
    done
  done

(* A small spread a long way from zero. *)
let far_from_zero () =
  let t = Charts.create ~bins:[| 2 |] in
  List.iteri (fun i outcome -> Charts.add t ~outcome [| i / 2 |]) [5e7; 5e7; 5e7 +. 1.];
  let #{ rows; total; mean; error } : Charts.group = Charts.all t in
  assert (rows = 3 && Float_u.to_float total = 150_000_001.);
  near (Float_u.to_float mean) (5e7 +. (1. /. 3.));
  near (Float_u.to_float error) (1. /. 3.);
  Charts.select t ~chart:0 ~first:0 ~last:0;
  near (Float_u.to_float (Luck.score (Luck.create ~least:2 t))) (sqrt 2.);
  (* Alike, but nothing like the first. *)
  let t = Charts.create ~bins:[| 2; 2 |] in
  List.iter (fun outcome -> Charts.add t ~outcome [| Int.min 1 (int_of_float outcome); 0 |]) [0.; 1e8; 1e8 +. 1.];
  let half (g : Charts.group) = near (Float_u.to_float g.#error) 0.5 in
  half (Charts.whole t ~chart:0 1);
  half (Charts.bar t ~chart:0 1);
  Charts.select t ~chart:0 ~first:1 ~last:1;
  half (Charts.kept t);
  half (Charts.bar t ~chart:1 0)

let () =
  List.iter (fun bins -> invalid (fun () -> Charts.create ~bins)) [[||]; [| 0 |]; [| 256 |]; [| 1; -1 |]];
  axes ();
  List.iter (fun bins -> random_charts bins 2000) [[| 1 |]; [| 255; 1 |]; [| 3; 5; 7; 11; 4 |]];
  random_charts ~from:5e7 [| 4; 6; 3 |] 1000;
  growth ();
  hunts ();
  long_hunt ();
  ties ();
  always_moves ();
  far_from_zero ()
