open Slice
module Model = Naive_charts

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let same a b =
  let a = Float_u.to_float a and b = Float_u.to_float b in
  assert (a = b || (Float.is_nan a && Float.is_nan b))

let group (a : Charts.group) (b : Model.group) =
  let #{ rows; total; mean; error } : Charts.group = a in
  let #{ rows = n; total = sum; mean = avg; error = se } : Model.group = b in
  assert (rows = n);
  same total sum;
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
    assert (Charts.outcome t row = Model.outcome m row)
  done

let bad_inputs t m =
  let bad f = invalid f; check t m in
  let n = Charts.charts t and width = Charts.bins t ~chart:0 in
  let bars = Array.make n 0 in
  List.iter (fun outcome -> bad (fun () -> Charts.add t ~outcome bars)) [nan; infinity; neg_infinity];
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

let random_charts bins steps =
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
      let outcome = float (random 201 - 100) in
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
  check t m;
  let l = Luck.create t and r = Naive_luck.create m in
  List.iter (fun rows ->
      Luck.run l ~rows;
      Naive_luck.run r ~rows;
      assert (Luck.rounds l = Naive_luck.rounds r);
      same (Luck.score l) (Naive_luck.score r);
      same (Luck.chance l) (Naive_luck.chance r))
    [4095; 1; 1; 8192; 4712; 34_002]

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

let hunts () =
  let bins = [| 8; 5; 7 |] in
  let t = Charts.create ~bins and m = Model.create ~bins in
  let l = Luck.create ~least:3 t and r = Naive_luck.create ~least:3 m in
  let compare () =
    let rounds = Luck.rounds l in
    assert (rounds = Naive_luck.rounds r);
    if rounds > 0 then assert (Luck.found l (rounds - 1) = Naive_luck.found r (rounds - 1));
    same (Luck.score l) (Naive_luck.score r);
    same (Luck.chance l) (Naive_luck.chance r)
  in
  let run rows = Luck.run l ~rows; Naive_luck.run r ~rows; compare () in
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
  done;
  let flat = Charts.create ~bins:[| 1 |] in
  for _ = 1 to 5 do Charts.add flat ~outcome:1. [| 0 |] done;
  Charts.select flat ~chart:0 ~first:0 ~last:0;
  let luck = Luck.create ~least:2 flat in
  Luck.run luck ~rows:25;
  assert (Float_u.to_float (Luck.score luck) = 0. && Float_u.to_float (Luck.chance luck) = 1.)

let () =
  List.iter (fun bins -> invalid (fun () -> Charts.create ~bins)) [[||]; [| 0 |]; [| 256 |]; [| 1; -1 |]];
  axes ();
  List.iter (fun bins -> random_charts bins 2000) [[| 1 |]; [| 255; 1 |]; [| 3; 5; 7; 11; 4 |]];
  growth ();
  hunts ()
