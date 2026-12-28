open Profit
module C = Naive_curve
module L = Naive_ledger

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let float_of = Float_u.to_float
let bad_numbers = [nan; infinity; neg_infinity; -1.1e100; 1.1e100]
let indices n = [min_int; -1; n; max_int]

let stretch t m first last =
  let #{ low; high } : Curve.range = Curve.range t ~first ~last in
  let #{ low = lo; high = hi } : C.range = C.range m ~first ~last in
  assert (float_of low = float_of lo && float_of high = float_of hi);
  let #{ drop; peak; trough; back } : Curve.fall = Curve.worst_fall t ~first ~last in
  let #{ drop = d; peak = p; trough = q; back = b } : C.fall = C.worst_fall m ~first ~last in
  if float_of drop <> float_of d || peak <> p || trough <> q || back <> b then
    Printf.ksprintf failwith "fall [%d,%d] got %.17g %d %d %d expected %.17g %d %d %d"
      first last (float_of drop) peak trough back (float_of d) p q b;
  let #{ from; until; over } : Curve.spell = Curve.longest_below t ~first ~last in
  let #{ from = a; until = b; over = ended } : C.spell = C.longest_below m ~first ~last in
  if from <> a || until <> b || over <> ended then
    Printf.ksprintf failwith "spell [%d,%d] got %d %d %b expected %d %d %b" first last from until over a b ended

let row t m i =
  assert (float_of (Curve.time t i) = C.time m i);
  assert (float_of (Curve.total t i) = C.total m i);
  for part = 0 to m.parts - 1 do
    assert (float_of (Curve.part t ~part i) = C.part m ~part i)
  done

let lookup t m time = assert (Curve.row_at t ~time = C.row_at m ~time)

let check t m =
  assert (Curve.parts t = m.C.parts && Curve.length t = C.length m);
  lookup t m neg_infinity;
  lookup t m infinity;
  for i = 0 to C.length m - 1 do row t m i done;
  if C.length m > 0 then stretch t m 0 (C.length m - 1)

let bad_curve t m =
  let bad f = invalid f; check t m in
  let n = C.length m in
  let record time values = bad (fun () -> Curve.record t ~time values) in
  record 1. [| 1. |];
  record 1. [| 1.; 2.; 3. |];
  List.iter (fun v -> record 1. [| 0.; v |]; record 1. [| v; -0.5 *. v |]) bad_numbers;
  List.iter (fun v -> record 1. [| v; v |]) [1e100; -1e100];
  List.iter (fun time -> record time [| 1.; 2. |]) [nan; infinity; neg_infinity; -1.];
  bad (fun () -> Curve.row_at t ~time:nan);
  List.iter (fun i ->
      bad (fun () -> let _ = Curve.time t i in ());
      bad (fun () -> let _ = Curve.total t i in ());
      bad (fun () -> let _ = Curve.part t ~part:0 i in ())) (indices n);
  List.iter (fun part -> bad (fun () -> let _ = Curve.part t ~part 0 in ())) (indices 2);
  List.iter (fun (first, last) ->
      bad (fun () -> let _ = Curve.range t ~first ~last in ());
      bad (fun () -> let _ = Curve.worst_fall t ~first ~last in ());
      bad (fun () -> let _ = Curve.longest_below t ~first ~last in ()))
    [min_int, 0; -1, 0; 1, 0; 0, n; 0, max_int]

let full_curve () =
  let t = Short_curve.create ~parts:1 in
  for i = 0 to 126 do Short_curve.record t ~time:(float i) [| float i |] done;
  invalid (fun () -> Short_curve.record t ~time:127. [| 200. |]);
  assert (Short_curve.length t = 127);
  for i = 0 to 126 do
    assert (float_of (Short_curve.time t i) = float i);
    assert (float_of (Short_curve.total t i) = float i);
    assert (float_of (Short_curve.part t ~part:0 i) = float i)
  done

(* Several lows in different blocks round to the same drop. The clock
   stands still, so the first real spell wins even at zero seconds. *)
let rounded_ties () =
  let t = Curve.create ~parts:1 and m = C.create ~parts:1 in
  for i = 0 to 255 do
    let x = if i < 32 || i = 128 || i = 255 then 1e100 else 1. /. float i in
    Curve.record t ~time:0. [| x |];
    C.record m ~time:0. [| x |];
    stretch t m 0 i
  done;
  for first = 0 to 255 do stretch t m first 255 done

let curves () =
  List.iter (fun parts -> invalid (fun () -> Curve.create ~parts)) [min_int; 0; 256; max_int];
  let t = Curve.create ~parts:2 and m = C.create ~parts:2 in
  let append time values = Curve.record t ~time values; C.record m ~time values; check t m in
  check t m;
  invalid (fun () -> let _ = Curve.range t ~first:0 ~last:0 in ());
  append (-.max_float) [| -1e100; 1e100 |];
  append 0. [| 1e100; 0. |];
  bad_curve t m;
  append 0. [| 0.1; 0. |];
  append 0. [| 0.; 0. |]; (* distinct lows give the same rounded drop *)
  append max_float [| 1e100; 0. |];
  let t = Curve.create ~parts:255 and m = C.create ~parts:255 in
  let a = Array.init 255 float in
  a.(0) <- 1e100; a.(2) <- -1e100;
  Curve.record t ~time:0. a; C.record m ~time:0. a;
  Array.fill a 0 255 nan;
  check t m

let random_curve n ~fractional ~sample =
  let rng = Random.State.make [| n |] in
  let random k = Random.State.int rng k in
  let t = Curve.create ~parts:4 and m = C.create ~parts:4 in
  let values = Array.make 4 0. and clock = ref (-1e6) and value = ref 0. in
  let query a b = stretch t m (min a b) (max a b) in
  for i = 0 to n - 1 do
    clock := !clock +. (match random 10 with 0 -> 1e6 | 1 | 2 | 3 -> 1. | _ -> 0.);
    value := (match i / 73 mod 7 with
        | 0 -> !value | 1 -> !value +. 1. | 2 -> !value -. 1.
        | _ -> float (random 11 - 5));
    let offset = float (random 7 - 3) in
    values.(0) <- (if fractional then !value /. 10. else !value);
    values.(1) <- offset;
    values.(2) <- -.offset;
    values.(3) <- (if fractional then (if random 10 = 0 then 1e30 else 0.) else 0.);
    Curve.record t ~time:!clock values;
    C.record m ~time:!clock values;
    Array.fill values 0 4 nan;
    assert (Curve.length t = i + 1 && Curve.parts t = 4);
    row t m i;
    lookup t m !clock;
    lookup t m (!clock -. 0.5);
    query i i;
    query (max 0 (i - random 100)) i;
    if not sample || i mod 503 = 0 || i = n - 1 then begin
      if sample then query 0 i else check t m;
      let j = random (i + 1) in
      lookup t m (C.time m j);
      query j i;
      query (random (i + 1)) (random (i + 1))
    end
  done;
  check t m;
  let size = ref 32 in
  while 2 * !size + 1 < n do
    for a = -1 to 1 do
      for b = -1 to 1 do
        query (!size + a) (2 * !size + b);
        query 0 (!size + b);
        query (!size + a) (n - 1)
      done
    done;
    size := 2 * !size
  done

let parts = Ledger.[| Edge; After; Holding; Fees |]

let accounts t m =
  assert (Ledger.stocks t = Array.length m.L.events);
  let all = Array.make 4 0. in
  for stock = 0 to Ledger.stocks t - 1 do
    let held, values, profit = L.accounts m stock in
    assert (float_of (Ledger.position t ~stock) = held);
    assert (Array.fold_left ( +. ) 0. values = profit);
    Array.iteri (fun i part ->
        assert (float_of (Ledger.part_of t ~stock part) = values.(i));
        all.(i) <- all.(i) +. values.(i)) parts
  done;
  Array.iteri (fun i part -> assert (float_of (Ledger.part t part) = all.(i))) parts;
  let into = Array.make 4 nan in
  Ledger.read t into;
  assert (into = all)

let bad_ledger t m =
  let bad f = invalid f; accounts t m in
  let price stock time p = bad (fun () -> Ledger.price t ~stock ~time p) in
  let trade stock time lots price fee = bad (fun () -> Ledger.trade t ~stock ~time ~lots ~price ~fee) in
  List.iter (fun stock ->
      price stock 100. 4.;
      trade stock 100. 1. 1. 1.;
      bad (fun () -> Ledger.carry t ~stock ~lots:1.);
      bad (fun () -> let _ = Ledger.position t ~stock in ());
      bad (fun () -> let _ = Ledger.part_of t ~stock Edge in ())) (indices (Ledger.stocks t));
  List.iter (fun time -> price 0 time 5.; trade 0 time 1. 1. 1.) [nan; infinity; neg_infinity; 0.];
  List.iter (fun x ->
      price 0 100. x;
      trade 0 100. x 1. 1.;
      trade 0 100. 1. x 1.;
      trade 0 100. 1. 1. x;
      bad (fun () -> Ledger.carry t ~stock:0 ~lots:x)) bad_numbers;
  trade 0 100. 0. 1. 1.;
  trade 1 100. 1. 1. 1.;
  List.iter (fun n ->
      let into = Array.make n 42. in
      bad (fun () -> Ledger.read t into);
      assert (into = Array.make n 42.)) [0; 3; 5]

let ledger after =
  let worth = [| 1.; 5.; 13. |] in
  let t = Ledger.create ~after ~worth and m = L.create ~after ~worth in
  Array.fill worth 0 3 nan;
  let send stock event =
    (match event with
     | L.Price (time, mid) -> Ledger.price t ~stock ~time mid
     | L.Trade { time; lots; price; fee } -> Ledger.trade t ~stock ~time ~lots ~price ~fee
     | L.Carry lots -> Ledger.carry t ~stock ~lots);
    L.add m stock event;
    accounts t m
  in
  let trade stock time lots = send stock (Trade { time; lots; price = 93.; fee = -2. }) in
  accounts t m;
  send 0 (Carry 4.);
  send 0 (Price (1., 100.));
  trade 0 1. (-7.);
  bad_ledger t m;
  send 0 (Price (1. +. after, 101.));
  send 0 (Carry 7.);
  send 0 (Price (2. +. after, 104.));
  send 1 (Price (20., -3.));
  send 2 (Price (20., 102.));
  (* Expire a prefix, wrap, then grow with both ends of the ring occupied. *)
  for i = 0 to 54 do trade (i mod 3) (if i < 30 then 20. else 21.) (float (i + 1)) done;
  for i = 0 to 119 do trade (i mod 3) (21. +. after) (-.float (i + 1)) done;
  for s = 0 to 2 do send s (Price (21. +. after, 20.)) done;
  let rng = Random.State.make [| 123 |] and time = ref 40. in
  let random k = Random.State.int rng k in
  for _ = 1 to 400 do
    let stock = random 3 and lots = float (random 16 - 8) in
    time := !time +. float (random 3);
    let price = float (random 41 - 20) in
    match random 5 with
    | 0 -> send stock (Carry lots)
    | 1 | 2 when lots <> 0. -> send stock (Trade { time = !time; lots; price; fee = float (random 5 - 2) })
    | _ -> send stock (Price (!time, price))
  done

let () =
  invalid (fun () -> Ledger.create ~after:0. ~worth:[||]);
  List.iter (fun w -> invalid (fun () -> Ledger.create ~after:0. ~worth:[| 1.; w |])) (0. :: -1. :: bad_numbers);
  List.iter (fun after -> invalid (fun () -> Ledger.create ~after ~worth:[| 1. |])) [-1.; nan; infinity; neg_infinity];
  ledger 0.;
  ledger 10.;
  full_curve ();
  rounded_ties ();
  curves ();
  let native = Sys.backend_type = Native in
  List.iter (fun fractional -> random_curve (if native then 2000 else 512) ~fractional ~sample:false) [false; true];
  random_curve (if native then 70_001 else 4200) ~fractional:false ~sample:true
