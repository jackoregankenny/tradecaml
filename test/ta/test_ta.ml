open Ta
open Colstore
open Market

let near x y =
  Float.equal x y || Float.abs (x -. y) <= 1e-10 *. Float.max 1. (Float.abs y)

let windows = Kernel.[ sma; ema; rma; wma; stdev; highest; lowest ]

let incremental () =
  let rng = Random.State.make [| 189 |] in
  let specs = Indicator.[ Sma 1; Sma 13; Bollinger (7, 2.); Rsi 1; Rsi 14; Ema 5; Macd (3, 10, 4); Vwap ] in
  let indicators = List.map Indicator.create specs in
  let kernels = List.map (fun f -> f, Column.create ()) windows in
  let ver = ref 0 and org = ref 0 in
  let check b =
    let n = Bars.length b in
    List.iter2 (fun spec ind ->
      let fresh = Indicator.create spec in
      Indicator.update fresh b;
      Indicator.update ind b;
      Array.iteri (fun k s ->
        assert (Series.length s = n);
        for i = 0 to n - 1 do
          let x = Series.y s i and y = Indicator.value fresh k i in
          if not (near x y) then failwith (Printf.sprintf "%s output %d bar %d: %.15g vs %.15g" (Indicator.name ind) k i x y)
        done) (Indicator.outputs ind)) specs indicators;
    let src = Bars.unsafe_close b in
    let from = if !org <> Bars.origin b then 0 else Int.min n (Bars.min_edit_since b !ver) in
    List.iter (fun (f, dst) ->
      let fresh = Column.create () in
      Column.reserve fresh n;
      Column.reserve dst n;
      f ~src ~dst:fresh ~first:1 ~p:7 ~from:0 ~n;
      f ~src ~dst ~first:1 ~p:7 ~from ~n;
      for i = 0 to n - 1 do assert (near (Column.get fresh i) (Column.get dst i)) done) kernels;
    ver := Bars.version b;
    org := Bars.origin b
  in
  let append b time p =
    Bars.append b ~time ~open_:p ~high:p ~low:p ~close:p ~volume:0.
  in
  let b = Bars.create () in
  check b;
  append b 0. 4.;
  check b;
  let other = Bars.create () in
  append other 0. 5.;
  ver := 0;
  check other;
  ver := 0;
  check b;
  for i = 1 to 320 do
    let p = float_of_int (Random.State.int rng 21 - 10) and time = float_of_int i *. 3600. in
    (match Random.State.int rng 5 with
    | 0 -> Bars.tick b ~price:p ~volume:2.
    | 1 -> Bars.set b (Random.State.int rng (Bars.length b)) ~open_:p ~high:p ~low:p ~close:p ~volume:1.
    | 2 ->
        let older = Bars.create () in
        append older (-.time) p;
        Bars.prepend b older
    | _ -> append b time p);
    if i > 70 && Random.State.bool rng then check b
  done;
  check b

let () = incremental ()

(* A warm-up beyond n means no output is defined. Start after a valid prefix
   so even an implementation that wraps the seed reads reserved positions. *)
let large_first () =
  let src = Column.create () and dst = Column.create () in
  let n = 20 in
  Column.reserve src n;
  Column.reserve dst n;
  for i = 0 to n - 1 do Column.set src i (float_of_int i) done;
  let rng = Random.State.make [| 81 |] in
  for _ = 1 to 60 do
    let p = 3 + Random.State.int rng 8 and first = max_int - Random.State.int rng 2 in
    let from = p + Random.State.int rng 5 in
    List.iter (fun kernel ->
      for i = 0 to n - 1 do Column.set dst i 42. done;
      kernel ~src ~dst ~first ~p ~from ~n;
      for i = 0 to n - 1 do
        let x = Column.get dst i in
        assert (if i < from then x = 42. else Float.is_nan x)
      done)
      Kernel.[ sma; ema; rma; wma; stdev; highest; lowest ]
  done

let () = large_first ()

let invalid f =
  match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let () =
  let src = Column.create () and dst = Column.create () in
  Column.reserve src 1;
  Column.reserve dst 1;
  Column.set src 0 7.;
  List.iter (fun kernel ->
    let call first p from n = kernel ~src ~dst ~first ~p ~from ~n in
    call 0 1 0 0;
    call 1 max_int 0 1;
    assert (Float.is_nan (Column.get dst 0));
    List.iter (fun (a,p,i,n) -> invalid (fun () -> call a p i n))
      [0,0,0,1; 0,min_int,0,1; -1,1,0,1; 0,1,-1,1; 0,1,1,0]) windows;
  Kernel.change ~src ~dst ~first:1 ~lag:max_int ~from:0 ~n:1;
  assert (Float.is_nan (Column.get dst 0));
  invalid (fun () -> Kernel.change ~src ~dst ~first:0 ~lag:(-1) ~from:0 ~n:1);
  invalid (fun () -> Kernel.cumsum ~src ~dst ~first:(-1) ~from:0 ~n:1);
  invalid (fun () -> Kernel.true_range ~high:src ~low:src ~close:src ~dst ~from:(-1) ~n:1)

let () =
  let b = Gen.bars 2 and called = ref 0 in
  let ind = Indicator.create (Custom {
    name = "sum"; outputs = [| "sum", Line |]; hidden = 0; overlay = false;
    range = None; levels = [||]; warmup = max_int;
    compute = (fun b ~outs ~hidden:_ ~from ~n ->
      called := n;
      Kernel.cumsum ~src:(Bars.unsafe_close b) ~dst:outs.(0) ~first:0 ~from ~n)
  }) in
  Indicator.update ind b;
  Bars.prepend b (Gen.bars ~start:0. 1);
  Indicator.update ind b;
  assert (!called = 3)

(* A study that fails halfway must not leave the next update out of step with
   the bars. *)
let () =
  let fail = ref false and lengths = ref [] in
  let ind = Indicator.create (Custom {
    name = "sum"; outputs = [| "sum", Line |]; hidden = 0; overlay = false;
    range = None; levels = [||]; warmup = max_int;
    compute = (fun b ~outs ~hidden:_ ~from ~n ->
      if !fail then failwith "study";
      lengths := n :: !lengths;
      Kernel.cumsum ~src:(Bars.unsafe_close b) ~dst:outs.(0) ~first:0 ~from ~n)
  }) in
  let b = Gen.bars ~start:100. 2 in
  let failing change =
    change ();
    fail := true;
    (match Indicator.update ind b with exception Failure _ -> () | () -> assert false);
    fail := false;
    lengths := [];
    Indicator.update ind b;
    let n = Bars.length b in
    assert (List.for_all (fun k -> k <= n) !lengths);
    let sum = ref 0. in
    for i = 0 to n - 1 do
      sum := !sum +. Bars.close b i;
      assert (Indicator.value ind 0 i = !sum)
    done
  in
  Indicator.update ind b;
  failing (fun () -> Bars.prepend b (Gen.bars ~start:0. 1));
  failing (fun () -> Bars.tick b ~price:3. ~volume:1.);
  failing (fun () -> Bars.append b ~time:1e9 ~open_:1. ~high:1. ~low:1. ~close:1. ~volume:1.)

let drift () =
  let n = 1_000_000 and p = 20 in
  let src = Column.create () and dst = Column.create () and rng = Random.State.make [| 75 |] in
  Column.reserve src n;
  Column.reserve dst n;
  for i = 0 to n - 1 do
    Column.set src i (1e9 +. float_of_int (Random.State.int rng 100) /. 100.)
  done;
  let check name f reference =
    f ~src ~dst ~first:0 ~p ~from:0 ~n;
    let worst = ref 0. in
    for i = p - 1 to n - 1 do
      if i mod 97 = 0 then begin
        let a = i - p + 1 in
        let sum fn =
          let s = ref 0. in
          for j = a to i do s := !s +. fn (Column.get src j) (float_of_int (j - a + 1)) done;
          !s
        in
        let mean = sum (fun x _ -> x) /. float_of_int p in
        let expected = reference sum mean in
        worst := Float.max !worst (Float.abs (Column.get dst i -. expected))
      end
    done;
    if not (!worst <= 1e-6) then failwith (name ^ " error " ^ string_of_float !worst);
    ()
  in
  check "sma" Kernel.sma (fun _ mean -> mean);
  check "wma" Kernel.wma (fun sum _ -> sum ( *. ) /. 210.);
  check "stdev" Kernel.stdev (fun sum mean ->
    sqrt (sum (fun x _ -> let d = x -. mean in d *. d) /. float_of_int p))

let () = drift ()

let missing_windows () =
  let src = Column.create () and dst = Column.create () and fresh = Column.create () in
  let n = 12 in
  List.iter (fun c -> Column.reserve c n) [src; dst; fresh];
  for i = 0 to n - 1 do Column.set src i (if i = 2 || i = 7 then nan else float_of_int i) done;
  List.iter (fun f ->
    List.iter (fun p ->
      f ~src ~dst ~first:0 ~p ~from:0 ~n;
      for i = p - 1 to n - 1 do
        f ~src ~dst:fresh ~first:0 ~p ~from:i ~n:(i + 1);
        let x = Column.get dst i in
        assert (near x (Column.get fresh i));
        assert (Float.is_nan x = ((i >= 2 && i < 2 + p) || (i >= 7 && i < 7 + p)))
      done) [1; 3]) Kernel.[ sma; wma; stdev; highest; lowest ]

let () = missing_windows ()

let () =
  let src = Column.create () and dst = Column.create () in
  List.iter (fun c -> Column.reserve c 4) [src; dst];
  List.iteri (Column.set src) [1.; 2.; 3.; 6.];
  Kernel.ema ~src ~dst ~first:0 ~p:3 ~from:0 ~n:4;
  assert (Float.is_nan (Column.get dst 1));
  assert (Column.get dst 2 = 2. && Column.get dst 3 = 4.)

let () =
  let src = Column.create () and dst = Column.create () in
  List.iter (fun c -> Column.reserve c 5) [src; dst];
  List.iteri (Column.set src) [1e30; 1.; nan; 3.; -1e30];
  List.iter (fun f ->
    f ~src ~dst ~first:0 ~p:1 ~from:0 ~n:5;
    for i = 0 to 4 do assert (Float.equal (Column.get src i) (Column.get dst i)) done)
    Kernel.[ sma; wma; ema; rma ];
  Kernel.stdev ~src ~dst ~first:0 ~p:1 ~from:0 ~n:5;
  assert (Column.get dst 1 = 0. && Float.is_nan (Column.get dst 2) && Column.get dst 3 = 0.)

let () =
  let b = Bars.create () in
  for i = 0 to 19 do
    Bars.append b ~time:(float_of_int i) ~open_:5. ~high:5. ~low:5. ~close:5.
      ~volume:(if i mod 2 = 0 then nan else 0.)
  done;
  let check spec k expected =
    let t = Indicator.create spec in
    Indicator.update t b;
    assert (Float.equal (Indicator.value t k 19) expected)
  in
  check (Rsi 4) 0 50.;
  check Vwap 0 5.;
  check (Sma 21) 0 nan;
  check (Bollinger (4,2.)) 1 5.;
  let n = 1_000_000 and src = Column.create () and dst = Column.create () in
  List.iter (fun c -> Column.reserve c n) [src; dst];
  for i = 0 to n - 1 do Column.set src i (if i mod 100 = 0 then nan else 0.1) done;
  Kernel.cumsum ~src ~dst ~first:0 ~from:0 ~n;
  (* Compare with the exact decimal sum, rather than repeating the additions. *)
  assert (Float.abs (Column.get dst (n - 1) -. 99_000.) < 2e-6)

(* The kernels work a chunk at a time. Against the same arithmetic done one
   bar at a time, they must agree to the last bit wherever the chunk edges
   fall: the source, the output and the bar leaving the window each cross
   theirs at a different bar, and a gap can straddle one. *)
let across_chunks () =
  let n = 1300 in
  let column front values =
    let c = Column.create ~bits:7 () in
    Column.prepend c front;
    Column.reserve c n;
    Array.iteri (Column.set c) values;
    c
  in
  let rng = Random.State.make [| 57 |] in
  let same name i x y =
    if not (Float.equal x y) then failwith (Printf.sprintf "%s bar %d: %.17g vs %.17g" name i x y)
  in
  for round = 1 to 60 do
    let price = ref 100. in
    let values = Array.init n (fun _ ->
      price := !price +. Random.State.float rng 2. -. 1.;
      if round mod 2 = 0 && Random.State.int rng 150 = 0 then nan else !price) in
    let front () = Random.State.int rng 300 in
    let src = column (front ()) values and p = 2 + Random.State.int rng 200 in
    let blank () = column (front ()) (Array.make n 0.) in
    let run ?(split = 0) kernel =
      let dst = blank () in
      kernel ~src ~dst ~first:0 ~p ~from:0 ~n:split;
      kernel ~src ~dst ~first:0 ~p ~from:split ~n;
      dst
    in
    let fp = float_of_int p in
    let smooth name kernel alpha =
      let dst = run ~split:(Random.State.int rng n) kernel and last = ref nan in
      for i = 0 to n - 1 do
        if i = p - 1 then begin
          let s = ref 0. in
          for j = 0 to i do s := !s +. values.(j) done;
          last := !s /. fp
        end
        else if i >= p then last := (alpha *. values.(i)) +. ((1. -. alpha) *. !last);
        same name i (Column.get dst i) !last
      done
    in
    smooth "ema" Kernel.ema (2. /. (fp +. 1.));
    smooth "rma" Kernel.rma (1. /. fp);
    (* Windows restart after a gap, at the next bar with [p] values behind it. *)
    let mean = run Kernel.sma and dev = run Kernel.stdev in
    let good = ref 0 and base = ref 0. and sum = ref 0. and mu = ref 0. and m2 = ref 0. in
    for i = 0 to n - 1 do
      let x = values.(i) in
      if Float.is_nan x then good := 0 else incr good;
      if !good < p then begin
        same "sma" i (Column.get mean i) nan;
        same "stdev" i (Column.get dev i) nan
      end
      else begin
        if !good = p then begin
          base := x;
          sum := 0.;
          m2 := 0.;
          for j = i - p + 1 to i do sum := !sum +. (values.(j) -. x) done;
          mu := !sum /. fp;
          for j = i - p + 1 to i do
            let d = values.(j) -. x -. !mu in
            m2 := !m2 +. (d *. d)
          done
        end
        else begin
          let out = values.(i - p) in
          sum := !sum +. (x -. out);
          let x = x -. !base and out = out -. !base and old = !mu in
          mu := old +. ((x -. out) /. fp);
          m2 := Float.max 0. (!m2 +. ((x -. out) *. (x -. !mu +. out -. old)))
        end;
        same "sma" i (Column.get mean i) (!base +. (!sum /. fp));
        same "stdev" i (Column.get dev i) (sqrt (!m2 /. fp))
      end
    done
  done

let () = across_chunks ()

(* The indicators over several chunks, with history in front so the bars'
   chunk edges and the outputs' differ, against one bar at a time. *)
let () =
  let b = Gen.bars ~start:1e6 9000 in
  Bars.prepend b (Gen.bars ~start:0. 700);
  let n = Bars.length b in
  let whole spec = let t = Indicator.create spec in Indicator.update t b; t in
  let same name t k i x =
    let y = Indicator.value t k i in
    if not (Float.equal x y) then failwith (Printf.sprintf "%s bar %d: %.17g vs %.17g" name i y x)
  in
  let close = Bars.close b in
  let rsi = whole (Rsi 14) and gain = ref 0. and loss = ref 0. in
  let vwap = whole Vwap and money = ref 0. and traded = ref 0. in
  for i = 0 to n - 1 do
    if i > 0 then begin
      let d = close i -. close (i - 1) in
      let g = if d > 0. then d else 0. and l = if d < 0. then -.d else 0. in
      if i <= 14 then (gain := !gain +. g; loss := !loss +. l);
      if i = 14 then (gain := !gain /. 14.; loss := !loss /. 14.);
      if i > 14 then (gain := ((!gain *. 13.) +. g) /. 14.; loss := ((!loss *. 13.) +. l) /. 14.)
    end;
    same "rsi" rsi 0 i
      (if i < 14 then nan
       else if !loss = 0. then if !gain = 0. then 50. else 100.
       else 100. -. (100. /. (1. +. (!gain /. !loss))));
    let day i = Float.floor (Bars.time b i /. 86400.) in
    if i = 0 || day i <> day (i - 1) then (money := 0.; traded := 0.);
    let typical = (Bars.high b i +. Bars.low b i +. close i) /. 3. in
    money := !money +. (typical *. Bars.volume b i);
    traded := !traded +. Bars.volume b i;
    same "vwap" vwap 0 i (if !traded > 0. then !money /. !traded else typical)
  done;
  let sma = whole (Sma 20) and bands = whole (Bollinger (20, 2.)) in
  let dev = Column.create () in
  Column.reserve dev n;
  Kernel.stdev ~src:(Bars.unsafe_close b) ~dst:dev ~first:0 ~p:20 ~from:0 ~n;
  let fast = whole (Ema 12) and slow = whole (Ema 26) and macd = whole (Macd (12, 26, 9)) in
  for i = 0 to n - 1 do
    let m = Indicator.value sma 0 i and sd = Column.get dev i in
    same "basis" bands 0 i m;
    same "upper" bands 1 i (m +. (2. *. sd));
    same "lower" bands 2 i (m -. (2. *. sd));
    let line = if i < 25 then nan else Indicator.value fast 0 i -. Indicator.value slow 0 i in
    same "macd" macd 0 i line;
    same "histogram" macd 2 i (line -. Indicator.value macd 1 i)
  done
