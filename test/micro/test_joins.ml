(* Compare every prefix of deterministic random streams to full rescans. *)
open Colstore
open Micro

let random = Random.State.make [| 2026; 12; 25 |]
let draw n = Random.State.int random n
let pick a = a.(draw (Array.length a))
let step () = pick [| 0.; 0.; 0.25; 0.5; 1.; 5.; 20. |]
let invalid f = match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let push c i x =
  Column.reserve c (i + 1);
  Column.set c i x

(* ---- As-of joins ---- *)

let linear times n q =
  let result = ref (-1) in
  for i = 0 to n - 1 do
    if Column.get times i <= q then result := i
  done;
  !result

let joins () =
  let times = Column.create ~bits:3 () and queries = Column.create ~bits:3 () in
  let cursor = Asof.create () and dst = Array.make 41 (-2) in
  let find n q = Asof.find cursor times ~n (Float_u.of_float q) in
  let check n q = assert (find n q = linear times n q) in
  let join n m = Asof.join times ~n ~queries ~m ~dst in
  join 0 0;
  invalid (fun () -> find min_int 0.);
  invalid (fun () -> join 0 max_int);
  invalid (fun () -> join (-1) 0);
  invalid (fun () -> join 0 min_int);
  let first = ref 0. and last = ref 0. in
  for n = 0 to 600 do
    if n > 0 then begin
      if n > 1 && draw 4 = 0 then begin
        first := !first -. step ();
        Column.prepend times 1;
        Column.set times 0 !first
      end else begin
        if n > 1 then last := !last +. step ();
        push times (n - 1) !last
      end
    end;
    check n !last;
    check n !first;
    check n infinity;
    check (draw (n + 1)) neg_infinity;
    let q = ref (float_of_int (draw 200 - 100)) in
    for j = 0 to 39 do
      q := !q +. step ();
      let x = if draw 7 = 0 then nan else !q in
      push queries j x;
      check n x
    done;
    join n 40;
    for j = 0 to 39 do assert (dst.(j) = linear times n (Column.get queries j)) done;
    assert (dst.(40) = -2)
  done;
  let ties = Column.create () in
  for i = 0 to 5000 do
    push ties i 1.;
    assert (Asof.find cursor ties ~n:(i + 1) (Float_u.of_float 1.) = i)
  done

let () = joins ()

let same expected actual =
  if not (expected = actual || (Float.is_nan expected && Float.is_nan actual)
          || abs_float (expected -. actual) <= 1e-10 *. Float.max 1. (abs_float expected))
  then failwith (Printf.sprintf "expected %.17g, got %.17g" expected actual)

(* ---- Sampling ---- *)

(* Intersect each constant segment with a single bucket. Clock advances
   change only [now] and the list of bucket starts to materialise. *)
let sample events now start =
  let stop = start +. 1. in
  let last = ref nan and lo = ref infinity and hi = ref neg_infinity in
  let sum = ref 0. and duration = ref 0. in
  let observe x =
    if not (Float.is_nan x) then (lo := Float.min !lo x; hi := Float.max !hi x)
  in
  let rec scan = function
    | [] -> ()
    | (time, x) :: rest ->
      let until = match rest with [] -> now | (next, _) :: _ -> next in
      if time < stop then last := x;
      if start <= time && time < stop then observe x;
      let dt = Float.min until stop -. Float.max time start in
      if dt > 0. && not (Float.is_nan x) then begin
        observe x;
        sum := !sum +. (dt *. x);
        duration := !duration +. dt
      end;
      scan rest
  in
  scan events;
  (!last, (if !lo = infinity then nan else !lo), (if !hi = neg_infinity then nan else !hi), !sum /. !duration)

let samples max_gap =
  let origin = 0.25 in
  let s = Sampler.create ~origin ~width:1. ~max_gap () in
  let starts = ref [] and events = ref [] and now = ref (-25.) in
  let check () =
    assert (Sampler.length s = List.length !starts);
    List.iteri (fun i start ->
        let last, lo, hi, mean = sample !events !now start in
        let read f col x = same x (f s i); same x (Column.get (col s) i) in
        read Sampler.time Sampler.unsafe_time start;
        read Sampler.last Sampler.unsafe_last last;
        read Sampler.min Sampler.unsafe_min lo;
        read Sampler.max Sampler.unsafe_max hi;
        read Sampler.mean Sampler.unsafe_mean mean)
      (List.rev !starts)
  in
  check ();
  for _ = 1 to 100 do
    now := !now +. step ();
    let start = origin +. Float.floor (!now -. origin) in
    (match !starts with
     | old :: _ when old = start -> ()
     | old :: _ when start -. old <= float_of_int (max_gap + 1) ->
       for i = 1 to int_of_float (start -. old) do starts := (old +. float_of_int i) :: !starts done
     | _ -> starts := start :: !starts);
    if draw 4 = 0 then Sampler.advance s ~time:!now
    else begin
      let x = if draw 5 = 0 then nan else float_of_int (draw 200 - 100) in
      events := !events @ [!now, x];
      Sampler.add s ~time:!now x
    end;
    check ()
  done;
  List.iter (fun time -> invalid (fun () -> Sampler.advance s ~time)) [nan; infinity; neg_infinity; !now -. 1.];
  invalid (fun () -> Sampler.add s ~time:(!now +. 5.) infinity);
  invalid (fun () -> Sampler.time s min_int);
  invalid (fun () -> Sampler.mean s (Sampler.length s));
  check ()

let boundaries () =
  List.iter (fun width -> invalid (fun () -> Sampler.create ~width ())) [0.; -1.; nan; infinity];
  List.iter (fun max_gap -> invalid (fun () -> Sampler.create ~max_gap ~width:1. ())) [min_int; max_int];
  invalid (fun () -> Sampler.create ~origin:nan ~width:1. ());
  let epoch = 1_798_000_000. in
  List.iter (fun origin ->
      let s = Sampler.create ~width:0.1 ~origin () in
      let edge i = epoch +. float_of_int i /. 10. in
      Sampler.add s ~time:epoch 10.;
      for i = 1 to 5000 do
        let at = edge i in
        Sampler.advance s ~time:(Float.pred at);
        assert (Sampler.length s = i);
        Sampler.add s ~time:at 20.;
        assert (Sampler.length s = i + 1);
        assert (Sampler.time s i = at);
        same 20. (Sampler.min s i);
        same nan (Sampler.mean s i);
        Sampler.advance s ~time:(Float.succ at);
        same 20. (Sampler.mean s i)
      done;
      Sampler.advance s ~time:(epoch +. 1e9 +. 0.05);
      assert (Sampler.length s = 5002);
      same 20. (Sampler.mean s 5001))
    [0.; epoch]

let () =
  for _ = 1 to 8 do List.iter samples [0; 3; 30] done;
  boundaries ()

(* ---- Markouts ---- *)

let sides = Md.Trades.[| Buy; Sell; Unknown |]

let markouts () =
  let horizons = [| 10.; 0.; 1.; 0.5 |] in
  let m = Markout.create ~horizons in
  let times = Column.create ~bits:3 () and mids = Column.create ~bits:3 () in
  let fills = ref [] and n = ref 0 in
  let resolve n = Markout.resolve m ~times ~mids ~n in
  let check () =
    resolve !n;
    assert (Markout.length m = List.length !fills);
    Array.iteri (fun horizon seconds ->
        let rows = List.mapi (fun fill (time, price, size, side) ->
            let target = time +. seconds in
            let i = linear times !n target in
            let mid = if i < 0 || Column.get times (!n - 1) < target then nan else Column.get mids i in
            let x = match side with Md.Trades.Buy -> mid -. price | Sell -> price -. mid | Unknown -> nan in
            same x (Float_u.to_float (Markout.get m ~fill ~horizon));
            side, size, x) !fills in
        Array.iter (fun side ->
            let count = ref 0 and sum = ref 0. and weighted = ref 0. and weight = ref 0. in
            List.iter (fun (s, size, x) ->
                if s = side && not (Float.is_nan x) then begin
                  incr count;
                  sum := !sum +. x;
                  weighted := !weighted +. (size *. x);
                  weight := !weight +. size
                end) rows;
            assert (Markout.count m ~side ~horizon = !count);
            same (!sum /. float_of_int !count) (Float_u.to_float (Markout.mean m ~side ~horizon));
            same (!weighted /. !weight) (Float_u.to_float (Markout.weighted_mean m ~side ~horizon)))
          sides) horizons
  in
  let fill time price size side =
    Markout.add m ~time ~price ~size ~side;
    same nan (Float_u.to_float (Markout.get m ~fill:(List.length !fills) ~horizon:0));
    fills := !fills @ [time, price, size, side];
    check ()
  in
  let mid time x =
    push times !n time;
    push mids !n x;
    incr n;
    check ()
  in
  check ();
  fill 0. 99. 3. Buy;
  mid 0.5 100.;
  fill 0. 110. 2. Sell;
  fill 0. 101. 1. Buy;
  mid 0.5 nan;
  mid 0.5 102.;
  mid 2. 103.;
  check ();
  let trade_time = ref 0. and quote_time = ref 2. in
  for _ = 1 to 160 do
    if draw 2 = 0 then begin
      trade_time := !trade_time +. step ();
      fill !trade_time (float_of_int (draw 40 + 80)) (float_of_int (draw 20 + 1)) (pick sides)
    end else begin
      quote_time := !quote_time +. step ();
      mid !quote_time (if draw 5 = 0 then nan else float_of_int (draw 40 + 80))
    end
  done;
  mid 1e6 123.;
  invalid (fun () -> resolve (!n - 1));
  invalid (fun () -> resolve min_int);
  invalid (fun () -> Markout.count m ~side:Unknown ~horizon:max_int);
  invalid (fun () -> Float_u.to_float (Markout.get m ~fill:min_int ~horizon:0));
  invalid (fun () -> Float_u.to_float (Markout.get m ~fill:(Markout.length m) ~horizon:0));
  List.iter (fun (time, price, size) -> invalid (fun () -> Markout.add m ~time ~price ~size ~side:Sell))
    [nan, 1., 1.; -1., 1., 1.; infinity, 1., 1.; 1e7, nan, 1.; 1e7, 1., 0.; 1e7, 1., infinity];
  check ()

let () =
  List.iter (fun horizons -> invalid (fun () -> Markout.create ~horizons))
    [[||]; [| -1. |]; [| nan |]; [| infinity |]];
  for _ = 1 to 30 do markouts () done
