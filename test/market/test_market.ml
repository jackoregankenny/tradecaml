open Market

let append b time p =
  Bars.append b ~time ~open_:p ~high:p ~low:p ~close:p ~volume:1.

let edit_ring () =
  let b = Bars.create () and rng = Random.State.make [| 721 |] in
  append b 0. 1.;
  let v = ref (Bars.version b) and edited = ref [] in
  let check () =
    let want = if Bars.version b - !v > 64 then 0 else List.fold_left Int.min max_int !edited in
    assert (Bars.min_edit_since b !v = want);
    v := Bars.version b;
    edited := [];
    assert (Bars.min_edit_since b !v = max_int)
  in
  for i = 1 to 900 do
    let n = Bars.length b and p = float_of_int i in
    (match Random.State.int rng 4 with
    | 0 -> append b p p; edited := n :: !edited
    | 1 -> Bars.tick b ~price:p ~volume:1.; edited := (n - 1) :: !edited
    | 2 ->
        let j = Random.State.int rng n in
        Bars.set b j ~open_:p ~high:p ~low:p ~close:p ~volume:0.;
        edited := j :: !edited
    | _ ->
        let older = Bars.create () in
        append older (-.p) p;
        Bars.prepend b older;
        edited := List.map succ !edited);
    if Random.State.int rng 30 = 0 then check ()
  done;
  check ();
  for _ = 1 to 64 do Bars.tick b ~price:1. ~volume:1. done;
  assert (Bars.min_edit_since b !v = Bars.length b - 1);
  Bars.tick b ~price:1. ~volume:1.;
  assert (Bars.min_edit_since b !v = 0)

let () = edit_ring ()

let bar_times () =
  let b = Bars.create () and rng = Random.State.make [| 22 |] in
  let check time =
    let n = Bars.length b and v = Bars.version b in
    let valid = Float.is_finite time && (n = 0 || time > Bars.last_time b) in
    match append b time 1. with
    | () -> assert (valid && Bars.length b = n + 1 && Bars.last_time b = time)
    | exception Invalid_argument _ -> assert (not valid && Bars.length b = n && Bars.version b = v)
  in
  List.iter check [ nan; neg_infinity; 2_200_000_000.; infinity; nan ];
  for _ = 1 to 200 do
    check (Bars.last_time b +. float_of_int (Random.State.int rng 7 - 3))
  done

let () = bar_times ()

(* Rebin the unmerged footprint with mathematical floor division. *)
let merged_rows () =
  let fp = Footprint.create () and b = Bars.create () in
  let rng = Random.State.make [| 76 |] in
  for i = 0 to 99 do
    let low = float_of_int (Random.State.int rng 40 - 30) in
    let high = low +. 14. in
    Bars.append b ~time:(float_of_int i) ~open_:low ~high ~low ~close:high ~volume:1000.
  done;
  Footprint.record fp b (Gen.synthetic_trades b);
  for i = 0 to Bars.length b - 1 do
    let merge = 2 + Random.State.int rng 12 in
    let group r = int_of_float (Float.floor (float_of_int r /. float_of_int merge)) in
    Footprint.fill fp b i ~merge:1;
    let first = Footprint.row0 fp in
    let lo = group first and hi = group (first + Footprint.rows fp - 1) in
    let sum get =
      let a = Array.make (hi - lo + 1) 0. in
      for k = 0 to Footprint.rows fp - 1 do
        let j = group (first + k) - lo in
        a.(j) <- a.(j) +. get fp k
      done;
      a
    in
    let bid = sum Footprint.bid and ask = sum Footprint.ask in
    Footprint.fill fp b i ~merge;
    assert (Footprint.row0 fp = lo && Footprint.rows fp = hi - lo + 1);
    Array.iteri (fun k v -> assert (Footprint.bid fp k = v && Footprint.ask fp k = ask.(k))) bid
  done

let () = merged_rows ()

let invalid f =
  match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let () =
  let b = Bars.create () and older = Bars.create () in
  invalid (fun () -> Bars.tick b ~price:1. ~volume:1.);
  append older 0. 9.;
  Bars.prepend b older;
  assert (Bars.min_edit_since b min_int = 0);
  assert (Bars.min_edit_since b max_int = 0);
  let r = Colstore.Pyramid.range () in
  List.iter (fun range ->
    range b min_int max_int r;
    assert (r.lo <= r.hi);
    List.iter (fun (i,j) ->
      range b i j r;
      assert (r.lo = infinity && r.hi = neg_infinity)) [0,min_int; max_int,min_int; max_int,0])
    Bars.[ price_range; volume_range ];
  List.iter (fun get ->
    invalid (fun () -> get b (-1));
    invalid (fun () -> get b 1)) Bars.[ time; open_; high; low; close; volume ];
  let a = Float.Array.make 1 1. in
  let of_arrays time = Bars.of_arrays ~time ~open_:a ~high:a ~low:a ~close:a ~volume:a in
  invalid (fun () -> of_arrays (Float.Array.create 0));
  let one = of_arrays a in
  assert (Bars.index_at_or_after one 1. = 0 && Bars.index_at_or_after one 2. = 1)

let () =
  let b = Bars.create () in
  let t = Book.create ~tick:1. ~row0:0 ~rows:8 b in
  assert (Book.entries t 2 = (0,0));
  invalid (fun () -> Book.record t (Md.Depth.create ()));
  List.iter (fun k -> invalid (fun () -> Book.prepare t k)) [-1; Sys.int_size - 1; max_int];
  append b 0. 5.;
  List.iter (fun j -> invalid (fun () -> Book.column t ~k:1 ~j)) [-1; 1; max_int];
  List.iter (fun tick -> invalid (fun () -> Book.create ~tick ~row0:0 ~rows:1 b)) [nan; infinity; 0.; -1.];
  List.iter (fun rows -> invalid (fun () -> Book.create ~tick:1. ~row0:0 ~rows b)) [0; -1; 8193; max_int]

let () =
  List.iter (fun i ->
    invalid (fun () -> Interval.seconds i);
    invalid (fun () -> Interval.resample i (Bars.create ()))) Interval.[ Minutes 0; Hours min_int ];
  List.iter (fun t -> invalid (fun () -> Interval.bar_start Day t)) [nan; infinity; neg_infinity];
  assert (Interval.seconds (Hours max_int) = float_of_int max_int *. 3600.);
  (* Equal intervals start their bars at the same moments. *)
  let all = Interval.[ Minutes 60; Minutes 1440; Minutes 10080; Hours 1; Hours 24; Hours 168; Day; Week ] in
  List.iter (fun a -> List.iter (fun b ->
    let agree = List.for_all (fun t -> Interval.bar_start a t = Interval.bar_start b t) [0.; 1e5; 3e5; 1e9] in
    assert (Interval.equal a b = agree)) all) all;
  List.iter (fun time ->
    let start = Interval.bar_start Week time in
    assert (start <= time && time < start +. 604800.);
    assert (Float.rem (start +. 259200.) 604800. = 0.))
    [-604801.; -1.; 2_147_483_648.; 2_200_000_000_000.]

let () =
  List.iter (fun n ->
    let xs, ys = Gen.walk n in
    assert (Float.Array.length xs = n && Float.Array.length ys = n)) [0; 1; 4097]

open Md

(* Compare each frame to a scan from the start. Time ties, a trade before
   all bars, and appending a boundary inside existing prints matter here. *)
let footprint_frames () =
  let fp = Footprint.create () and b = Bars.create () and tape = Trades.create () in
  let rng = Random.State.make [|555|] in
  let check () =
    Footprint.record fp b tape;
    let counts = Hashtbl.create 32 and up = ref true and prev = ref nan in
    for j = 0 to Trades.length tape - 1 do
      let p = Trades.price tape j and time = Trades.time tape j in
      up := (match Trades.side tape j with
        | Buy -> true | Sell -> false | Unknown -> if p = !prev || Float.is_nan !prev then !up else p > !prev);
      prev := p;
      let i = ref (-1) in
      for k = 0 to Bars.length b - 1 do if Bars.time b k <= time then i := k done;
      if !i >= 0 then begin
        let key = !i, int_of_float p, !up in
        let was = Option.value (Hashtbl.find_opt counts key) ~default:0. in
        Hashtbl.replace counts key (was +. Trades.size tape j)
      end
    done;
    let recorded = ref 0 in
    for i = 0 to Bars.length b - 1 do
      Footprint.fill fp b i ~merge:1;
      assert (Footprint.span fp b i = Footprint.rows fp);
      if Footprint.rows fp > 0 then incr recorded;
      for k = 0 to Footprint.rows fp - 1 do
        let check_side side got =
          let key = i, Footprint.row0 fp + k, side in
          assert (got = Option.value (Hashtbl.find_opt counts key) ~default:0.);
          Hashtbl.remove counts key
        in
        check_side true (Footprint.ask fp k);
        check_side false (Footprint.bid fp k)
      done
    done;
    assert (Hashtbl.length counts = 0 && !recorded = Footprint.recorded fp)
  in
  let add t time =
    Trades.append t ~time ~price:(float_of_int (Random.State.int rng 11 - 5))
      ~size:(float_of_int (1 + Random.State.int rng 7)) ~side:Trades.[|Buy;Sell;Unknown|].(Random.State.int rng 3)
  in
  add tape (-1.); check ();
  append b 0. 0.; check ();
  for i = 1 to 120 do
    let time = float_of_int i in
    let older = Bars.create () and past = Trades.create () in
    append older (-.time) 0.; add past (-.time);
    let bars () = Bars.prepend b older and trades () = Trades.prepend tape past in
    (match i mod 3 with
     | 0 -> bars (); check (); trades ()
     | 1 -> trades (); check (); bars ()
     | _ -> trades (); bars ());
    add tape time; add tape time; check ();
    if i mod 4 = 0 then append b (time -. 0.5) 0.;
    Bars.tick b ~price:4. ~volume:999.;
    check ()
  done

let () = footprint_frames ()

let () =
  let b = Bars.create () and fp = Footprint.create ~tick:1. () and tape = Trades.create () in
  append b 0. 10.;
  let send price size side = Trades.append tape ~time:1. ~price ~size ~side in
  send 9. 1. Buy; send 11. 6. Sell; send 11. 6. Unknown; send 10. 4. Buy;
  Footprint.record fp b tape;
  assert (Footprint.trade_size fp 0 0 = 6. && Footprint.trade_price fp 0 1 = 11.);
  assert (not (Footprint.trade_buy fp 0 0 || Footprint.trade_buy fp 0 1));
  send 12. 10. Buy; send 13. (-1.) Sell;
  invalid (fun () -> Footprint.record fp b tape);
  assert (Footprint.trade_size fp 0 0 = 6.);
  Footprint.fill fp b 0 ~merge:1;
  assert (Footprint.rows fp = 3 && Footprint.bid fp 2 = 12.);
  invalid (fun () -> Footprint.ask fp 3);
  invalid (fun () -> Footprint.bid fp (-1));
  invalid (fun () -> Footprint.fill fp b 0 ~merge:0);
  invalid (fun () -> Footprint.fill fp b 1 ~merge:1);
  List.iter (fun p ->
    let bad = Trades.create () in
    Trades.append bad ~time:0. ~price:p ~size:1. ~side:Unknown;
    invalid (fun () -> Footprint.record fp b bad)) [nan; infinity; max_float]

(* Row sizes. A chosen one stays whatever the bars do. Otherwise it follows
   their range, but a still market must not get absurdly fine rows. *)
let () =
  List.iter (fun tick -> invalid (fun () -> Footprint.create ~tick ())) [0.; -1.; nan; infinity];
  let tick ?tick ranges price =
    let b = Bars.create () and fp = Footprint.create ?tick () in
    Footprint.check_trade fp ~price ~size:1.;
    List.iteri (fun i range ->
      Bars.append b ~time:(float_of_int i) ~open_:price ~high:(price +. range) ~low:price ~close:price ~volume:1.) ranges;
    let tape = Gen.synthetic_trades b in
    Footprint.check_trade fp ~price ~size:1.;
    Footprint.record fp b tape;
    Bars.tick b ~price:(price *. 1.5) ~volume:1.;
    Trades.append tape ~time:1e9 ~price:(price *. 1.5) ~size:1. ~side:Buy;
    Footprint.record fp b tape;
    Footprint.tick fp
  in
  assert (tick ~tick:0.25 [0.; 1000.] 5000. = 0.25);
  assert (tick [6.; 6.5] 100. = 0.5);
  let still = tick [0.] 100. in
  assert (still >= 0.001 && still <= 0.002);
  (* 200 rows of history, all but one of them flat, at a high price *)
  assert (tick (List.init 200 (fun i -> if i = 7 then 0.01 else 0.)) 1e5 >= 1.);
  assert (tick [0.] (-100.) = still && tick [0.] 0. = 1.)

(* Any tape a footprint has accepted stays accepted, whatever bars or
   trades arrive next, and a refused one changes nothing. *)
let () =
  let bar b time p = Bars.append b ~time ~open_:p ~high:p ~low:p ~close:p ~volume:1. in
  let buy tape time price size = Trades.append tape ~time ~price ~size ~side:Buy in
  let total fp b i =
    Footprint.fill fp b i ~merge:1_000_000;
    let s = ref 0. in
    for k = 0 to Footprint.rows fp - 1 do s := !s +. Footprint.ask fp k done;
    !s
  in
  (* Trades first, then a bar at a price that asks for much finer rows. *)
  let b = Bars.create () and fp = Footprint.create () and tape = Trades.create () in
  buy tape 0. 1e6 1.; buy tape 70. 1.1e6 3.;
  Footprint.record fp b tape;
  bar b 60. 1.;
  Footprint.record fp b tape;
  assert (Footprint.recorded fp = 1 && Footprint.trade_price fp 0 0 = 1.1e6 && total fp b 0 = 3.);
  (* The rows it chose grow when a live price leaves them behind. *)
  let b = Bars.create () and fp = Footprint.create () and tape = Trades.create () in
  bar b 0. 1.;
  buy tape 1. 1. 5.; buy tape 2. (-2.) 1.;
  Footprint.record fp b tape;
  let fine = Footprint.tick fp in
  buy tape 3. 1e7 2.;
  Footprint.record fp b tape;
  assert (Footprint.tick fp > fine && total fp b 0 = 8. && Footprint.trade_size fp 0 1 = 2.);
  buy tape 4. infinity 1.;
  invalid (fun () -> Footprint.record fp b tape);
  assert (total fp b 0 = 8.);
  (* A given tick refuses what it can't hold, before anything changes. *)
  let fp = Footprint.create ~tick:1. () and tape = Trades.create () in
  buy tape 1. 1. 3.;
  Footprint.record fp b tape;
  let bad = Trades.create () in
  buy bad 1. 2. 4.; buy bad 2. 1e17 10.;
  invalid (fun () -> Footprint.check_trade fp ~price:1e17 ~size:1.);
  invalid (fun () -> Footprint.record fp b bad);
  let endless = Trades.create () in
  buy endless infinity 1. 1.;
  invalid (fun () -> Footprint.record fp b endless);
  assert (Footprint.trade_price fp 0 0 = 1. && Footprint.trade_size fp 0 0 = 3. && total fp b 0 = 3.);
  let older = Trades.create () in
  buy older 0. 9. (-2.);
  Trades.prepend tape older;
  invalid (fun () -> Footprint.record fp b tape);
  assert (Footprint.trade_price fp 0 0 = 1. && Footprint.trade_size fp 0 0 = 3.)

(* Rounding in the division is forgiven, a price really below the row isn't. *)
let () =
  let row tick price =
    let b = Bars.create () and fp = Footprint.create ~tick () and tape = Trades.create () in
    append b 0. price;
    Trades.append tape ~time:0. ~price ~size:1. ~side:Buy;
    Footprint.record fp b tape;
    Footprint.fill fp b 0 ~merge:1;
    Footprint.row0 fp
  in
  assert (row 1. 0.99999995 = 0 && row 1. (-1e-7) = -1 && row 1. 0. = 0);
  for k = -30_000 to 30_000 do assert (row 0.01 (float_of_int k /. 100.) = k) done

(* Prices so far apart that a bar joins its rows in twos, fours and so on.
   Each trade must be in the output row holding its joined row's first tick. *)
let tall_bars () =
  let rng = Random.State.make [|65_536|] in
  for round = 1 to 60 do
    let b = Bars.create () and fp = Footprint.create ~tick:0.5 () and tape = Trades.create () in
    append b 0. 1.;
    let reach = 1 lsl (10 + Random.State.int rng 19) and trades = ref [] in
    for j = 1 to 40 do
      let r = Random.State.int rng (2 * reach) - reach and buy = Random.State.bool rng in
      let size = float_of_int (1 + Random.State.int rng 9) in
      trades := (r, size, buy) :: !trades;
      Trades.append tape ~time:(float_of_int j) ~price:(float_of_int r /. 2.) ~size ~side:(if buy then Buy else Sell);
      if j mod 7 = 0 || round mod 2 = 0 then Footprint.record fp b tape
    done;
    Footprint.record fp b tape;
    let rows = List.map (fun (r, _, _) -> r) !trades in
    let lo = List.fold_left Int.min max_int rows and hi = List.fold_left Int.max min_int rows in
    assert (Footprint.span fp b 0 = hi - lo + 1);
    let joined = ref 0 in
    while (hi asr !joined) - (lo asr !joined) >= 65_536 do incr joined done;
    let merge = Int.max 1 ((hi - lo) / 20_000) * (1 + Random.State.int rng 5) in
    let group r = int_of_float (Float.floor (float_of_int r /. float_of_int merge)) in
    let first = group lo in
    let bid = Array.make (group hi - first + 1) 0. and ask = Array.make (group hi - first + 1) 0. in
    List.iter (fun (r, size, buy) ->
      let a = if buy then ask else bid and k = group (Int.max lo ((r asr !joined) lsl !joined)) - first in
      a.(k) <- a.(k) +. size) !trades;
    Footprint.fill fp b 0 ~merge;
    assert (Footprint.row0 fp = first && Footprint.rows fp = Array.length bid);
    Array.iteri (fun k v -> assert (Footprint.bid fp k = v && Footprint.ask fp k = ask.(k))) bid;
    if hi - lo >= 1 lsl 24 then invalid (fun () -> Footprint.fill fp b 0 ~merge:1)
  done

let () = tall_bars ()

(* Replay the list of snapshots into a new book at each step. Independently
   count the largest number of lots by physical bar and price. *)
let naive_brightest book ~k ~j0 ~j1 =
  let a, z = Book.entries book k in
  let column j =
    let sizes = List.filter (( < ) 0) (List.map Char.code (List.of_seq (Bytes.to_seq (Book.column book ~k ~j)))) in
    match List.sort (fun a b -> Int.compare b a) sizes with
    | [] -> 0
    | largest :: _ as sizes ->
        let n = List.length sizes in
        Int.min largest (Int.max (List.nth sizes (n / 100)) (List.nth sizes (n / 2) + 12))
  in
  let j0 = Int.max a j0 and j1 = Int.min (z - 1) j1 in
  List.fold_left Int.max 0 (List.init (Int.max 0 (j1 - j0 + 1)) (fun d -> column (j0 + d)))

let book_frames () =
  let b = Bars.create () and d = Depth.create () and rng = Random.State.make [|781|] in
  let create () = Book.create ~tick:0.25 ~row0:(-8) ~rows:16 b in
  let book = create () and history = ref [] in
  let encode n = if n = 0 then 0 else 1 + int_of_float (4. *. Float.log2 (float_of_int n)) in
  let apply t (p, levels) =
    Depth.clear d;
    List.iter (fun (price,size) -> Depth.set d ~side:(if price < 0 then Bid else Ask) ~price ~size) levels;
    Book.record_at t ~i:(p - Bars.origin b) d
  in
  append b 0. 0.;
  for step = 1 to 120 do
    let time = float_of_int step in
    (match step mod 5 with
     | 0 -> let older = Bars.create () in append older (-.time) 0.; Bars.prepend b older
     | 1 | 2 -> append b time 0.
     | _ -> Bars.tick b ~price:time ~volume:2.);
    let n = Bars.length b and org = Bars.origin b in
    if step mod 4 <> 0 then begin
      let p = org + (if step mod 5 = 0 then 0 else n - 1) in
      let quiet = Random.State.int rng 3 = 0 in
      let levels = List.init 20 (fun i -> i - 10, if quiet then 0 else Random.State.int rng 100000) in
      history := (p, levels) :: !history;
      apply book (p, levels)
    end;
    let fresh = create () in
    List.iter (apply fresh) (List.rev !history);
    for i = 0 to n - 1 do
      let snapshots = List.filter_map (fun (p,l) -> if p = i + org then Some l else None) !history in
      assert (Book.has_depth book i = (snapshots <> []));
      for r = 0 to 15 do
        let lots = List.map (List.assoc (r - 8)) snapshots in
        assert (Book.depth book i r = encode (List.fold_left Int.max 0 lots));
        if i = n - 1 then
          let latest = match lots with [] -> 0 | x :: _ -> if r < 8 then x else -x in
          assert (Book.latest book r = latest)
      done
    done;
    for k = 0 to 6 do
      let a,z = Book.entries book k in
      for j = a to z - 1 do assert (Book.column fresh ~k ~j = Book.column book ~k ~j) done;
      let j0 = a - 1 + Random.State.int rng 5 and j1 = z - Random.State.int rng 3 in
      assert (Book.brightest book ~k ~j0 ~j1 = naive_brightest book ~k ~j0 ~j1);
      let x0 = float_of_int (Random.State.int rng (4 * n + 20) - 10) /. 4. in
      let x1 = x0 +. (float_of_int (1 + Random.State.int rng 40) /. 4.) in
      let seen = List.filter (fun i -> float_of_int i +. 0.5 > x0 && float_of_int i -. 0.5 < x1) (List.init n Fun.id) in
      let groups = List.map (fun i -> (i + org) asr k) seen in
      let want = match groups with [] -> 0, -1 | j :: _ -> j, List.fold_left Int.max j groups in
      assert (Book.visible book ~k ~x0 ~x1 = want)
    done
  done

let () = book_frames ()

let () =
  let b = Bars.create () in
  let t = Book.create ~tick:1. ~row0:0 ~rows:2 b in
  append b 0. 0.;
  Book.record_rows t [|max_int; -1|];
  let v = Book.version t ~k:3 ~j:0 in
  Book.record_rows t [|0; -2|];
  assert (Book.version t ~k:3 ~j:0 <> v && Book.depth t 0 0 > 100 && Book.latest t 0 = 0);
  invalid (fun () -> Book.record_rows t [|1;min_int|]);
  assert (Book.latest t 0 = 0 && Book.latest t 1 = -2);
  for i = 1 to Book.cap do append b (float_of_int i) 0. done;
  assert (Book.first t = 1 && Book.brightest t ~k:3 ~j0:0 ~j1:0 = 0);
  for i = Book.cap + 1 to Book.cap + 3 do
    append b (float_of_int i) 0.;
    Book.record_rows t [|0; 1|];
    assert (Book.depth t i 0 = 0 && Book.depth t i 1 = 1)
  done

(* What the brightest colour stands for, in columns of 1,000 prices. *)
let () =
  let b = Bars.create () in
  let t = Book.create ~tick:1. ~row0:0 ~rows:1000 b and time = ref 0. in
  let brightest lots =
    append b !time 0.;
    time := !time +. 1.;
    Book.record_rows t (Array.init 1000 lots);
    let j = Bars.length b - 1 in
    let bright = Book.brightest t ~k:0 ~j0:j ~j1:j in
    assert (bright = naive_brightest t ~k:0 ~j0:j ~j1:j);
    bright
  in
  let byte lots = 1 + int_of_float (4. *. Float.log2 (float_of_int lots)) in
  assert (brightest (fun _ -> 0) = 0);
  assert (brightest (fun _ -> 5) = byte 5);
  (* ten huge orders among sizes that double every 100 prices *)
  assert (brightest (fun r -> if r mod 100 = 50 then 1_000_000 else 1 lsl (r / 100)) = byte 512);
  (* a lone wall in an even book keeps the rest dark *)
  assert (brightest (fun r -> if r = 500 then 400 else 8) = byte 64);
  assert (brightest (fun r -> if r = 500 then 20 else 8) = byte 20);
  (* more orders in the same bar replace the answer *)
  Book.record_rows t (Array.make 1000 4096);
  let j = Bars.length b - 1 in
  assert (Book.brightest t ~k:0 ~j0:j ~j1:j = byte 4096);
  (* the group of all these bars still has the huge orders *)
  assert (Book.brightest t ~k:9 ~j0:0 ~j1:0 = byte (8 * 4096))

let () =
  let bars = Gen.bars 300 and j = ref 0 in
  let tape = Gen.synthetic_trades bars in
  for i = 0 to Bars.length bars - 1 do
    let hi = ref neg_infinity and lo = ref infinity and volume = ref 0. in
    assert (Trades.price tape !j = Bars.open_ bars i);
    while !j < Trades.length tape && Trades.time tape !j = Bars.time bars i do
      let p = Trades.price tape !j in
      hi := Float.max p !hi; lo := Float.min p !lo;
      volume := !volume +. Trades.size tape !j;
      incr j
    done;
    assert (!hi = Bars.high bars i && !lo = Bars.low bars i && !volume = Bars.volume bars i);
    assert (Trades.price tape (!j - 1) = Bars.close bars i);
    assert (Trades.size tape (!j - 1) > 0. && Trades.size tape (!j - 1) < 0.1 *. Bars.volume bars i)
  done;
  assert (!j = Trades.length tape)

(* Loading whole columns gives the same bars as appending one at a time,
   whichever block or chunk the last bar ends in. *)
let () =
  List.iter (fun n ->
    let one = Gen.bars n in
    let column get = Float.Array.init n (get one) in
    let volume = column Bars.volume in
    if n > 20 then Float.Array.set volume 20 nan;
    let one = Bars.create () in
    let from = Gen.bars n in
    for i = 0 to n - 1 do
      Bars.append one ~time:(Bars.time from i) ~open_:(Bars.open_ from i) ~high:(Bars.high from i)
        ~low:(Bars.low from i) ~close:(Bars.close from i) ~volume:(Float.Array.get volume i)
    done;
    let column get = Float.Array.init n (get from) in
    let time = column Bars.time in
    let load time =
      Bars.of_arrays ~time ~open_:(column Bars.open_) ~high:(column Bars.high) ~low:(column Bars.low)
        ~close:(column Bars.close) ~volume
    in
    let all = load time in
    let same () =
      assert (Bars.length all = Bars.length one && Bars.origin all = Bars.origin one);
      List.iter (fun get ->
        for i = 0 to Bars.length one - 1 do assert (Float.equal (get one i) (get all i)) done)
        Bars.[ time; open_; high; low; close; volume ];
      let r = Colstore.Pyramid.range () and s = Colstore.Pyramid.range () in
      for _ = 1 to 200 do
        let i = Random.int (Bars.length one + 1) in
        let j = i + Random.int (Bars.length one + 1 - i) in
        List.iter (fun range ->
          range one i j r;
          range all i j s;
          assert (r.lo = s.lo && r.hi = s.hi)) Bars.[ price_range; volume_range ]
      done
    in
    same ();
    let v = Bars.version all in
    assert (Bars.min_edit_since all v = max_int && (n = 0 || Bars.min_edit_since all 0 = 0));
    let last = if n = 0 then 0. else Bars.last_time one in
    for i = 1 to 40 do
      List.iter (fun b ->
        Bars.append b ~time:(last +. float_of_int i) ~open_:5. ~high:9. ~low:1. ~close:5. ~volume:2.;
        Bars.tick b ~price:(float_of_int i) ~volume:3.) [ one; all ]
    done;
    (* 80 mutations: more than the ring remembers. *)
    assert (Bars.min_edit_since all v = 0);
    same ();
    if n > 1 then
      List.iter (fun x ->
        let bad = Float.Array.copy time in
        Float.Array.set bad (n - 1) x;
        match load bad with
        | exception Invalid_argument _ -> ()
        | _ -> failwith "expected Invalid_argument")
        [ nan; infinity; Float.Array.get time (n - 2) ])
    [ 0; 1; 15; 16; 17; 4095; 4096; 4097; 9000 ]
