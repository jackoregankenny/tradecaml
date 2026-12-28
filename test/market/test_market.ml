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

(* Keep the grid and the initial walls fixed for byte-for-byte comparisons.
   Across prepends walls have their own seed, so reduce the raw columns
   independently and compare every merged group instead. *)
let book_frames () =
  let rng = Random.State.make [| 781 |] and book = Book.create () in
  let b = Bars.create () in
  append b 0. (-10.);
  append b 1. 10.;
  let check () =
    Book.sync book b;
    let n = Bars.length b and org = Bars.origin b in
    assert (Book.length book = n && Book.origin book = org);
    if org = 0 then begin
      let fresh = Book.create () in
      Book.sync fresh b;
      for i = 0 to n - 1 do
        let read t =
          let bytes, off = Book.column t ~k:0 ~j:i in
          Bytes.sub_string bytes off (Book.rows t)
        in
        assert (read fresh = read book);
        for m = 0 to Book.trades_per - 1 do
          assert (Book.trade_price fresh i m = Book.trade_price book i m);
          assert (Book.trade_size fresh i m = Book.trade_size book i m);
          assert (Book.trade_buy fresh i m = Book.trade_buy book i m)
        done
      done
    end;
    let k = 1 + Random.State.int rng 5 in
    Book.prepare book k;
    let a, z = Book.entries book k in
    assert (a = org asr k && z = ((org + n - 1) asr k) + 1);
    for j = a to z - 1 do
      let bytes, off = Book.column book ~k ~j in
      let expected = Bytes.make (Book.rows book) '\000' in
      for p = Int.max org (j lsl k) to Int.min (org + n) ((j + 1) lsl k) - 1 do
        let col, start = Book.column book ~k:0 ~j:p in
        Bytes.iteri (fun r x -> if Bytes.get col (start + r) > x then Bytes.set expected r (Bytes.get col (start + r))) expected
      done;
      assert (Bytes.sub bytes off (Book.rows book) = expected)
    done
  in
  check ();
  for i = 2 to 180 do
    let p = Random.State.float rng 16. -. 8. in
    (match Random.State.int rng 4 with
    | 0 when i > 90 ->
        let older = Bars.create () in
        append older (-.float_of_int i) p;
        Bars.prepend b older
    | 1 -> Bars.tick b ~price:p ~volume:1.
    | 2 when Bars.length b > 2 ->
        let j = 2 + Random.State.int rng (Bars.length b - 2) in
        Bars.set b j ~open_:p ~high:p ~low:p ~close:p ~volume:3.
    | _ -> append b (float_of_int i) p);
    if Random.State.bool rng then check ()
  done;
  check ()

let () = book_frames ()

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

(* The forming bar can leave the grid and return between two frames.
   A rebuild must cover every high and low, even without an append. *)
let book_grid () =
  let b = Bars.create () and book = Book.create () in
  append b 0. 100.;
  Book.sync book b;
  let check () =
    Book.sync book b;
    let lo = float_of_int (Book.row0 book) *. Book.tick book in
    let hi = float_of_int (Book.row0 book + Book.rows book) *. Book.tick book in
    for i = 0 to Bars.length b - 1 do
      assert (lo <= Bars.low b i && Bars.high b i < hi)
    done
  in
  let epoch = Book.epoch book in
  Bars.tick b ~price:105. ~volume:2.;
  Bars.tick b ~price:100. ~volume:2.;
  check ();
  assert (Book.epoch book > epoch);
  let rng = Random.State.make [| 31 |] in
  for i = 1 to 100 do
    let p = Random.State.float rng 400. -. 200. in
    (match Random.State.int rng 4 with
    | 0 -> append b (float_of_int i) p
    | 1 ->
        let older = Bars.create () in
        append older (Bars.first_time b -. 1.) p;
        Bars.prepend b older
    | 2 -> Bars.set b (Random.State.int rng (Bars.length b)) ~open_:p ~high:p ~low:p ~close:p ~volume:0.
    | _ -> Bars.tick b ~price:p ~volume:1.);
    if Random.State.bool rng then check ()
  done;
  check ()

let () = book_grid ()

let () =
  let book = Book.create () and b = Bars.create () in
  append b 0. 100.;
  Book.sync book b;
  let empty = Bars.create () in
  Book.sync book empty;
  assert (Book.rows book = 0);
  append empty 1. 0.;
  Book.sync book empty;
  assert (Book.rows book > 0)

(* Rebin the unmerged footprint with mathematical floor division. *)
let merged_rows () =
  let fp = Footprint.create () and b = Bars.create () in
  let rng = Random.State.make [| 76 |] in
  for i = 0 to 99 do
    let low = float_of_int (Random.State.int rng 40 - 30) in
    let high = low +. 14. in
    Bars.append b ~time:(float_of_int i) ~open_:low ~high ~low ~close:high ~volume:1000.
  done;
  Footprint.sync fp b;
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
  let t = Book.create () and b = Bars.create () in
  Book.prepare t 2;
  assert (Book.entries t 2 = (0,0));
  List.iter (fun k -> invalid (fun () -> Book.prepare t k)) [-1; Sys.int_size - 1; max_int];
  append b 0. 5.;
  Book.sync t b;
  List.iter (fun j -> invalid (fun () -> Book.column t ~k:1 ~j)) [-1; 1; max_int];
  List.iter (fun (i,m) ->
    invalid (fun () -> Book.trade_size t i m);
    invalid (fun () -> Book.trade_price t i m);
    invalid (fun () -> Book.trade_buy t i m)) [-1,0; 1,0; 0,-1; 0,Book.trades_per]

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

(* Start with zero-volume bars, then replay each observed volume delta
   by physical bar and price. Prepending must preserve every live cell. *)
let footprint_frames () =
  let fp = Footprint.create () and b = Bars.create () in
  let rng = Random.State.make [| 555 |] in
  let history = Bars.create () in
  append history 0. 5.;
  Footprint.sync fp history;
  Bars.tick history ~price:4. ~volume:1.;
  Footprint.sync fp history;
  let fresh time = Bars.append b ~time ~open_:0. ~high:0. ~low:0. ~close:0. ~volume:0. in
  fresh 0.;
  Footprint.sync fp b;
  let prices = Hashtbl.create 32 and up = ref true and prev = ref 0. and vol = ref 0. in
  let check () =
    Footprint.sync fp b;
    let last = Bars.length b - 1 in
    let close = Bars.last_close b and v = Bars.volume b last in
    if v > !vol then begin
      if close <> !prev then up := close > !prev;
      let key = last + Bars.origin b, int_of_float close, !up in
      let was = Option.value (Hashtbl.find_opt prices key) ~default:0. in
      Hashtbl.replace prices key (was +. v -. !vol)
    end;
    prev := close;
    vol := v;
    let total = ref 0. in
    for i = -Bars.origin b to last do
      Footprint.fill fp b i ~merge:1;
      for k = 0 to Footprint.rows fp - 1 do
        let expected side =
          Option.value (Hashtbl.find_opt prices (i + Bars.origin b, Footprint.row0 fp + k, side)) ~default:0.
        in
        assert (Footprint.ask fp k = expected true && Footprint.bid fp k = expected false);
        total := !total +. Footprint.ask fp k +. Footprint.bid fp k
      done
    done;
    assert (!total = Hashtbl.fold (fun _ x sum -> x +. sum) prices 0.)
  in
  Bars.tick b ~price:0. ~volume:1.;
  check ();
  for i = 1 to 100 do
    (match Random.State.int rng 6 with
    | 0 -> check (); fresh (float_of_int i); vol := 0.
    | 1 ->
        let older = Bars.create () in
        append older (-.float_of_int i) 0.;
        Bars.prepend b older
    | 2 ->
        let j = Bars.length b - 1 in
        Bars.set b j ~open_:0. ~high:5. ~low:(-5.) ~close:0. ~volume:(1. +. Bars.volume b j)
    | _ -> Bars.tick b ~price:(float_of_int (Random.State.int rng 11 - 5)) ~volume:1.);
    if Random.State.bool rng then check ()
  done;
  check ()

let () = footprint_frames ()

let () =
  let b = Bars.create () and fp = Footprint.create () in
  append b 2_200_000_000. 3.;
  Footprint.sync fp b;
  Footprint.fill fp b 0 ~merge:1;
  invalid (fun () -> Footprint.ask fp 1);
  invalid (fun () -> Footprint.bid fp (-1));
  invalid (fun () -> Footprint.fill fp b 0 ~merge:0);
  invalid (fun () -> Footprint.fill fp b 1 ~merge:1);
  List.iter (fun p ->
    Bars.set b 0 ~open_:p ~high:p ~low:p ~close:p ~volume:0.;
    invalid (fun () -> Footprint.fill fp b 0 ~merge:1)) [nan; infinity; max_float]

let () =
  let book = Book.create () and b = Bars.create () in
  for i = 0 to Book.cap - 1 do append b (float_of_int i) 0. done;
  Book.sync book b;
  Book.prepare book 3;
  append b (float_of_int Book.cap) 0.;
  Book.sync book b;
  assert (Book.first book = 1);
  invalid (fun () -> Book.trade_size book 0 0);
  let bytes, off = Book.column book ~k:3 ~j:0 in
  for r = 0 to Book.rows book - 1 do
    let peak = ref 0. in
    for i = 1 to 7 do peak := Float.max !peak (Book.depth book i r) done;
    assert (float_of_int (Char.code (Bytes.get bytes (off + r))) /. 255. = !peak)
  done

let () =
  let t = Book.create () and b = Bars.create () in
  append b 0. 1.;
  Book.sync t b;
  Bars.tick b ~price:max_float ~volume:1.;
  Bars.tick b ~price:(-.max_float) ~volume:1.;
  Book.sync t b;
  assert (Float.is_finite (Book.tick t) && Book.rows t > 1);
  assert (Float.is_finite (Book.trade_price t 0 0));
  let missing = Bars.create () in
  append missing 0. nan;
  Book.sync t missing;
  assert (Book.rows t > 0);
  ignore (Book.depth t 0 0 : float)

let () =
  List.iter (fun n ->
    let xs, ys = Gen.walk n in
    assert (Float.Array.length xs = n && Float.Array.length ys = n)) [0; 1; 4097]
