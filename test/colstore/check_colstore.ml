open Colstore

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let value () =
  match Random.int 32 with
  | 0 -> nan
  | 1 -> infinity
  | 2 -> neg_infinity
  | _ -> Random.float 2000. -. 1000.

let extrema a i j (r : Pyramid.range) =
  let lo = ref infinity and hi = ref neg_infinity in
  for k = Int.max 0 i to Int.min (Array.length a) j - 1 do
    if a.(k) < !lo then lo := a.(k);
    if a.(k) > !hi then hi := a.(k)
  done;
  assert (r.lo = !lo && r.hi = !hi)

(* Logical indices move, physical positions don't. *)
let columns bits =
  let c = Column.create ~bits () and p = Pyramid.create () and r = Pyramid.range () in
  let a = ref [||] and origin = ref 0 in
  for step = 0 to 180 do
    let n = Array.length !a and batch = Array.init (1 + Random.int 37) (fun _ -> value ()) in
    let k = Array.length batch in
    let i, j =
      if step = 0 || Random.bool () then begin
        Column.prepend c k;
        origin := !origin - k;
        a := Array.append batch !a;
        0, k
      end
      else if Random.bool () then begin
        Column.reserve c (n + k);
        a := Array.append !a batch;
        n, n + k
      end
      else begin
        let i = Random.int n in
        !a.(i) <- value ();
        i, i + 1
      end
    in
    let len = Array.length !a in
    for m = i to j - 1 do Column.set c m !a.(m) done;
    assert (Column.origin c = !origin);
    Pyramid.touch p c ~lo:!origin ~hi:(!origin + len) (!origin + i) (!origin + j);
    Array.iteri (fun m y ->
        assert (Float.equal y (Column.get c m));
        assert (Float.equal y (Column.raw c (!origin + m)))) !a;
    for _ = 1 to 5 do
      let i = Random.int (len + 1) in
      let j = i + Random.int (len - i + 1) in
      Pyramid.minmax p c (!origin + i) (!origin + j) r;
      extrema !a i j r
    done
  done

(* Whatever used the memory before. *)
let unwritten () =
  for round = 1 to 50 do
    let c = Column.create ~bits:5 () in
    Column.reserve c 320;
    for i = 0 to 319 do
      assert (Float.equal (Column.get c i) 0.);
      Column.set c i (float round)
    done;
    let a = Grow.floats 40 in
    assert (Float.Array.for_all (Float.equal 0.) a);
    Float.Array.fill a 0 40 (float round);
    assert (Float.equal (Float.Array.get (Grow.floats_keep a 40 60) 59) 0.);
    if round mod 10 = 0 then Gc.full_major ()
  done

(* Against Array.blit, overlapping both ways, in the minor and major heaps. *)
let ints () =
  let a = Array.init 5000 (fun i -> i * 7919 lxor min_int) in
  Gc.full_major ();
  let check a =
    let last = Array.length a in
    List.iter (fun (i, j, n) ->
        let got = Array.copy a and want = Array.copy a in
        Grow.blit_ints got i got j n;
        Array.blit want i want j n;
        assert (got = want);
        let grown = Grow.ints_keep a (last + n) ~fill:(-1) in
        assert (Array.sub grown 0 last = a && Array.for_all (( = ) (-1)) (Array.sub grown last n)))
      [0, 0, last; 0, 3, last - 3; 3, 0, last - 3; 5, 5, 1; last, last, 0; 1, 6, 2];
    List.iter (fun (i, j, n) -> invalid (fun () -> Grow.blit_ints a i a j n))
      [0, 0, -1; -1, 0, 1; 0, -1, 1; 0, 1, last; 1, 0, last; 0, 0, max_int; max_int, 0, 1; 0, min_int, 1]
  in
  check a;
  check (Array.init 9 Fun.id)

let () =
  unwritten ();
  ints ();
  Random.init 1382;
  List.iter columns [0; 1; 3; 4; 5; 12];
  let c = Column.create ~bits:0 () in
  Column.reserve_raw c (max_int - 2) max_int;
  Column.raw_set c (max_int - 1) 7.;
  assert (Column.raw c (max_int - 1) = 7.);
  invalid (fun () -> Column.prepend c (-1));
  assert (Column.origin c = 0);
  invalid (fun () -> Column.create ~bits:(-1) ());
  invalid (fun () -> Column.create ~bits:Sys.int_size ());
  let c = Column.create ~bits:0 () in
  Column.reserve_raw c min_int (min_int + 3);
  Column.raw_set c min_int 4.;
  invalid (fun () -> Column.reserve_raw c 0 1);
  assert (Column.raw c min_int = 4.)

let series () =
  let s = Series.indexed () and a = ref [||] and r = Series.range () in
  for _ = 1 to 350 do
    let n = Array.length !a and batch = Array.init (1 + Random.int 100) (fun _ -> value ()) in
    let k = Array.length batch and version = Series.version s in
    let first =
      match Random.int 4 with
      | 0 ->
          Series.front s k;
          Array.iteri (Column.set (Series.unsafe_ys s)) batch;
          Series.touched s 0 k;
          a := Array.append batch !a;
          0
      | 1 ->
          Series.reserve s (n + k);
          Array.iteri (fun i -> Column.set (Series.unsafe_ys s) (n + i)) batch;
          Series.commit s ~from:n ~len:(n + k);
          a := Array.append !a batch;
          n
      | 2 when n > 0 ->
          let i = Random.int n in
          Series.set_y s i batch.(0);
          !a.(i) <- batch.(0);
          i
      | _ ->
          Series.append s (float_of_int n) batch.(0);
          a := Array.append !a [|batch.(0)|];
          n
    in
    assert (Series.min_edit_since s version = first);
    let len = Array.length !a in
    assert (Series.length s = len);
    Array.iteri (fun i y ->
        assert (Series.x s i = float_of_int i);
        assert (Float.equal y (Series.y s i))) !a;
    let i = Random.int (len + 128) - 64 and bits = Random.int 14 in
    Series.minmax_group s i bits r;
    extrema !a i (i + (1 lsl bits)) r;
    Series.minmax s min_int max_int r;
    extrema !a 0 len r
  done

let () =
  series ();
  let s = Series.indexed () and r = Series.range () in
  Series.minmax_group s (max_int - 15) 4 r;
  assert (r.lo = infinity && r.hi = neg_infinity);
  invalid (fun () -> Series.minmax_group s 0 (-1) r);
  invalid (fun () -> Series.minmax_group s 0 (Sys.int_size - 1) r);
  Series.front s 1;
  Column.set (Series.unsafe_ys s) 0 42.;
  Series.touched s 0 1;
  Series.minmax s 0 min_int r;
  assert (r.lo = infinity && r.hi = neg_infinity);
  Series.minmax_group s (-1) 4 r;
  assert (r.lo = 42. && r.hi = 42.)

let () =
  let s = Series.indexed () in
  invalid (fun () -> Series.commit s ~from:0 ~len:1);
  invalid (fun () -> Series.commit s ~from:(-1) ~len:0);
  invalid (fun () -> Series.touched s (-1) 0);
  invalid (fun () -> Series.touched s 0 1);
  invalid (fun () -> Series.front s (-1));
  assert (Series.length s = 0 && Series.origin s = 0 && Series.version s = 0);
  Series.reserve s 2;
  Series.front s 1;
  invalid (fun () -> Series.front s max_int);
  for i = 0 to 2 do Column.set (Series.unsafe_ys s) i 7. done;
  Series.commit s ~from:0 ~len:3;
  assert (Series.last_x s = 2. && Series.last_y s = 7.)

let () =
  let s = Series.create () in
  invalid (fun () -> Series.append s nan 0.);
  Series.append s 1. nan;
  invalid (fun () -> Series.append s nan 2.);
  invalid (fun () -> Series.append s 0. 1.);
  assert (Series.version s = 1 && Series.last_x s = 1. && Float.is_nan (Series.last_y s))

let () =
  let s = Series.indexed () in
  Series.reserve s 16384;
  Series.front s 1;
  for i = 0 to 16384 do Column.set (Series.unsafe_ys s) i 0. done;
  Series.commit s ~from:0 ~len:16385;
  assert (Series.last_x s = 16384.)

let () =
  let s = Series.indexed () in
  Series.front s 3;
  assert (Series.min_edit_since s (-1) = 0);
  for i = 0 to 2 do Column.set (Series.unsafe_ys s) i 0. done;
  Series.touched s 0 3;
  assert (Series.min_edit_since s min_int = 0);
  assert (Series.min_edit_since s (Series.version s + 1) = 0);
  for _ = 1 to 64 do Series.set_last s 7. done;
  assert (Series.min_edit_since s 2 = 2);
  assert (Series.min_edit_since s 1 = 0);
  assert (Series.min_edit_since s (Series.version s) = max_int)

let () =
  let s = Series.create () in
  List.iter (fun x -> Series.append s x 0.) [0.; 1.; 1.];
  let search bound =
    List.iter (fun (lo, hi) -> invalid (fun () -> bound lo hi))
      [4, 4; -1, -1; -1, 2; 0, 4; 2, 1; min_int, max_int]
  in
  search (Series.lower_bound s (Float_u.of_float 0.));
  search (Series.upper_bound s (Float_u.of_float 0.))

(* A whole column at once is the same series as one point at a time. *)
let () =
  List.iter (fun n ->
    let xs = Float.Array.init n (fun i -> float_of_int (i / 3)) and ys = Float.Array.init n (fun _ -> value ()) in
    let all = Series.of_arrays xs ys and one = Series.create () in
    Float.Array.iter2 (fun x y -> Series.append one x y) xs ys;
    let same () =
      assert (Series.length all = Series.length one);
      for i = 0 to Series.length one - 1 do
        assert (Series.x all i = Series.x one i && Float.equal (Series.y all i) (Series.y one i))
      done;
      let r = Series.range () and s = Series.range () in
      for _ = 1 to 200 do
        let i = Random.int (Series.length one + 1) in
        let j = i + Random.int (Series.length one + 1 - i) in
        Series.minmax one i j r;
        Series.minmax all i j s;
        assert (r.lo = s.lo && r.hi = s.hi)
      done
    in
    same ();
    for _ = 1 to 40 do
      let y = value () in
      List.iter (fun s -> Series.append s 1e6 y; Series.set_last s (y /. 2.)) [ one; all ]
    done;
    same ();
    if n > 1 then
      List.iter (fun x ->
        let bad = Float.Array.copy xs in
        Float.Array.set bad (n - 1) x;
        invalid (fun () -> Series.of_arrays bad ys)) [ nan; -1. ])
    [ 0; 1; 15; 16; 17; 4095; 4096; 4097; 9000 ]
