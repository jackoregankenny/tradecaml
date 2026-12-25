open Colstore
open Scale
open Downsample

let () =
  let s = Series.indexed () and o = Lod.out () and v = View.create () and r = View.rect () in
  for i = 0 to 4 do Series.append s (float_of_int i) (float_of_int i) done;
  v.x0 <- -1e20;
  v.x1 <- 1e20;
  r.width <- 100.;
  r.height <- 100.;
  Lod.compute_grouped s v r ~group:1 ~origin:0 o;
  assert (Lod.length o = 5);
  assert (Lod.visible o = 5)

let () =
  let s = Series.indexed () and o = Lod.out () and v = View.create () and r = View.rect () in
  for i = 0 to 4 do Series.append s (float_of_int i) (float_of_int i) done;
  r.width <- 100.;
  r.height <- 100.;
  v.x1 <- 5.;
  Lod.compute_grouped s v r ~group:2 ~origin:max_int o;
  assert (Lod.length o = 12);
  List.iter (fun group ->
      match Lod.compute_grouped s v r ~group ~origin:0 o with
      | exception Invalid_argument _ -> assert (Lod.length o = 12)
      | () -> assert false) [0; -1; 3; max_int]

(* Aligned views, so the power-of-two bins coincide exactly with pixels.
   Scan the input once without using the pyramid, searches or cached bins. *)
let m4 s (v : View.t) (r : View.rect) o =
  let n = Series.length s and p = Lod.points o and k = ref 0 in
  let px i = View.px v r (Series.x s i) in
  let emit x y =
    assert (!k < Lod.length o);
    assert (Float.Array.get p (2 * !k) = x);
    assert (Float.Array.get p (2 * !k + 1) = View.py v r y);
    incr k
  in
  let raw i = emit (px i) (Series.y s i) in
  let i = ref 0 in
  while !i < n && Series.x s !i < v.x0 do incr i done;
  let start = !i in
  if !i > 0 then raw (!i - 1);
  while !i < n && Series.x s !i <= v.x1 do
    let a = !i and x = Float.floor (px !i) in
    let lo = ref infinity and hi = ref neg_infinity in
    while !i < n && Series.x s !i <= v.x1 && Float.floor (px !i) = x do
      let y = Series.y s !i in
      lo := Float.min y !lo;
      hi := Float.max y !hi;
      incr i
    done;
    if !i - a <= 3 then for j = a to !i - 1 do raw j done
    else begin
      raw a;
      let up = Series.y s a <= Series.y s (!i - 1) in
      emit (x +. 0.5) (if up then !lo else !hi);
      emit (x +. 0.5) (if up then !hi else !lo);
      raw (!i - 1)
    end
  done;
  assert (Lod.visible o = !i - start);
  if !i < n then raw !i;
  assert (!k = Lod.length o)

let () =
  Random.init 837;
  let s = Series.indexed () and other = Series.indexed () and o = Lod.out () in
  let append s = Series.append s (float_of_int (Series.length s)) (float_of_int (Random.int 256)) in
  for _ = 1 to 8193 do append s; append other done;
  let v = View.create () and r = View.rect () in
  r.width <- 64.; r.height <- 256.; v.y1 <- 256.;
  let check s =
    Lod.compute s v r o;
    assert (Lod.reduced o);
    m4 s v r o
  in
  v.x1 <- 512.;
  check s;
  check other;
  let scale = ref 8 in
  for _ = 1 to 300 do
    (match Random.int 7 with
    | 0 -> scale := 1 lsl (2 + Random.int 5)
    | 1 -> r.width <- float_of_int (20 + Random.int 80)
    | 2 -> Series.set_y s (Random.int (Series.length s)) (-1000.)
    | 3 ->
        let k = 1 + Random.int 40 in
        Series.front s k;
        for i = 0 to k - 1 do Column.set (Series.unsafe_ys s) i 111. done;
        Series.touched s 0 k
    | 4 -> for _ = 1 to Random.int 100 do append s done
    | 5 -> v.x0 <- float_of_int (Random.int 50 * 64)
    | _ -> ());
    v.x1 <- v.x0 +. (float_of_int !scale *. r.width);
    check s
  done

let () =
  let s = Series.create () and v = View.create () and r = View.rect () and o = Lod.out () in
  r.width <- 1.; r.height <- 1.;
  List.iter (fun y -> Series.append s 0. y) [2.; -1.; 3.; 5.; 1.];
  Lod.set_log o true;
  Lod.compute s v r o;
  let gap = ref false in
  for i = 0 to Lod.length o - 1 do
    if Float.Array.get (Lod.points o) (2 * i) = Lod.break then gap := true;
    assert (Float.is_finite (Float.Array.get (Lod.points o) (2 * i + 1)))
  done;
  assert !gap

let () =
  let s = Series.create () and v = View.create () and r = View.rect () and o = Lod.out () in
  v.x0 <- 1700000000.;
  v.x1 <- Float.next_after v.x0 infinity;
  r.width <- 8.; r.height <- 1.;
  for _ = 1 to 25 do Series.append s v.x0 1. done;
  for _ = 1 to 25 do Series.append s v.x1 0. done;
  Lod.compute s v r o;
  assert (Lod.visible o = 50);
  assert (Lod.length o = 8);
  assert (Float.Array.get (Lod.points o) 0 = 0.);
  assert (Float.Array.get (Lod.points o) 14 = 8.);
  v.x1 <- infinity;
  Lod.compute s v r o;
  assert (Lod.length o = 0)
