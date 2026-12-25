open Colstore
open Stats.Realised

type bars = { o : Column.t; h : Column.t; l : Column.t; c : Column.t }
type method_ = Close | Parkinson | Garman_klass | Yang_zhang
let methods = [Close; Parkinson; Garman_klass; Yang_zhang]

let column n =
  let c = Column.create ~bits:5 () in
  Column.reserve c n;
  c

let bars n = { o = column n; h = column n; l = column n; c = column n }
let set b i o h l c =
  Column.set b.o i o; Column.set b.h i h; Column.set b.l i l; Column.set b.c i c

let run kind b ~dst ~first ~p ~from ~n annual =
  let periods_per_year = Float_u.of_float annual in
  match kind with
  | Close -> close_to_close ~src:b.c ~dst ~first ~p ~from ~n ~periods_per_year
  | Parkinson -> parkinson ~high:b.h ~low:b.l ~dst ~first ~p ~from ~n ~periods_per_year
  | Garman_klass ->
    garman_klass ~open_:b.o ~high:b.h ~low:b.l ~close:b.c ~dst ~first ~p ~from ~n ~periods_per_year
  | Yang_zhang ->
    yang_zhang ~open_:b.o ~high:b.h ~low:b.l ~close:b.c ~dst ~first ~p ~from ~n ~periods_per_year

let square x = x *. x

(* Two passes over log prices, starting afresh for every output. *)
let direct b kind first p annual i =
  let prev = kind = Close || kind = Yang_zhang in
  if i < first || i - first < (if prev then p else p - 1) || (p = 1 && prev) then nan
  else
    let price col j =
      let x = Column.get col j in
      if x <= 0. || not (Float.is_finite x) then raise Exit;
      log x
    in
    let o = price b.o and h = price b.h and l = price b.l and c = price b.c in
    let sum f = List.fold_left (+.) 0. (List.init p (fun j -> f (i - j))) in
    let n = float_of_int p in
    let mean f = sum f /. n in
    let var f =
      let m = mean f in
      sum (fun j -> square (f j -. m)) /. (n -. 1.)
    in
    let range j =
      if h j < l j then raise Exit;
      square (h j -. l j)
    in
    let day j =
      if h j < max (o j) (c j) || l j > min (o j) (c j) then raise Exit;
      c j -. o j
    in
    try
      let v = match kind with
        | Close -> var (fun j -> c j -. c (j - 1))
        | Parkinson -> mean range /. (4. *. log 2.)
        | Garman_klass -> 0.5 *. mean range +. (1. -. log 4.) *. mean (fun j -> square (day j))
        | Yang_zhang ->
          let k = 0.34 /. (1.34 +. (n +. 1.) /. (n -. 1.)) in
          let rs j =
            let u = h j -. o j and d = l j -. o j in
            u *. (u -. day j) +. d *. (d -. day j)
          in
          var (fun j -> o j -. c (j - 1)) +. k *. var day +. (1. -. k) *. mean rs
      in
      sqrt (annual *. v)
    with Exit -> nan

let verify b n =
  let annual = 365.25 and dst = column n in
  List.iter (fun kind ->
    List.iter (fun (first, p) ->
      let check ~from ~stop =
        for i = 0 to n - 1 do Column.set dst i (-1.) done;
        run kind b ~dst ~first ~p ~from ~n:stop annual;
        for i = 0 to n - 1 do
          let expected = if i < from || i >= stop then -1. else direct b kind first p annual i in
          let x = Column.get dst i in
          if not ((Float.is_nan expected && Float.is_nan x) || abs_float (x -. expected) < 1e-8) then
            failwith (Printf.sprintf "p=%d first=%d from=%d i=%d: expected %.15g, got %.15g" p first from i expected x)
        done
      in
      check ~from:0 ~stop:n;
      check ~from:47 ~stop:(n-2);
      check ~from:(n-1) ~stop:n;
      check ~from:n ~stop:n
    ) [0,1; 0,2; 5,7; 1,32; 60,3; 7,max_int; max_int,4]) methods

let rejects f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let () =
  let n = 250 in
  let b = bars n and rng = Random.State.make [|543|] in
  for i = 0 to n - 1 do set b i 100. 100. 100. 100. done;
  verify b n;
  let rnd () = Random.State.float rng 5. in
  for i = 0 to n - 1 do
    let o = 100. +. rnd () and c = 100. +. rnd () in
    set b i o (max o c +. rnd ()) (min o c -. rnd ()) c
  done;
  verify b n;
  List.iteri (fun i x ->
    let j = 40 * i + 10 in
    Column.set b.c j x; Column.set b.o (j+7) x; Column.set b.l (j+15) x; Column.set b.h (j+22) x
  ) [0.; -1.; nan; infinity; neg_infinity];
  set b 215 5. 4. 3. 4.;
  set b 220 4. 3. 5. 4.;
  for i = 230 to n - 1 do set b i 10. 10. 10. 10. done;
  verify b n;
  let dst = column n in
  Column.set dst 0 42.;
  List.iter (fun kind ->
    let bad = run kind b ~dst ~first:0 ~p:7 ~from:0 ~n in
    List.iter (fun annual -> rejects (fun () -> bad annual)) [0.; -1.; infinity; nan];
    rejects (fun () -> run kind b ~dst:b.h ~first:0 ~p:0 ~from:0 ~n 252.);
    rejects (fun () -> run kind b ~dst ~first:(-1) ~p:4 ~from:0 ~n 252.);
    rejects (fun () -> run kind b ~dst ~first:0 ~p:4 ~from:(n+1) ~n 252.);
    assert (Column.get dst 0 = 42.)) methods;
  rejects (fun () -> run Close b ~dst:b.c ~first:0 ~p:4 ~from:0 ~n 252.)

(* GBM with zero log drift and no overnight gap. At 8192 days, the
   close-based relative standard error is about 1/sqrt(2*8192) = 0.8%.
   Sampling extrema on 2048 substeps misses about 0.58/sqrt(2048)
   daily standard deviations per extreme, roughly 2% downward bias
   in range-based volatility. Allow 5% for both effects together. *)
let () =
  let p = 8192 and steps = 2048 and annual = 252. and sigma = 0.2 in
  let n = p + 1 and rng = Random.State.make [|300|] in
  let b = bars n and dst = column n and x = ref (log 100.) in
  let scale = sigma /. sqrt (annual *. float_of_int steps) in
  set b 0 100. 100. 100. 100.;
  for i = 1 to p do
    let o = !x and hi = ref !x and lo = ref !x in
    let step z =
      x := !x +. scale *. z;
      hi := max !hi !x; lo := min !lo !x
    in
    for _ = 1 to steps / 2 do
      let radius = sqrt (-2. *. log (1. -. Random.State.float rng 1.)) in
      let theta = Random.State.float rng (2. *. Float.pi) in
      step (radius *. cos theta); step (radius *. sin theta)
    done;
    set b i (exp o) (exp !hi) (exp !lo) (exp !x)
  done;
  List.iter (fun kind ->
    run kind b ~dst ~first:0 ~p ~from:p ~n annual;
    let vol = Column.get dst p in
    Printf.printf "GBM annual volatility %.6f (target %.2f)\n" vol sigma;
    assert (abs_float (vol /. sigma -. 1.) < 0.05)) methods
