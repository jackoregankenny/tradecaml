open Stats.Ewm
let of_float = Colstore.Float_u.of_float
let to_float = Colstore.Float_u.to_float

let check expected actual =
  let x = to_float actual in
  if Float.is_nan expected then assert (Float.is_nan x)
  else if not (abs_float (expected -. x) <= 1e-10 *. Float.max 1. (abs_float expected)) then
    failwith (Printf.sprintf "expected %.16g, got %.16g" expected x)

let compare_history t half_life history =
  let now, _, _ = List.hd history in
  let sum f = List.fold_left (fun s (at, x, y) ->
    s +. (2. ** ((at -. now) /. half_life)) *. f x y) 0. history in
  let w = sum (fun _ _ -> 1.) in
  let avg f = sum f /. w in
  let mx = avg (fun x _ -> x) and my = avg (fun _ y -> y) in
  let vx = avg (fun x _ -> (x -. mx) ** 2.) and vy = avg (fun _ y -> (y -. my) ** 2.) in
  let cov = avg (fun x y -> (x -. mx) *. (y -. my)) in
  check mx (mean t); check my (mean_y t);
  check vx (variance t); check vy (variance_y t); check cov (covariance t);
  check (cov /. sqrt vx /. sqrt vy) (correlation t);
  let r = to_float (correlation t) in
  assert (Float.is_nan r || abs_float r <= 1.)

let rejects f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let () =
  let rng = Random.State.make [|100|] in
  List.iter (fun irregular ->
    let half_life = 4.5 in
    let t = create ~half_life and at = ref 0. and history = ref [] in
    for _ = 1 to 500 do
      at := !at +. (if irregular then float_of_int (Random.State.int rng 12) /. 2. else 1.);
      let x = Random.State.float rng 8. -. 4. in
      let y = if irregular then Random.State.float rng 4. -. x else x in
      if irregular then add_pair t ~at:(of_float !at) (of_float x) (of_float y)
      else add t ~at:(of_float !at) (of_float x);
      history := (!at, x, y) :: !history;
      compare_history t half_life !history
    done) [true; false];
  List.iter (fun half_life -> rejects (fun () -> create ~half_life)) [0.; -1.; nan; infinity];
  let t = create ~half_life:1. in
  check nan (mean t); check nan (variance t); check nan (correlation t);
  add_pair t ~at:#1. #1. #2.;
  add_pair t ~at:#1. #3. #2.;
  List.iter (fun x ->
    add_pair t ~at:#8. (of_float x) #1.;
    add_pair t ~at:#8. #1. (of_float x);
    rejects (fun () -> add t ~at:(of_float x) #0.)) [nan; infinity; neg_infinity];
  rejects (fun () -> add t ~at:#0. #0.);
  check 2. (mean t); check 1. (variance t); check nan (correlation t);
  add_pair t ~at:#2000. #5. #6.;
  check 5. (mean t); check 0. (variance t); check nan (correlation t)
