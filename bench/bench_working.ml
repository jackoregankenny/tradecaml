open Working

let measure name step =
  let n = 1_000_000 in
  for i = 1 to 1_000 do step i done;
  let before = Gc.minor_words () and start = Unix.gettimeofday () in
  for i = 1 to n do step i done;
  let elapsed = Unix.gettimeofday () -. start and words = Gc.minor_words () -. before in
  Printf.printf "%-32s %8.1f ns/op  %.5f minor words/op\n%!" name
    (elapsed *. 1e9 /. float n) (words /. float n)

let ladder w bid =
  for i = 0 to 4 do want w Buy ~price:(bid - i) ~lots:10 done;
  update w ~limit:50

let answer w =
  let #{ id; price; total; _ } = take w in
  accepted w id ~price ~left:total;
  id

let () =
  let w = create () in
  ladder w 100;
  for _ = 1 to 5 do ignore (answer w : int) done;
  measure "Five bids unchanged" (fun _ -> ladder w 100);
  assert (unsent w = 0);
  measure "Five bids move one tick" (fun i ->
      ladder w (100 + (i land 1));
      ignore (answer w : int));
  assert (unsent w = 0 && count w = 5 && best w Buy = 100);
  let w = create () in
  let replace () =
    want w Buy ~price:100 ~lots:1;
    update w ~limit:no_limit;
    answer w
  in
  let id = ref (replace ()) in
  measure "Fill and replace" (fun _ ->
      filled w !id ~price:100 ~lots:1;
      id := replace ());
  assert (unsent w = 0 && count w = 1 && bought w = 1_001_000)
