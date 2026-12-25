open Stats.Latency

let rejects f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let check h bits limit samples =
  let sorted = Array.of_list samples in
  Array.sort Int.compare sorted;
  let n = Array.length sorted in
  assert (count h = n);
  assert (overflow h = List.length (List.filter (fun v -> v > limit) samples));
  assert (min h = (if n = 0 then None else Some sorted.(0)));
  assert (max h = (if n = 0 then None else Some sorted.(n - 1)));
  let avg = Colstore.Float_u.to_float (mean h) in
  if n = 0 then assert (Float.is_nan avg)
  else begin
    let expected = Array.fold_left (fun s v -> s +. float_of_int v) 0. sorted /. float_of_int n in
    assert (abs_float (expected -. avg) <= 1e-13 *. expected)
  end;
  let next = ref 0 and prev = ref (-1) in
  iter h ~f:(fun ~lo ~hi ~count ->
    assert (lo > !prev && hi >= lo && hi <= limit && count > 0);
    for _ = 1 to count do
      let x = sorted.(!next) in
      assert (lo <= x && x <= hi && hi - lo <= lo lsr bits);
      incr next
    done;
    prev := hi);
  assert (!next = n - overflow h);
  let sample q =
    let rank = Int.max 1 (int_of_float (ceil (q *. float_of_int n))) in
    match quantile h q with
    | Empty -> assert (n = 0)
    | Overflow -> assert (sorted.(rank - 1) > limit)
    | Value lo ->
      let x = sorted.(rank - 1) in
      assert (x <= limit && lo <= x && x - lo <= x lsr bits)
  in
  List.iter sample [0.; 0.5; 0.9; 0.99; 1.];
  for k = 1 to n do sample ((float_of_int k -. 0.5) /. float_of_int n) done

let () =
  let rng = Random.State.make [|32|] in
  let rand n = Random.State.int rng n in
  List.iter (fun (bits, limit) ->
    let make () = create ~bits ~limit in
    let h = make () and xs = ref [] in
    let sample () = match rand 5 with
      | 0 -> max_int | 1 -> 0 | 2 -> limit | 3 -> (1 lsl rand (Sys.int_size - 1)) - rand 2
      | _ -> rand 100_000
    in
    check h bits limit [];
    for _ = 1 to 200 do
      (match rand 12 with
       | 0 -> clear h; xs := []
       | 1 ->
         let other = make () in
         for _ = 1 to rand 10 do let v = sample () in record other v; xs := v :: !xs done;
         merge ~dst:h other
       | 2 ->
         let v = rand 200 and interval = 1 + rand 50 in
         record_corrected h ~interval v;
         xs := v :: !xs;
         for i = 1 to (v / interval) - 1 do xs := (v - i * interval) :: !xs done
       | _ -> let v = sample () in record h v; xs := v :: !xs);
      check h bits limit !xs
    done) [1, 0; 3, 65537; 5, max_int; 8, 99999];
  let h = create ~bits:4 ~limit:100 in
  record_corrected h ~interval:10 100;
  rejects (fun () -> record h min_int);
  rejects (fun () -> record_corrected h ~interval:0 10);
  rejects (fun () -> record_corrected h ~interval:1 max_int);
  rejects (fun () -> merge ~dst:h (create ~bits:3 ~limit:100));
  rejects (fun () -> merge ~dst:h (create ~bits:4 ~limit:101));
  List.iter (fun q -> rejects (fun () -> quantile h q)) [nan; -0.1; 1.1; infinity];
  check h 4 100 (List.init 10 (fun i -> (i+1)*10));
  List.iter (fun bits -> rejects (fun () -> create ~bits ~limit:0)) [min_int; 0; 17; max_int];
  rejects (fun () -> create ~bits:1 ~limit:(-1));
  let h = create ~bits:6 ~limit:max_int in
  record h max_int;
  for _ = 1 to Sys.int_size - 2 do merge ~dst:h h done;
  rejects (fun () -> merge ~dst:h h);
  assert (count h = 1 lsl (Sys.int_size - 2));
  assert (Colstore.Float_u.to_float (mean h) = float_of_int max_int);
  match quantile h 1. with Value v -> assert (max_int - v <= max_int lsr 6) | _ -> assert false
