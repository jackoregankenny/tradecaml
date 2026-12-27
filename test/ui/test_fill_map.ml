module M = Ui.Fill_map
module H = Hindsight

let equal a b = Float.abs (a -. b) < 1e-8 || (Float.is_nan a && Float.is_nan b)
let invalid f = match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let day seed =
  let rng = Random.State.make [| seed |] in
  let draw n = Random.State.int rng n in
  let h = H.create () and b = Lob.create ~orders:2 () in
  let t = M.create ~horizon:1. h and count = 80 in
  let depth = Array.make_matrix 2 11 0 in
  let times = Array.make count 0. and bids = Array.make count min_int and asks = Array.make count max_int in
  let index n time =
    let i = ref (-1) in
    for j = 0 to n - 1 do if times.(j) <= time then i := j done;
    !i
  in
  let mid i =
    if bids.(i) = min_int || asks.(i) = max_int then nan else 0.5 *. float (bids.(i) + asks.(i))
  in
  let move n side price f =
    let target = times.(f) +. M.horizon t in
    if target > times.(n - 1) then nan else
    let x = mid (index n target) -. float price in
    match side with H.Buy -> x | Sell -> -.x
  in
  let check_map n start stop =
    let columns = 21 and rows = 15 in
    let grid mode =
      let dst = Array.make (columns * rows + 1) 789 in
      M.raster t ~mode ~start ~stop ~low:(-7) ~columns ~rows ~dst;
      assert (dst.(columns * rows) = 789);
      dst
    in
    let outcome = grid Outcome and wait = grid Wait in
    for x = 0 to columns - 1 do
      let time = start +. (float x +. 0.5) *. ((stop -. start) /. float columns) in
      let i = index n time in
      assert (M.at t time = i);
      for y = 0 to rows - 1 do
        let price = y - 7 and k = y * columns + x in
        let blank () = assert (outcome.(k) = M.blank && wait.(k) = M.blank) in
        if i < 0 || time > times.(n - 1) || Float.is_nan (mid i) then blank ()
        else begin
          let side = if float price <= mid i then H.Buy else Sell in
          let f = H.fill h ~at:i ~side ~price and p = M.probe t ~time ~price () in
          assert (p.side = side && p.price = price && p.placed = time);
          if f = H.never then (assert (p.result = Never); blank ())
          else begin
            let delta = move n side price f and seconds = times.(f) -. time in
            assert (outcome.(k) = (if Float.is_nan delta then M.pending else int_of_float (2. *. delta)));
            assert (wait.(k) = int_of_float (10. *. seconds));
            match p.result with
            | Filled a -> assert (a.time = times.(f) && a.wait = seconds && equal a.markout delta)
            | _ -> assert false
          end
        end
      done
    done
  in
  let check_stats n start stop side =
    let patience = float (draw 25) /. 8. and dst = Array.init 5 (fun _ -> M.stats ()) in
    M.by_distance t ~start ~stop ~side ~patience ~dst;
    Array.iteri (fun d s ->
        let total = ref 0. and fills = ref 0. and waits = ref 0. and marks = ref 0. and moves = ref 0. in
        for i = 0 to n - 2 do
          let a = Float.max start times.(i) and b = Float.min stop times.(i + 1) in
          let p = match side with H.Buy -> bids.(i) | Sell -> asks.(i) in
          if a < b && p <> min_int && p <> max_int then begin
            total := !total +. (b -. a);
            let price = if side = Buy then p - d else p + d in
            let f = H.fill h ~at:i ~side ~price in
            if f <> H.never then begin
              let lo = times.(f) -. b and hi = Float.min patience (times.(f) -. a) in
              if hi > lo then begin
                let w = hi -. lo and delta = move n side price f in
                fills := !fills +. w;
                waits := !waits +. (hi *. hi -. lo *. lo) /. 2.;
                if Float.is_finite delta then (marks := !marks +. w; moves := !moves +. w *. delta)
              end
            end
          end
        done;
        assert (equal (M.share s) (!fills /. !total));
        assert (equal (M.mean_wait s) (!waits /. !fills));
        assert (equal (M.mean_markout s) (!moves /. !marks))) dst
  in
  check_map 0 (-1.) 1.;
  for i = 0 to count - 1 do
    let id = H.begin_event h in
    Lob.clear_trades b;
    if i > 0 && draw 6 = 0 then ignore (Lob.cancel b ~id:(draw i))
    else begin
      let side = if draw 2 = 0 then Lob.Buy else Sell and price = draw 11 - 5 in
      let buy = side = Buy in
      ignore (Lob.limit b ~side ~id ~price ~qty:(1 + draw 9) ~tif:Day);
      for j = 0 to Lob.trades b - 1 do
        H.executed h ~side:(if buy then Sell else Buy) ~price:(Lob.trade_price b j) ~born:(Lob.trade_maker b j) ~lots:(Lob.trade_qty b j)
      done;
      if Lob.resting b id > 0 then H.rested h ~side:(if buy then Buy else Sell) ~price ~lots:(Lob.resting b id)
    end;
    Array.iteri (fun i levels ->
        Array.iteri (fun j old ->
            let price = j - 5 in
            let lots = Lob.depth b (if i = 0 then Buy else Sell) price in
            H.resized h ~side:(if i = 0 then Buy else Sell) ~price ~by:(lots - old);
            levels.(j) <- lots) levels) depth;
    let bid = Lob.best_bid b and ask = Lob.best_ask b in
    let time = if i = 0 then 0. else times.(i - 1) +. float (draw 5) /. 4. in
    times.(i) <- time; bids.(i) <- bid; asks.(i) <- ask;
    H.touch h ~bid ~ask;
    M.append t ~time ~bid ~ask;
    assert (M.time t i = time && M.bid t i = bid && M.ask t i = ask && equal (M.mid t i) (mid i));
    if draw 7 = 0 then M.set_horizon t (float (draw 9) /. 4.);
    let start = time *. 0.25 -. 0.5 and stop = time +. 0.5 -. float (draw 5) *. time /. 16. in
    check_map (i + 1) start stop;
    check_stats (i + 1) start stop Buy;
    check_stats (i + 1) start stop Sell
  done

let edges () =
  let h = H.create () in
  let t = M.create ~horizon:0. h and dst = [| 99 |] in
  let add time = M.append t ~time ~bid:(min_int + 1) ~ask:(max_int - 1) in
  let grid low = M.raster t ~start:0. ~stop:2. ~columns:1 ~low ~rows:1 ~mode:Outcome ~dst in
  invalid (fun () -> add 0.);
  ignore (H.begin_event h);
  invalid (fun () -> add 0.);
  H.touch h ~bid:(min_int + 1) ~ask:(max_int - 1);
  invalid (fun () -> grid 1);
  invalid (fun () -> M.create ~horizon:0. h);
  invalid (fun () -> M.append t ~time:0. ~bid:2 ~ask:2);
  List.iter (fun x ->
      invalid (fun () -> add x);
      invalid (fun () -> M.at t x)) [nan; infinity; neg_infinity];
  add 0.;
  List.iter (fun x -> invalid (fun () -> M.set_horizon t x)) [-1.; nan; infinity];
  assert (M.horizon t = 0.);
  assert ((M.probe t ~time:0. ~price:(max_int - 1) ~side:Buy ()).result = Marketable);
  invalid (fun () -> M.probe t ~time:1. ~price:0 ());
  invalid (fun () -> M.time t 1);
  invalid (fun () -> M.mid t (-1));
  invalid (fun () -> M.by_distance t ~start:0. ~stop:1. ~side:Sell ~patience:nan ~dst:[||]);
  invalid (fun () -> grid min_int);
  invalid (fun () -> grid max_int);
  invalid (fun () -> M.raster t ~start:0. ~stop:2. ~columns:max_int ~low:0 ~rows:2 ~mode:Wait ~dst);
  assert (dst.(0) = 99);
  ignore (H.begin_event h);
  H.crossed h ~price:(min_int + 1);
  H.touch h ~bid:200 ~ask:201;
  invalid (fun () -> add (-1.));
  M.append t ~time:5000. ~bid:200 ~ask:201;
  grid (-1);
  assert (dst.(0) = 126);
  M.raster t ~start:0. ~stop:2. ~columns:1 ~low:(-1) ~rows:1 ~mode:Wait ~dst;
  assert (dst.(0) = 36000);
  let stats = Array.init 2 (fun _ -> M.stats ()) in
  M.by_distance t ~start:0. ~stop:10. ~side:Buy ~patience:5. ~dst:stats;
  assert (M.share stats.(0) = 0. && Float.is_nan (M.share stats.(1)))

(* A bid held for a second and hit at its end, by the Unix clock: 100 ns of
   patience is far below the spacing of floats up there. *)
let epoch () =
  let h = H.create () in
  let t = M.create ~horizon:0. h and start = 1.7e9 in
  ignore (H.begin_event h : int);
  H.rested h ~side:Buy ~price:100 ~lots:1;
  H.resized h ~side:Buy ~price:100 ~by:1;
  H.resized h ~side:Buy ~price:98 ~by:1;
  H.resized h ~side:Sell ~price:102 ~by:1;
  H.touch h ~bid:100 ~ask:102;
  M.append t ~time:start ~bid:100 ~ask:102;
  ignore (H.begin_event h : int);
  invalid (fun () -> M.probe t ~time:start ~price:100 ());
  H.crossed h ~price:99;
  H.resized h ~side:Buy ~price:100 ~by:(-1);
  H.touch h ~bid:98 ~ask:102;
  assert (M.length t = 1 && M.at t start = 0 && M.mid t 0 = 101.);
  invalid (fun () -> M.probe t ~time:start ~price:100 ());
  M.append t ~time:(start +. 1.) ~bid:98 ~ask:102;
  let s = [| M.stats () |] in
  M.by_distance t ~start ~stop:(start +. 1.) ~side:Buy ~patience:1e-7 ~dst:s;
  assert (Float.abs (M.share s.(0) -. 1e-7) < 1e-15 && Float.abs (M.mean_wait s.(0) -. 5e-8) < 1e-15);
  (* A window far shorter than the wait, all of it just patient enough. *)
  let h = H.create () in
  let t = M.create ~horizon:0. h in
  List.iter (fun (time, bid) ->
      ignore (H.begin_event h : int);
      if time > 0. then H.crossed h ~price:99;
      H.touch h ~bid ~ask:102;
      M.append t ~time ~bid ~ask:102) [ 0., 100; 32768., 98 ];
  M.by_distance t ~start:0. ~stop:1e-12 ~side:Buy ~patience:32768. ~dst:s;
  assert (M.share s.(0) = 1. && M.mean_wait s.(0) = 32768.);
  (* The first placement patient enough is u, far below the spacing of floats
     at the fill. *)
  let u = 2. ** -38. in
  List.iter (fun (a, b, want) ->
      M.by_distance t ~start:(a *. u) ~stop:(b *. u) ~side:Buy ~patience:(32768. -. u) ~dst:s;
      assert (M.share s.(0) = want)) [ 0.5, 0.75, 0.; 0.25, 1.25, 0.25; 0.5, 1.5, 0.5; 1., 2., 1. ]

let () =
  edges ();
  epoch ();
  for seed = 0 to 59 do day seed done
