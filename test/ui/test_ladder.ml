open Md
open Micro
open Ui

let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false

let limits () =
  let d = Depth.create ~max_span:8 () and traded = At_price.create () in
  let t = Ladder.create ~rows:5 ~group:4 ~traded d in
  let set = Depth.set d and own = Ladder.set_own t in
  set ~side:Bid ~price:(-1) ~size:max_int;
  set ~side:Bid ~price:(-4) ~size:3;
  set ~side:Ask ~price:(-2) ~size:4;
  set ~side:Ask ~price:0 ~size:max_int;
  own ~side:Ask ~price:(-1) ~size:1;
  own ~side:Ask ~price:(-3) ~size:max_int;
  At_price.add traded ~side:Buy ~price:(-2) ~size:max_int;
  At_price.add traded ~side:Buy ~price:(-1) ~size:1;
  assert (Ladder.bid t 3 = 0 && Ladder.bought t 3 = 0 && Ladder.own_ask t 3 = 0);
  Ladder.sync t;
  assert (Ladder.price t 3 = -4 && Ladder.row_of t (-1) = 3 && Ladder.row_of t (-4) = 3);
  assert (Ladder.ask t 3 = 4 && Ladder.bid t 3 = max_int && Ladder.ask_cum t 2 = max_int);
  assert (Ladder.max_size t = max_int && Ladder.bought t 3 = max_int && Ladder.own_ask t 3 = max_int);
  let before = Ladder.version_of t 3 in
  set ~side:Bid ~price:(-4) ~size:0;
  set ~side:Ask ~price:(-2) ~size:11;
  set ~side:Ask ~price:(-2) ~size:4;
  Ladder.set_rows t 1;
  Ladder.set_rows t 5;
  Ladder.sync t;
  assert (Ladder.version_of t 3 = before && Ladder.max_size t = max_int);
  let p = max_int lsr 2 in
  Ladder.set_centre t (Follow { margin = 1 });
  Depth.clear d;
  set ~side:Bid ~price:(-p) ~size:7;
  Ladder.sync t;
  assert (Ladder.row_of t (-p) = 2 && Ladder.max_size t = 7);
  set ~side:Bid ~price:p ~size:1;
  Ladder.sync t;
  assert (Ladder.row_of t p = 2 && Ladder.bid t 2 = 1 && Ladder.max_size t = 1);
  set ~side:Ask ~price:(-p) ~size:3;
  Ladder.sync t;
  assert (Ladder.price t 2 = 0 && Ladder.max_size t = 0);
  Ladder.scroll t max_int;
  Ladder.sync t;
  assert (Ladder.price t 2 = (max_int lsr 1) / 4 * 4);
  Ladder.scroll t min_int;
  Ladder.sync t;
  assert (Ladder.price t 2 = -((max_int lsr 1) / 4 * 4));
  assert (Ladder.row_of t min_int = -1 && Ladder.row_of t max_int = -1);
  assert (invalid (fun () -> Ladder.set_group t max_int));
  assert (invalid (fun () -> Ladder.set_rows t max_int));
  assert (invalid (fun () -> Ladder.set_rows t 0));
  assert (invalid (fun () -> Ladder.set_group t (-1)));
  assert (invalid (fun () -> Ladder.set_centre t (Follow { margin = -1 })));
  assert (invalid (fun () -> own ~side:Bid ~price:0 ~size:(-1)));
  assert (invalid (fun () -> Ladder.price t (-1)) && invalid (fun () -> Ladder.bid t 5));
  assert (Ladder.group t = 4 && Ladder.rows t = 5)

let follow () =
  let d = Depth.create () in
  let bid price size = Depth.set d ~side:Bid ~price ~size in
  bid 100 8;
  let t = Ladder.create ~rows:7 d in
  Ladder.set_centre t (Follow { margin = 1 });
  bid 102 2;
  Ladder.sync t;
  assert (Ladder.price t 3 = 100);
  bid 103 3;
  Ladder.sync t;
  assert (Ladder.price t 3 = 103);
  Ladder.scroll t (-4);
  Ladder.sync t;
  assert (Ladder.price t 3 = 99 && Ladder.bid_cum t 6 = 10);
  bid 103 12;
  let v = Ladder.version_of t 6 in
  Ladder.sync t;
  assert (Ladder.version_of t 6 = v && Ladder.bid_cum t 6 = 10);
  Ladder.set_centre t (Follow { margin = 0 });
  Ladder.sync t;
  assert (Ladder.price t 3 = 103);
  Depth.clear d;
  Ladder.sync t;
  assert (Ladder.price t 3 = 103 && Ladder.max_size t = 0)

(* Small signed prices allow a dense reference book. Each frame we find
   the best prices by scanning it, then sum each displayed interval from
   scratch, including the complete cumulative intervals. *)
let radius = 50
let make () = Array.make (2 * radius + 1) 0
let low p g = int_of_float (Float.floor (float p /. float g)) * g

let sum a lo hi =
  let s = ref 0 in
  for p = Int.max lo (-radius) to Int.min hi radius do
    s := !s + a.(p + radius)
  done;
  !s

let observe t r =
  Ladder.[| price t r; bid t r; ask t r; bid_cum t r; ask_cum t r;
            bought t r; sold t r; own_bid t r; own_ask t r |]

let same a b = Array.for_all2 Int.equal a b

let random seed =
  (* Same stream on both targets without linking Random's runtime dependencies. *)
  let state = ref seed in
  let pick n =
    state := (!state * 1_664_525 + 1_013_904_223) land 0x7fff_ffff;
    (!state lsr 8) mod n
  in
  let d = Depth.create () and traded = At_price.create () in
  let t = Ladder.create ~rows:11 ~traded d in
  let bids = make () and asks = make () and buys = make () and sells = make () in
  let mine = make () and theirs = make () in
  let n = ref 11 and g = ref 1 and mid = ref 0 and margin = ref (-1) in
  let reset a = Array.fill a 0 (Array.length a) 0 in
  let price r = !mid + (!n / 2 - r) * !g in
  let bottom () = price (!n - 1) and top () = price 0 + !g - 1 in
  let centre ~force =
    let b = ref min_int and a = ref max_int in
    for p = -radius to radius do
      if bids.(p + radius) > 0 then b := p;
      if asks.(p + radius) > 0 then a := Int.min !a p
    done;
    let near p = p < bottom () + !margin * !g || p > top () - !margin * !g in
    if force || (!margin >= 0 && ((!b <> min_int && near !b) || (!a <> max_int && near !a))) then
      match !b <> min_int, !a <> max_int with
      | false, false -> ()
      | true, false -> mid := low !b !g
      | false, true -> mid := low !a !g
      | true, true -> mid := low (low (!a + !b) 2 / 2) !g
  in
  let depth () =
    let i = pick (Array.length bids) and size = pick 9 and bid = pick 2 = 0 in
    Depth.set d ~side:(if bid then Bid else Ask) ~price:(i - radius) ~size;
    (if bid then bids else asks).(i) <- size
  in
  let trade () =
    let i = pick (Array.length buys) and size = pick 10 in
    let side = match pick 3 with 0 -> Trades.Buy | 1 -> Sell | _ -> Unknown in
    At_price.add traded ~side ~price:(i - radius) ~size;
    match side with Buy -> buys.(i) <- buys.(i) + size | Sell -> sells.(i) <- sells.(i) + size | Unknown -> ()
  in
  let step () =
    match pick 24 with
    | 0 -> n := 1 + pick 24; Ladder.set_rows t !n
    | 1 -> g := 1 + pick 10; mid := low !mid !g; Ladder.set_group t !g
    | 2 -> let k = pick 21 - 10 in mid := !mid + k * !g; margin := -1; Ladder.scroll t k
    | 3 -> margin := pick 6; Ladder.set_centre t (Follow { margin = !margin })
    | 4 -> margin := -1; Ladder.set_centre t Manual
    | 5 -> centre ~force:true; Ladder.recentre t
    | 6 -> reset buys; reset sells; At_price.clear traded
    | 7 -> reset bids; reset asks; Depth.clear d
    | 8 | 9 | 10 ->
      let i = pick (Array.length mine) and size = pick 5 and bid = pick 2 = 0 in
      Ladder.set_own t ~side:(if bid then Bid else Ask) ~price:(i - radius) ~size;
      (if bid then mine else theirs).(i) <- size
    | 11 -> for _ = 1 to 80 do depth (); trade () done
    | 12 | 13 | 14 | 15 -> trade ()
    | _ -> depth ()
  in
  for _ = 1 to 3000 do
    let prev = Array.init !n (observe t) and versions = Array.init !n (Ladder.version_of t) in
    for _ = 1 to 1 + pick 3 do step () done;
    centre ~force:false;
    Ladder.sync t;
    assert (Ladder.rows t = !n && Ladder.group t = !g);
    assert ((match Ladder.centre t with Manual -> -1 | Follow { margin } -> margin) = !margin);
    let largest = ref 0 in
    for r = 0 to !n - 1 do
      let l = price r and h = price r + !g - 1 in
      let row a = sum a l h in
      let want = [| l; row bids; row asks; sum bids l (top ()); sum asks (bottom ()) h;
                    row buys; row sells; row mine; row theirs |] in
      assert (same (observe t r) want);
      largest := Int.max !largest (Int.max want.(1) want.(2));
      for p = l to h do assert (Ladder.row_of t p = r) done;
      if r < Array.length prev then
        assert ((Ladder.version_of t r = versions.(r)) = same prev.(r) want)
    done;
    assert (Ladder.max_size t = !largest);
    assert (Ladder.row_of t (bottom () - 1) = -1 && Ladder.row_of t (top () + 1) = -1);
    let stable = Array.init !n (Ladder.version_of t) in
    Ladder.sync t;
    Array.iteri (fun r v -> assert (Ladder.version_of t r = v)) stable
  done

let () =
  limits ();
  follow ();
  List.iter random [3; 7; 91];
  print_endline "ladder: all checks passed"
