open Md
open Micro

let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false

let () =
  let v = At_price.create () in
  let add price side size = At_price.add v ~price ~size ~side in
  add min_int Buy max_int;
  add min_int Buy 1;
  add min_int Sell 2;
  add max_int Unknown (max_int - 1);
  add max_int Sell 4;
  assert (At_price.total v min_int = max_int && At_price.buy v min_int = max_int && At_price.sell v min_int = 2);
  assert (At_price.total v max_int = max_int && At_price.sell v max_int = 4 && At_price.buy v max_int = 0);
  assert (At_price.version v = 4);
  assert (invalid (fun () -> add 0 Unknown min_int));
  let since = At_price.version v in
  for i = 1 to 64 do add (-i) Sell 1 done;
  assert (At_price.changed_lo v ~since = -64 && At_price.changed_hi v ~since = -1);
  add 0 Buy 1;
  assert (At_price.changed_lo v ~since = min_int && At_price.changed_hi v ~since = max_int);
  assert (At_price.changed_hi v ~since:(since + 63) = 0);
  At_price.clear v;
  assert (At_price.changed_lo v ~since:(since + 65) = min_int && At_price.changed_hi v ~since:(since + 65) = max_int);
  assert (At_price.total v min_int = 0 && At_price.total v max_int = 0 && At_price.total v 0 = 0)

let () =
  let i = Instrument.make ~symbol:"X" ~tick:0.25 ~lot:2. () in
  let v = At_price.create () and tape = Trades.create () in
  let append price size side = Trades.append tape ~time:0. ~price ~size ~side in
  let update () = At_price.update v tape i in
  append (-0.375) 3. Buy;
  append (-0.5) 6. Unknown;
  update ();
  update ();
  assert (At_price.buy v (-2) = 2 && At_price.total v (-2) = 5);
  At_price.clear v;
  append (-0.5) 8. Sell;
  update ();
  assert (At_price.sell v (-2) = 4 && At_price.total v (-2) = 4);
  let before = At_price.version v in
  append 0. 4. Buy;
  append 0. (-0.1) Sell;
  assert (invalid update && At_price.version v = before && At_price.total v 0 = 0);
  List.iter (fun (price, size) ->
    let t = Trades.create () and a = At_price.create () in
    Trades.append t ~time:0. ~price:1. ~size:4. ~side:Sell;
    Trades.append t ~time:1. ~price ~size ~side:Buy;
    assert (invalid (fun () -> At_price.update a t i) && At_price.version a = 0))
    [nan, 1.; 1., infinity; 1e30, 0.; 1., 1e30]

(* History in front joins the session, unless a clear started a later one. *)
let () =
  let i = Instrument.make ~symbol:"X" ~tick:1. () in
  let tape = Trades.create () and v = At_price.create () in
  let append tape time size = Trades.append tape ~time ~price:7. ~size ~side:Buy in
  let older time size = let t = Trades.create () in append t time size; Trades.prepend tape t in
  let sees n = At_price.update v tape i; assert (At_price.buy v 7 = n && At_price.total v 7 = n) in
  append tape 10. 1.;
  sees 1;
  older 9. 2.;
  append tape 11. 4.;
  sees 7;
  At_price.clear v;
  sees 0;
  older 8. 8.;
  sees 0;
  append tape 12. 16.;
  sees 16

(* Recount a list of prints from scratch, including prices that collide
   within a page and prices very far apart. *)
let () =
  (* Same stream on both targets without linking Random's runtime dependencies. *)
  let state = ref 135 in
  let pick n =
    state := (!state * 1_664_525 + 1_013_904_223) land 0x7fff_ffff;
    (!state lsr 8) mod n
  in
  let prices = Array.init 100 (fun i -> if i < 40 then i - 20 else (i - 70) * 1_000_003) in
  let v = At_price.create () and prints = ref [] in
  for _ = 1 to 500 do
    let since = At_price.version v in
    let lo = ref max_int and hi = ref min_int in
    if pick 30 = 0 then begin
      At_price.clear v;
      prints := [];
      lo := min_int;
      hi := max_int
    end;
    for _ = 1 to pick 8 do
      let price = prices.(pick (Array.length prices)) and size = pick 100 in
      let side = match pick 3 with 0 -> Trades.Buy | 1 -> Sell | _ -> Unknown in
      At_price.add v ~price ~size ~side;
      prints := (price, size, side) :: !prints;
      if size > 0 then (lo := Int.min !lo price; hi := Int.max !hi price)
    done;
    assert (At_price.changed_lo v ~since = !lo && At_price.changed_hi v ~since = !hi);
    Array.iter (fun p ->
      let b = ref 0 and s = ref 0 and total = ref 0 in
      List.iter (fun (price, size, side) ->
        if price = p then begin
          total := !total + size;
          match side with Trades.Buy -> b := !b + size | Sell -> s := !s + size | Unknown -> ()
        end) !prints;
      assert (At_price.buy v p = !b && At_price.sell v p = !s && At_price.total v p = !total)) prices
  done;
  print_endline "at_price: all checks passed"
