open Blind

let day =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 0 to 2 do
    ignore (Hindsight.begin_event h : int);
    Hindsight.touch h ~bid:no_bid ~ask:no_ask;
    Recorder.see r ~time ()
  done;
  finish r

let () =
  let inactive =
    strategy ~start:(fun () -> ()) (fun () _ ->
        #{ bid = no_ask; bid_size = 1; ask = no_bid; ask_size = 1 })
  in
  assert ((run day ~delay:0 ~post_only:false inactive).sent = 0);
  (* The old order can still trade when the new one is sent. Neither
     order alone overflows, and no money has changed hands. *)
  let over =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        let bid_size = match Past.event p with 0 -> max_int | 1 -> 0 | _ -> 1 in
        #{ bid = 0; bid_size; ask = no_ask; ask_size = 0 })
  in
  assert ((run day ~delay:0 ~post_only:false over).sent = 3);
  match run day ~delay:2 ~post_only:false over with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "Blind: outstanding lots overflowed"

(* The bid sent at event 0 takes one lot just after 1. Its move to 3
   arrives after 2, by which time the slot holds a new bid for 1. *)
let () =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 0 to 2 do
    ignore (Hindsight.begin_event h : int);
    if time = 0 then Hindsight.resized h ~side:Sell ~price:2 ~by:2;
    Hindsight.touch h ~bid:no_bid ~ask:2;
    Recorder.see r ~time ()
  done;
  let buyer =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.event p = 2 && Past.can_buy p ~limit:max_int <> max_int - 1 then
          failwith "one lot already bought";
        let bid = match Past.event p with 0 -> 2 | 1 -> 3 | _ -> 1 in
        #{ bid; bid_size = 1; ask = no_ask; ask_size = 0 })
  in
  let result = run (finish r) ~delay:1 ~post_only:false buyer in
  assert (result.sent = 3 && result.taken = 1 && result.cash = -2)

(* With no limit there is always room, short or with a bid working. *)
let () =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 0 to 2 do
    ignore (Hindsight.begin_event h : int);
    if time = 0 then Hindsight.resized h ~side:Buy ~price:1 ~by:5;
    Hindsight.touch h ~bid:1 ~ask:no_ask;
    Recorder.see r ~time ()
  done;
  let seller =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        let buy = Past.can_buy p ~limit:max_int and sell = Past.can_sell p ~limit:max_int in
        if buy <> max_int || sell <> max_int + Past.position p then failwith "no limit";
        #{ bid = 0; bid_size = 7; ask = 1; ask_size = (if Past.event p = 0 then 2 else 0) })
  in
  assert (Result.position (run (finish r) ~delay:0 ~post_only:false seller) = -2)
