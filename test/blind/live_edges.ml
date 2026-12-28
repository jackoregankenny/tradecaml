open Blind

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let () =
  let orders = Working.create () in
  let id = Working.place orders Buy ~price:10 ~lots:3 in
  let #{ Working.id = sent; _ } = Working.take orders in
  assert (sent = id);
  Working.filled orders id ~price:10 ~lots:3;
  let quote =
    let open Pure in
    ladder ~start:(fun () -> ()) (fun () p q ->
        if Past.position p <> 3 || Past.cash p <> -30 then failwith "starting position";
        Quotes.limit q (Past.seen p);
        Quotes.bid q ~price:10 ~lots:20;
        Quotes.ask q ~price:11 ~lots:20)
  in
  invalid (fun () -> Live.start quote orders ~limit:(-2));
  let live = Live.start quote orders ~limit:5 in
  Live.see live ~time:0 10;
  assert (Working.could_buy orders = 2 && Working.could_sell orders = 8);
  Live.see live ~time:0 4;
  assert (Working.wanted orders Buy = 1 && Working.wanted orders Sell = 7)

(* The limit given to [start] holds for a single quote, and for a ladder that
   never sets its own. Nothing asked for before it is left over. *)
let () =
  let quote = strategy ~start:(fun () -> ()) (fun () _ -> #{ bid = 9; bid_size = 20; ask = 10; ask_size = 20 }) in
  let layers = ladder ~start:(fun () -> ()) (fun () _ q ->
      Quotes.bid q ~price:9 ~lots:20;
      Quotes.ask q ~price:10 ~lots:20)
  in
  List.iter (fun strategy ->
      let orders = Working.create () in
      Working.want orders Buy ~price:8 ~lots:2;
      let live = Live.start strategy orders ~limit:5 in
      Live.see live ~time:0 0;
      assert (Working.wanted_at orders Buy ~price:9 = 5 && Working.could_buy orders = 5);
      assert (Working.could_sell orders = 5)) [quote; layers]

exception Stop

let () =
  let orders = Working.create () in
  let quote =
    let open Pure in
    ladder ~start:(fun () -> ref 0) (fun calls p q ->
        incr calls;
        match !calls with
        | 1 -> Quotes.bid q ~price:9 ~lots:3
        | 2 ->
            Quotes.limit q 0;
            Quotes.ask q ~price:10 ~lots:1;
            raise Stop
        | 3 ->
            if Past.ago p 1 <> 2 || Past.event p <> 2 then failwith "lost a step";
            Quotes.bid q ~price:9 ~lots:4
        | 4 -> Quotes.bid q ~price:10 ~lots:1; Quotes.ask q ~price:10 ~lots:1
        | _ -> Quotes.bid q ~price:9 ~lots:4)
  in
  let live = Live.start quote orders ~limit:Working.no_limit in
  Live.see live ~time:1 1;
  let #{ Working.id; _ } = Working.take orders in
  Working.accepted orders id ~price:9 ~left:3;
  (match Live.see live ~time:2 2 with exception Stop -> () | () -> failwith "lost exception");
  assert (Working.unsent orders = 0 && Working.left orders id = 3);
  invalid (fun () -> Live.see live ~time:1 0);
  Live.see live ~time:2 3;
  assert (Working.unsent orders = 1 && Working.wanted orders Sell = 0);
  let #{ Working.action; side; price; total; _ } = Working.take orders in
  assert (action = New && side = Buy && price = 9 && total = 1);
  invalid (fun () -> Live.see live ~time:3 4);
  assert (Working.unsent orders = 0);
  Live.see live ~time:4 5;
  assert (Working.unsent orders = 0 && Working.wanted orders Buy = 4)
