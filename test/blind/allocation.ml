open Blind

(* Every offer fills the oldest bid and triggers a new one at the back.
   The same price remains on display, all of it already had. *)
let day n =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 0 to n do
    ignore (Hindsight.begin_event h : int);
    if time > 0 then begin
      Hindsight.rested h ~side:Sell ~price:2 ~lots:1;
      Hindsight.resized h ~side:Sell ~price:2 ~by:1
    end;
    Hindsight.touch h ~bid:no_bid ~ask:(if time = 0 then no_ask else 2);
    Recorder.see r ~time ()
  done;
  finish r

let join =
  strategy ~start:(fun () -> ()) (fun () _ ->
      #{ bid = 2; bid_size = 2; ask = no_ask; ask_size = 0 })

let five =
  let open Pure in
  ladder ~start:(fun () -> ()) (fun () _ q ->
      for price = 2 downto -2 do Quotes.bid q ~price ~lots:2 done)

let measure strategy levels n =
  let day = day n and log = Log.create () in
  let play () = run ~log day ~delay:0 ~post_only:false strategy in
  ignore (play () : Result.t);
  let before = Gc.allocated_bytes () in
  let result = play () in
  let words = (Gc.allocated_bytes () -. before) /. float (Sys.word_size / 8) in
  assert (result.bought = n && result.taken = 0 && result.sent = n + levels && Log.length log = n);
  Printf.printf "Blind: %d prices, %d passive fills and top-ups, %.0f words with a warm log\n%!" levels n words;
  words

let check strategy levels =
  let short = measure strategy levels 100 in
  let long = measure strategy levels 100_000 in
  assert (long <= short +. 16.)

let () = check join 1; check five 5
