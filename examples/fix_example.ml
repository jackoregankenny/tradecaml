(* What [fix_orders.ml] does when things go wrong, with both sides joined by strings
   instead of a socket. *)
open Fix
open Working
open Fix_orders

let now = 1_790_000_000_000_000_000

let output s =
  let bytes = Buffer.create 256 in
  while Session.unsent s > 0 do
    Session.flush s (fun b off n -> Buffer.add_subbytes bytes b off n; n)
  done;
  Buffer.contents bytes

let input s bytes f =
  if bytes <> "" then
    Session.receive s ~now (fun b off _ ->
      Bytes.blit_string bytes 0 b off (String.length bytes); String.length bytes) f

let () =
  let d = desk () in
  let s = Session.create Fix44 ~sender:"DESK" ~target:"EXCH" ~resend:(fun m -> resend d m) in
  let exchange = Session.create Fix44 ~sender:"EXCH" ~target:"DESK" ~resend:(fun _ -> true) in
  let got = ref [] in  (* The kind, 11 and 41 of each message, last first. *)
  let to_exchange () =
    got := [];
    input exchange (output s) (fun m ->
      let after = if Message.has m 41 then Message.int m 41 else 0 in
      got := (Message.kind m, Message.int m 11, after) :: !got)
  in
  let to_desk () = input s (output exchange) (fun m -> on_message d m); ask d s ~now in
  let connect () =
    Session.connected s ~now; Session.accepted exchange ~now;
    to_exchange (); to_desk (); to_exchange (); to_desk ()
  in
  let report kind number fields =
    ignore (Session.send exchange ~now kind (fun w -> Writer.int w 11 number; fields w) : int)
  in
  let status c ~left (w @ local) =
    Writer.char w 150 c; Writer.scaled w 44 (400 * tick) ~places; Writer.int w 151 left
  in
  let unknown (w @ local) = Writer.char w 150 'I'; Writer.char w 39 '8' in
  let trade id c ~lots (w @ local) =
    Writer.string w 17 id; Writer.char w 150 c;
    Writer.scaled w 31 (400 * tick) ~places; Writer.int w 32 lots
  in
  connect ();

  (* A bid for ten at 100.00, of which four trade. We hear so twice. *)
  want d.orders Buy ~price:400 ~lots:10; update d.orders ~limit:50;
  send d s ~now; to_exchange ();
  assert (!got = ["D", 1, 0]);
  report "8" 1 (status '0' ~left:10);
  report "8" 1 (trade "E1" 'F' ~lots:4);
  report "8" 1 (trade "E1" 'F' ~lots:4);
  to_desk ();
  assert (position d.orders = 4 && could_buy d.orders = 6);

  (* Two changes. The second is turned down first, which has to wait. *)
  want d.orders Buy ~price:400 ~lots:3; update d.orders ~limit:50; send d s ~now;
  update d.orders ~limit:50; send d s ~now; to_exchange ();
  assert (!got = ["F", 3, 2; "G", 2, 1]);
  report "9" 3 (fun w -> Writer.char w 434 '1');
  to_desk ();
  assert (could_buy d.orders = 6);
  report "8" 2 (status '5' ~left:3);
  to_desk ();
  assert (could_buy d.orders = 3 && wanted d.orders Buy = 3);

  (* So the next one follows the first change, not the second. *)
  want d.orders Buy ~price:400 ~lots:2; update d.orders ~limit:50; send d s ~now;
  to_exchange ();
  assert (!got = ["G", 4, 2]);
  report "8" 4 (status '5' ~left:2);
  to_desk ();

  (* The connection goes with two changes and an offer on their way. *)
  want d.orders Buy ~price:400 ~lots:1; update d.orders ~limit:50; send d s ~now;
  want d.orders Sell ~price:410 ~lots:5; update d.orders ~limit:50; send d s ~now;
  Session.disconnected s; Session.disconnected exchange;
  connect ();
  assert (List.sort compare !got = ["H", 6, 0; "H", 7, 0]);
  assert (could_buy d.orders = 2 && could_sell d.orders = 5);

  (* It never had the last change or the offer. So we ask about the first change, and
     it never had that. The bid is as it was. *)
  report "8" 6 unknown; report "8" 7 unknown;
  to_desk (); to_exchange ();
  assert (!got = ["H", 5, 0] && not (sure d));
  assert (could_buy d.orders = 2 && could_sell d.orders = 0);
  report "8" 5 unknown;
  to_desk ();
  assert (sure d && could_buy d.orders = 2 && wanted d.orders Buy = 2);
  want d.orders Buy ~price:400 ~lots:3; update d.orders ~limit:50; send d s ~now;
  to_exchange ();
  assert (!got = ["D", 8, 0] && could_buy d.orders = 3);

  (* This one trades before it is accepted, and while the connection is down. What
     they say of it counts a trade that we only hear of afterwards. *)
  report "8" 8 (trade "E2" 'F' ~lots:1);
  to_desk ();
  assert (position d.orders = 5 && could_buy d.orders = 2);
  want d.orders Buy ~price:400 ~lots:5; update d.orders ~limit:50; send d s ~now;
  Session.disconnected s; Session.disconnected exchange;
  connect ();
  assert (!got = ["H", 9, 0]);
  report "8" 9 (fun w -> status 'I' ~left:1 w; Writer.char w 39 '1'; Writer.int w 14 2);
  to_desk ();
  assert (could_buy d.orders = 5);
  report "8" 9 (trade "E3" 'F' ~lots:2);
  to_desk ();
  assert (position d.orders = 7 && could_buy d.orders = 3);

  (* The exchange cancels a trade, without saying which order it was. That takes a
     person. *)
  ignore (Session.send exchange ~now "8" (fun w ->
    Writer.char w 150 'H'; Writer.string w 17 "E4"; Writer.string w 19 "E1") : int);
  to_desk ();
  update d.orders ~limit:50; send d s ~now; to_exchange ();
  assert (d.stopped && !got = [])
