open Peer
open Model
open Check
open Trace

let logging ((version,v) as pair) accepted =
  let hello ?(reset=false) n = incoming n "A" (logon ~reset v (if accepted then 7 else 30)) in
  let first label a = test label (fun () -> play (start pair accepted) a) in
  test (if accepted then "1S a" else "1B a, b") (fun () ->
      let s = create ~heartbeat:7 ~header:"50=ME\001" ~logon:(fun w ->
          Fix.Writer.string w 553 "user"; Fix.Writer.string w 554 "secret") version in
      connect accepted s;
      assert (S.state s = Logging_on);
      if accepted then begin
        equal "no greeting" 0 (S.unsent s);
        feed s (message v 1 "A" (logon v 9)) unexpected
      end;
      let a = one s in
      text "header" "ME" (get a 50);
      let body = List.filter (fun (t,_) -> not (List.mem t [35;34;49;56;50;52])) a in
      assert (body = logon v (if accepted then 9 else 7) @ [553,"user";554,"secret"]));
  first "1B c / 1S a" (hello 1);
  first "1B c / 1S a high" (hello 5);
  List.iter (fun tag ->
      first (if accepted then (if tag = 49 then "1S b" else "1S c") else "1B d")
        (Receive (replace (header 1 "A" @ logon v 30) tag "OTHER"))) [49;56];
  first (if accepted then "1S d" else "1B d")
    (Receive (header ~time:"19700101-00:02:01.000" 1 "A" @ logon v 30));
  first (if accepted then "1S e" else "1B e") (incoming 1 "D" []);
  if not accepted then test "1B e refusal" (fun () ->
      let p = start pair false in
      play p (incoming 1 "5" [58,"refused"]);
      text "reason" "refused" (S.reason p.s));
  List.iter (fun (tag, value, reason) ->
      if tag < 1137 || v = "FIXT.1.1" then test (Printf.sprintf "Logon with %d=%s" tag value) (fun () ->
          let s = create version in
          connect accepted s;
          ignore (drain s);
          let m = header 1 "A" @ logon v 30 in
          let m = if value = "" then List.remove_assoc tag m else replace m tag value in
          feed s (encode v m ^ message v 2 "D" []) unexpected;
          let r = one s in
          check_reject r 1 reason;
          equal "tag" tag (int r 371);
          assert (S.state s = Over && S.expected s = 1)))
    [98,"",1; 98,"1",5; 98,"N",6; 108,"",1; 108,"0",5; 108,"-5",5; 1137,"",1; 1137,"8",5];
  test "logout before their Logon" (fun () ->
      let s = create version in
      connect accepted s;
      S.logout s ~now:0 "stop";
      assert (S.state s = Over);
      let sent = List.map (fun m -> get m 35) (messages s) in
      assert (sent = if accepted then [] else ["A";"5"]);
      feed s (message v 1 "D" [] ^ message v 1 "A" (logon v 30)) unexpected;
      equal "expected" 1 (S.expected s));
  first "141 unsolicited" (hello ~reset:true 1);
  test "141 absent" (fun () ->
      play (start ~reset:true pair accepted) (hello 1);
      play (start ~reset:true pair accepted) (hello 3));
  test "141 both" (fun () ->
      let s = ready pair accepted in
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 77));
      ignore (collect (S.save s));
      S.disconnected s;
      connect ~reset:true accepted s;
      feed s (message v 1 "A" (logon ~reset:true v 30)) unexpected;
      assert (S.state s = Ready && S.expected s = 2 && S.next s = 2);
      let saved = collect (S.save s) in
      text "new journal" saved (drain s);
      (match decode saved with
       | [_,a] -> assert (int a 34 = 1 && get a 35 = "A" && yes a 141)
       | _ -> failwith "reset logon");
      feed s (message v 2 "2" (request 2 0)) unexpected;
      ignore (collect (S.save s));
      check_reject (one s) 2 5)

let rules ((_,v) as version) accepted =
  let case label f = test label (fun () ->
      let p = start version accepted in
      play p (incoming 1 "A" (logon v 30));
      f p)
  in
  let script label xs = case label (fun p -> List.iter (play p) xs) in
  let at = incoming 2 and order n = incoming n "D" [11,"12"] in
  script "Logon while Ready" [at "A" (logon v 30); incoming 3 "A" (dup @ logon v 30)];
  script "2 a" [order 2; order 3];
  script "2 b" [order 4; order 7; order 2; order 5; order 3; order 4; order 6];
  case "2 c" (fun p ->
      play p (at "4" (gap 7));
      let m = List.hd (step p (order 5)) in
      text "reason" "MsgSeqNum too low, expecting 7 but received 5" (get m 58));
  script "2 e" [order 2; at "D" dup; order 3];
  script "2 f" [at "D" [43,"Y";122,"19700101-00:00:01.000"]];
  script "2 g" [at "D" [43,"Y"];order 3];
  script "2 g gap fill" [at "4" [43,"Y";123,"Y";36,"5"];order 5];
  case "2 i" (fun p ->
      feed p.s (message "FIX.4.1" 2 "D" []) unexpected;
      check_stop p.s (one p.s));
  List.iter (fun tag -> script "2 k" [Receive (replace (header 2 "D") tag "OTHER")]) [49;56];
  List.iter (fun time ->
      script "2 o" [Receive (header ~time 2 "D")])
    ["19700101-00:02:00.000000001";"19691231-23:57:59.999999999"];
  script "2 o boundary" [Receive (header ~time:"19691231-23:58:00" 2 "D");
                         Receive (header ~time:"19700101-00:02:00" 3 "D")];
  List.iter (fun tag ->
      List.iter (fun value ->
          case ("missing or bad " ^ string_of_int tag) (fun p ->
              let m = header 2 "D" in
              let m = if value = "" then List.remove_assoc tag m else replace m tag value in
              feed p.s (encode v m) unexpected;
              if tag = 34 then check_stop p.s (one p.s)
              else begin
                let r = one p.s in
                check_reject r 2 (if value = "" then 1 else 6);
                equal "tag" 52 (int r 371);
                equal "counts" 3 (S.expected p.s)
              end)) ["";"broken"]) [34;52];
  script "14 d" [Bad_field ("11=",4)];
  List.iter (fun field -> script "bad tag" [Bad_field (field,0)])
    ["-1=x";"0=x";"x=1";"=y";"55"];
  List.iter (fun (length,data) -> script "data length"
      [Bad_field (wire ("95=" ^ length ^ "|96=" ^ data),6); order 3])
    ["900000","x";"5","xyz";"2","xyz";"0","x";"none","x";"99999999999999999999","x"];
  script "15" [Receive [35,"D";52,stamp;56,"DESK";34,"2";49,"VENUE";55,"ABC";11,"3"];
               Receive [35,"D";34,"3";49,"VENUE";56,"DESK";52,stamp;11,"4";55,"ABC"]];
  script "4 b" [at "1" [112,"x=123"]];
  script "5, 7" [at "0" [];incoming 3 "3" [45,"1";373,"5"]];
  script "8" [Send 3;Send 1;Send 6;Send 9;Send 2;at "1" [112,"hi"];
              incoming 3 "D" [43,"Y"];incoming 4 "2" (request 1 0);
              incoming 5 "2" (request 3 5);incoming 6 "2" (request 2 999)];
  List.iter (fun first -> script "8 bad range" [at "2" (request first 0)]) [0;2;500];
  script "20" [Send 1;incoming 3 "2" (request 1 0);order 2;incoming 3 "2" (dup @ request 1 0)];
  script "20 already waiting" [Send 1; order 4; incoming 5 "2" (request 1 0);
                               at "4" (gap 6);order 6];
  script "10 a" [incoming 4 "4" (gap 8)];
  script "10 b" [at "4" (gap 8);order 8];
  script "10 c" [incoming 1 "4" (gap 8)];
  script "10 d" [incoming 1 "4" [123,"Y";36,"8"]];
  script "10 e" [at "4" (gap 2);incoming 3 "4" (gap 1)];
  script "11 a" [incoming 9 "4" [36,"7"];order 7];
  script "11 b" [incoming 1 "4" [123,"N";36,"2"];order 2];
  script "11 c" [at "4" [36,"1"];order 2];
  script "123 not Y or N" [incoming 4 "4" [123,"X";36,"5"]; order 2; order 3;
                           incoming 4 "4" [123,"X";36,"9"]; order 5];
  List.iter (fun (kind,body) -> script ("43 duplicate " ^ kind) [at kind (dup @ body);order 3])
    ["A",logon v 30;"0",[];"1",[112,"X"];"2",request 1 0;"3",[45,"1"];
     "5",[]];
  script "43 duplicate 4" [at "4" (dup @ [123,"N";36,"9"]);order 9];
  case "12" (fun p ->
      play p Logout;
      S.logout p.s ~now:0 "again";
      play p (order 2);
      equal "deadline" (10 * second) (S.tick_at p.s);
      S.tick p.s ~now:(10 * second - 1);
      assert (S.state p.s = Logging_out);
      S.tick p.s ~now:(10 * second);
      assert (S.state p.s = Over && S.tick_at p.s = max_int);
      S.logout p.s ~now:(10 * second) "again";
      equal "no second logout" 0 (S.unsent p.s));
  script "13 a" [Logout;at "5" []];
  case "13 b" (fun p ->
      play p (at "5" [58,"closed"]);
      text "reason" "closed" (S.reason p.s));
  (* What came before their Logout still gets here. *)
  let high label first = case label (fun p ->
      List.iter (play p) first;
      play p (incoming 4 "5" [58,"closed"]);
      assert (S.state p.s = Logging_out);
      equal "deadline" (10 * second) (S.tick_at p.s);
      play p (Receive (header 2 "8" @ dup));
      play p (order 3);
      assert (S.state p.s = Logging_out);
      play p (incoming 4 "4" (gap 5));
      assert (S.state p.s = Over);
      text "reason" "closed" (S.reason p.s)) in
  high "13 a high" [Logout];
  high "13 b high" [];
  case "13 b high, unanswered" (fun p ->
      List.iter (play p) [incoming 4 "5" []; order 2; Tick 10];
      text "reason" "Logout timeout" (S.reason p.s))

let damage ((_,v) as version) accepted =
  let m = header 2 "D" @ [11,"lost"] in
  let body = fields m and good = message v 2 "D" [11,"safe"] in
  let raw = encode v m in
  let prefix = String.sub raw 0 (String.length raw - 7) in
  let broken label bad = test label (fun () ->
      let s = ready version accepted and count = ref 0 in
      feed ~chunk:13 s (bad ^ good) (fun m ->
          incr count;
          text "following order" "safe" (M.string m 11));
      equal "deliveries" 1 !count;
      assert (S.state s = Ready && S.expected s = 3 && S.unsent s = 0))
  in
  broken "3 b" (change raw (String.length raw - 2));
  broken "2 m" (frame ~length:3 v body);
  broken "2 m long" (frame ~length:900000 v body);
  broken "2 d" (seal (fields [9,"1";8,v] ^ body));
  broken "3 c" (seal (fields [8,v;34,"2";number 9 (String.length body)] ^ body));
  broken "2 t" (encode v ((49,"VENUE") :: List.remove_assoc 49 m));
  List.iter (fun tail -> broken "3 e" (prefix ^ wire tail))
    ["10=00|";"10=0000|";"10=abc|";"11=abc|";""];
  broken "3 e no separator" (String.sub raw 0 (String.length raw-1));
  broken "bad 9" (seal (fields [8,v;9,"999999999999999999999"] ^ body));
  let sized n =
    let size k = message v 2 "D" [11,String.make k 'x'] in
    let sample = size 999900 in
    size (999900 + n - String.length sample)
  in
  test "2 d gap" (fun () ->
      let s = ready version accepted in
      feed s (change raw 19 ^ message v 3 "D" [11,"later"]) unexpected;
      let rr = one s in
      assert (get rr 35 = "2" && int rr 7 = 2 && int rr 16 = 0);
      let ids = ref [] in
      feed s (message v 2 "D" (dup @ [11,"lost"]) ^ message v 3 "D" (dup @ [11,"later"]))
        (fun m -> assert (M.again m); ids := M.string m 11 :: !ids);
      assert (!ids = ["later";"lost"] && S.expected s = 4));
  test "2 t with data" (fun () ->
      (* Whichever byte is damaged, the fill inside is never taken for one. *)
      let inside = "x\001" ^ message v 2 "8" [17,"inside"] in
      let body = [number 95 (String.length inside); 96,inside] in
      let m = message v 2 "B" body in
      String.iteri (fun i _ -> List.iter (fun mask ->
          let bad = String.mapi (fun j c ->
              if i = j then Char.chr (Char.code c lxor mask) else c) m in
          let s = ready version accepted in
          feed ~chunk:50 s (bad ^ message v 3 "8" [17,"after"]) unexpected;
          check_stop s (one s);
          equal "expected" 2 (S.expected s)) [1;4;8;64]) m;
      (* It comes again on the next connection. *)
      let s = ready version accepted and got = ref 0 in
      feed s (change m 12) unexpected;
      S.disconnected s;
      connect accepted s;
      ignore (drain s);
      feed s (message v 3 "A" (logon v 30)) unexpected;
      let ask = List.hd (List.rev (messages s)) in
      assert (get ask 35 = "2" && int ask 7 = 2);
      feed s (message v 2 "B" (dup @ body)) (fun m -> assert (M.is m 96 inside); incr got);
      equal "again" 1 !got);
  test "2 m cut short in data" (fun () ->
      let s = ready version accepted in
      feed s (wire "8=FIX.4.4|9=90000|35=B|95=10000|96=x|" ^ good) unexpected;
      S.tick s ~now:(36 * second);
      S.tick s ~now:(72 * second);
      check_stop s (List.hd (List.rev (messages s)));
      equal "expected" 2 (S.expected s));
  test "a million bytes, then a message" (fun () ->
      let s = ready version accepted and got = ref 0 in
      feed s (String.make 999_998 'x' ^ "\001" ^ String.sub good 0 1) unexpected;
      feed s (String.sub good 1 (String.length good - 1)) (fun _ -> incr got);
      equal "deliveries" 1 !got);
  test "4 b, long" (fun () ->
      let s = ready version accepted in
      let ask n length = message v n "1" [112, String.make length 't'] in
      feed s (ask 2 500_000) unexpected;
      equal "answer" 500_000 (String.length (get (one s) 112));
      feed s (ask 3 500_001) unexpected;
      check_reject (one s) 3 5);
  test "million bytes" (fun () ->
      let s = ready version accepted in
      let long = sized 1_000_001 and limit = sized 1_000_000 in
      equal "limit" 1_000_000 (String.length limit);
      feed s long unexpected;
      equal "ignored" 2 (S.expected s);
      feed s limit (fun m -> assert (String.length (M.string m 11) > 999800));
      equal "accepted" 3 (S.expected s))

let timers ((_,v) as version) accepted =
  let at s n = S.tick s ~now:(n * second) in
  test "4 a, 6" (fun () ->
      let s = ready version accepted in
      equal "heartbeat" (30 * second) (S.tick_at s);
      S.tick s ~now:(30 * second - 1);
      equal "early" 0 (S.unsent s);
      at s 30;
      text "heartbeat" "0" (get (one s) 35);
      equal "probe" (36 * second) (S.tick_at s);
      at s 36;
      let m = one s in
      assert (get m 35 = "1" && get m 112 <> "");
      at s 66;
      ignore (drain s);
      equal "timeout" (72 * second) (S.tick_at s);
      S.tick s ~now:(72 * second - 1);
      assert (S.state s = Ready);
      at s 72;
      check_stop s (one s));
  test "6 answer" (fun () ->
      let s = ready ~heartbeat:5 version accepted in
      at s 5;
      ignore (one s);
      at s 6;
      let probe = one s in
      feed ~now:(7 * second) s (message v 2 "0" [112,get probe 112]) unexpected;
      at s 11;
      ignore (one s);
      at s 12;
      assert (S.state s = Ready && S.unsent s = 0));
  test "6 partial" (fun () ->
      let s = ready ~heartbeat:5 version accepted in
      at s 5;
      ignore (one s);
      (* Part of a message doesn't count, nor does a damaged one. *)
      feed ~now:(5 * second) s (change (message v 2 "D" []) 12 ^ "8=FIX") unexpected;
      at s 6;
      text "probe" "1" (get (one s) 35);
      feed ~now:(7 * second) s ".9" unexpected;
      at s 12;
      check_stop s (List.hd (List.rev (messages s))));
  test "2 b retry" (fun () ->
      let s = ready ~heartbeat:5 version accepted in
      let high n now = feed ~now:(now * second) s (message v n "D" []) unexpected in
      high 5 0;
      ignore (one s);
      feed ~now:(3 * second) s (message v 2 "D" []) (fun _ -> ());
      high 6 5;
      equal "made progress" 0 (S.unsent s);
      at s 5;
      ignore (drain s);
      high 7 8;
      let m = one s in
      assert (get m 35 = "2" && int m 7 = 3 && int m 16 = 0));
  test "8 original time" (fun () ->
      let saved = ref "" in
      let resend (m : M.t @ local) =
        text "original" !saved (M.to_string m);
        true
      in
      let s = ready ~resend version accepted in
      ignore (S.send s ~now:(3 * second) "D" (fun w -> Fix.Writer.int w 11 123));
      saved := show (drain s);
      List.iteri (fun i time ->
          feed ~now:((i+4) * second) s (message v (i+2) "2" (request 2 2)) unexpected;
          let m = one s in
          assert (yes m 43 && int m 34 = 2 && int m 11 = 123);
          text "original time" "19700101-00:00:03.000" (get m 122);
          text "resent time" time (get m 52))
        ["19700101-00:00:04.000";"19700101-00:00:05.000"]);
  test "clock put back" (fun () ->
      let hour = 3600 * second in
      let s = create (fst version) in
      if accepted then S.accepted s ~now:hour else S.connected s ~now:hour;
      let hello = encode v (header ~time:"19700101-01:00:00" 1 "A" @ logon v 30) in
      feed ~now:hour s hello unexpected;
      ignore (S.send s ~now:hour "D" (fun w -> Fix.Writer.int w 11 1));
      feed ~now:hour s (encode v (header ~time:"19700101-01:00:00" 3 "D")) unexpected;
      S.tick s ~now:(hour + 10 * second);
      ignore (drain s);
      (* Twenty seconds were left of each thirty. *)
      S.tick s ~now:0;
      equal "due" (20 * second) (S.tick_at s);
      S.tick s ~now:(20 * second);
      let ask = one s in
      assert (get ask 35 = "2" && int ask 7 = 2);
      feed s (message v 2 "D" []) (fun m -> equal "sent" 0 (M.sent m));
      feed s (message v 3 "2" (request 2 2)) unexpected;
      let order = one s in
      text "not after now" "19700101-00:00:00.000" (get order 122);
      text "now" "19700101-00:00:00.000" (get order 52);
      S.logout s ~now:hour "";
      S.tick s ~now:0;
      equal "logout due" (10 * second) (S.tick_at s))

let answers ((version,v) as pair) accepted =
  test "resend raises" (fun () ->
      let resend (m : M.t @ local) = M.int m 44 > 0 in
      let s = ready ~resend pair accepted in
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 1));
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 44 1));
      ignore (drain s);
      feed s (message v 2 "2" (request 1 0)) unexpected;
      match messages s with
      | [gap; order] ->
          assert (get gap 35 = "4" && int gap 34 = 1 && int gap 36 = 3);
          assert (get order 35 = "D" && int order 34 = 3 && yes order 43)
      | _ -> failwith "a gap, then the one with a price");
  let broken label (s : S.t) raw =
    test label (fun () ->
        (match feed s raw unexpected with
         | exception Exit -> ()
         | _ -> failwith "exception lost");
        assert (S.state s = Over && S.reason s <> "");
        S.receive s ~now:0 nothing unexpected;
        S.disconnected s)
  in
  let s = ready ~resend:(fun _ -> raise Exit) pair accepted in
  ignore (S.send s ~now:0 "D" (fun _ -> ()));
  broken "resend fails" s (message v 4 "2" (request 2 0));
  if accepted then begin
    let s = create ~logon:(fun _ -> raise Exit) version in
    connect true s;
    broken "logon fails" s (message v 1 "A" (logon v 30))
  end;
  test "a Reject isn't answered with another" (fun () ->
      let s = ready pair accepted and seen = ref 0 in
      feed s (message v 2 "3" [45,"1"]) (fun m -> incr seen; ignore (M.int m 373));
      assert (!seen = 1 && S.expected s = 3 && S.unsent s = 0));
  test "logout text" (fun () ->
      let s = ready pair accepted in
      invalid (fun () -> S.logout s ~now:0 "a\001b");
      assert (S.state s = Ready && S.unsent s = 0));
  test "kinds" (fun () ->
      let s = ready pair accepted in
      let give n kind =
        let got = ref "" in
        feed s (message v n kind []) (fun m -> got := M.kind m);
        !got
      in
      for i = 2 to 600 do
        let kind = Printf.sprintf "U%d" (i mod 299) in
        text "kind" kind (give i kind)
      done;
      let longest = String.make 32 'U' in
      text "longest" longest (give 601 longest);
      text "too long" "" (give 602 (longest ^ "U"));
      check_reject (one s) 602 11;
      invalid (fun () -> S.send s ~now:0 (longest ^ "U") (fun _ -> ())));
  test "nothing after Over" (fun () ->
      let s = ready pair accepted in
      feed s (message v 2 "5" [] ^ message v 3 "D" []) unexpected;
      for _ = 1 to 100 do feed s (String.make 8192 'x') unexpected done;
      assert (S.state s = Over && S.expected s = 3));
  test "restore, another header" (fun () ->
      let make header = create ~header version in
      let s = make "50=A\001" in
      connect accepted s;
      feed s (message v 1 "A" (logon v 30)) unexpected;
      let sent = collect (S.save s) in
      let again header = S.restore (make header) ~sent ~expected:2 in
      equal "kept" (String.length sent) (again "50=A\001");
      List.iter (fun header -> invalid (fun () -> again header))
        ["50=B\001"; "50=A\00157=B\001"; "50=" ^ String.make 200 'A' ^ "\001"])

let interface ((version,v) as pair) accepted =
  let fresh () = create version in
  test "create" (fun () ->
      List.iter (fun heartbeat -> invalid (fun () -> create ~heartbeat version)) [0;-1];
      List.iter (fun name ->
          let make sender target = S.create version ~sender ~target ~resend:(fun _ -> true) in
          invalid (fun () -> make name "V");
          invalid (fun () -> make "D" name)) ["";"A\001B"];
      List.iter (fun header -> invalid (fun () -> create ~header version))
        ["x=a\001";"55=\001";"50=a";"50=a\00156";"50=x\001\001"]);
  test "16" (fun () ->
      let s = fresh () in
      assert (S.state s = Off && S.next s = 1 && S.expected s = 1);
      assert (S.reason s = "" && S.tick_at s = max_int);
      S.logout s ~now:0 "bye"; S.disconnected s;
      S.flush s nothing;
      let blocked () = invalid (fun () -> S.send s ~now:0 "D" (fun _ -> ())) in
      blocked ();
      invalid (fun () -> S.receive s ~now:0 nothing unexpected);
      connect accepted s;
      blocked ();
      invalid (fun () -> S.connected s ~now:0);
      invalid (fun () -> S.accepted s ~now:0);
      feed s (message v 1 "A" (logon v 30)) unexpected;
      S.logout s ~now:0 "";
      blocked ();
      let logout = List.hd (List.rev (messages s)) in
      assert (get logout 35 = "5" && not (List.mem_assoc 58 logout));
      feed s (message v 2 "5" []) unexpected;
      blocked ();
      S.disconnected s;
      assert (S.state s = Off));
  test "receive callback" (fun () ->
      let s = ready pair accepted in
      let order n = message v n "D" [number 11 n] in
      let seen = ref [] in
      let act (m : M.t @ local) =
        seen := M.seq m :: !seen;
        invalid (fun () -> S.receive s ~now:0 nothing unexpected);
        invalid (fun () -> S.disconnected s);
        if M.seq m = 2 then raise Exit;
        if M.seq m = 3 then ignore (M.int m 44);
        let id = M.int m 11 in
        ignore (S.send s ~now:0 "8" (fun w -> Fix.Writer.int w 11 id))
      in
      (match feed s (order 2 ^ order 3 ^ order 4) act with
       | exception Exit -> ()
       | _ -> failwith "receive swallowed exception");
      assert (!seen = [2] && S.expected s = 3);
      S.receive s ~now:0 (fun _ _ _ -> failwith "read before the rest") act;
      assert (!seen = [4;3;2] && S.expected s = 5);
      feed s (order 5 ^ order 6) act;
      assert (!seen = [6;5;4;3;2]);
      (match feed s (order 7) (fun _ -> raise Exit) with
       | exception Exit -> S.receive s ~now:0 nothing unexpected
       | _ -> failwith "receive swallowed exception");
      let ms = messages s in
      check_reject (List.hd ms) 3 1;
      equal "missing" 44 (int (List.hd ms) 371);
      assert (List.map (fun m -> int m 11) (List.tl ms) = [4;5;6]));
  test "changes from inside" (fun () ->
      (* None of these may happen while the session is halfway through something. *)
      let calls (s : S.t) =
        List.iter invalid
          [(fun () -> ignore (S.send s ~now:(100 * second) "D" (fun _ -> ())));
           (fun () -> S.logout s ~now:0 "");
           (fun () -> S.connected s ~now:0); (fun () -> S.accepted s ~now:0);
           (fun () -> S.disconnected s); (fun () -> S.tick s ~now:0);
           (fun () -> S.receive s ~now:0 (fun _ _ _ -> 0) unexpected);
           (fun () -> S.flush s (fun _ _ n -> n)); (fun () -> S.save s (fun _ _ n -> n));
           (fun () -> ignore (S.restore s ~sent:"" ~expected:3))]
      in
      let self = ref None and count = ref 0 in
      let inside () = incr count; calls (Option.get !self) in
      let s = create version ~logon:(fun _ -> inside ()) ~resend:(fun _ -> inside (); true) in
      self := Some s;
      connect accepted s;
      feed s (message v 1 "A" (logon v 30)) unexpected;
      ignore (S.send s ~now:0 "D" (fun w -> inside (); Fix.Writer.int w 11 1) : int);
      S.save s (fun _ _ n -> inside (); n);
      let kinds = List.map (fun m -> get m 35) (messages s) in
      assert (kinds = ["A";"D"]);
      let request = message v 2 "2" (request 2 2) in
      let due = S.tick_at s in
      S.receive s ~now:0 (fun b off _ ->
          inside ();
          equal "due" due (S.tick_at s);
          Bytes.blit_string request 0 b off (String.length request);
          String.length request) unexpected;
      S.save s (fun _ _ n -> n);
      S.flush s (fun _ _ n -> inside (); n);
      equal "calls" 6 !count;
      assert (S.state s = Ready && S.next s = 3 && S.expected s = 3 && S.unsent s = 0));
  test "read and write" (fun () ->
      let s = ready pair accepted in
      let partial = message v 2 "D" [11,"XYZ"] in
      feed s (String.sub partial 0 12) unexpected;
      let due = S.tick_at s in
      let raises f = match f () with exception Exit -> () | _ -> failwith "expected Exit" in
      raises (fun () -> S.receive s ~now:(10 * second) (fun _ _ _ -> raise Exit) unexpected);
      assert (S.expected s = 2 && S.tick_at s = due);
      feed ~chunk:1 s (String.sub partial 12 (String.length partial-12))
        (fun m -> assert (M.is m 11 "XYZ"));
      equal "received" 3 (S.expected s);
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 123));
      let n = S.unsent s in
      raises (fun () -> S.flush s (fun _ _ _ -> raise Exit));
      S.flush s (fun _ _ _ -> 0);
      equal "unsent" n (S.unsent s);
      let bytes = drain ~chunk:3 s in
      assert (match decode bytes with [_,m] -> get m 11 = "123" | _ -> false);
      S.receive s ~now:0 (fun _ _ _ -> 0) unexpected;
      assert (S.state s = Off));
  test "save limits flush" (fun () ->
      let s = fresh () in
      connect accepted s;
      feed s (message v 1 "A" (logon v 30)) unexpected;
      let hello = collect (S.save s) in
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 123));
      text "only saved bytes" hello (collect (S.flush s));
      S.flush s nothing;
      let byte = ref "" in
      S.save s (fun b off _ -> byte := Bytes.sub_string b off 1; 1);
      let prefix = collect (S.flush s) in
      assert (prefix = "" || prefix = !byte);
      let rest = collect (S.save s) in
      text "prefix plus rest" (!byte ^ rest) (prefix ^ drain s));
  test "restore, then a crash" (fun () ->
      (* An answer that was saved is offered again, and nothing unsaved is sent. *)
      let s = fresh () in
      connect accepted s;
      feed s (message v 1 "A" (logon v 30)) unexpected;
      feed s (message v 2 "8" []) (fun _ ->
          ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 4) : int));
      let sent = collect (S.save s) and expected = S.expected s in
      let r = fresh () in
      ignore (S.restore r ~sent ~expected);
      connect accepted r;
      feed r (message v 3 "A" (logon v 30)) unexpected;
      S.flush r nothing;
      feed r (message v 4 "2" (request 2 0)) unexpected;
      ignore (collect (S.save r));
      match List.rev (messages r) with
      | gap :: order :: _ -> assert (get gap 35 = "4" && int order 11 = 4 && yes order 43)
      | _ -> failwith "the order, then a gap");
  test "save and restore" (fun () ->
      let s = fresh () in
      connect accepted s;
      feed s (message v 1 "A" (logon v 30)) unexpected;
      let hello = collect ~chunk:2 (S.save s) in
      text "logon saved" hello (drain ~chunk:3 s);
      ignore (S.send s ~now:0 "D" (fun w -> Fix.Writer.int w 11 4));
      S.flush s nothing;
      let n = S.unsent s in
      S.save s (fun _ _ _ -> 0);
      S.flush s nothing;
      equal "unsaved" n (S.unsaved s);
      let saved = collect ~chunk:1 (S.save s) in
      assert (String.length saved = n && S.unsaved s = 0);
      text "saved" saved (drain ~chunk:1 s);
      assert (collect (S.save s) = "");
      invalid (fun () -> S.restore s ~sent:"" ~expected:1);
      for i = 0 to String.length saved do
        let r = fresh () in
        let kept = S.restore r ~sent:(hello ^ String.sub saved 0 i) ~expected:7 in
        equal "kept" (String.length hello + if i = String.length saved then i else 0) kept;
        equal "restore" (if i = String.length saved then 3 else 2) (S.next r);
        assert (S.expected r = 7 && S.state r = Off && S.unsent r = 0)
      done;
      List.iter (fun sent -> invalid (fun () -> S.restore (fresh ()) ~sent ~expected:1))
        [change hello 18; hello ^ hello; saved; message v 1 "D" [11,"wrong sender"]];
      invalid (fun () -> S.restore (fresh ()) ~sent:"" ~expected:0))
