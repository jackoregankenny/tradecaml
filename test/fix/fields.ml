open Fix
open Check
open Peer
open Trace

let bad (m : M.t @ local) tag reason (f : M.t @ local -> _) =
  match f m with
  | exception M.Invalid {tag=t;reason=r} -> equal "tag" tag t; equal "reason" reason r
  | _ -> Printf.ksprintf failwith "tag %d accepted" tag

let read ((_,v) as version) accepted =
  let s = ready version accepted in
  let check body (f : M.t @ local -> unit) =
    let n = S.expected s in
    let raw = message v n "AE" body and seen = ref false in
    feed s raw (fun m ->
        seen := true;
        equal "seq" n (M.seq m);
        text "kind" "AE" (M.kind m);
        equal "sent" 0 (M.sent m);
        f m);
    assert (!seen && S.expected s = n+1 && S.unsent s = 0)
  in
  test "18, 19" (fun () ->
      let copy = ref "" in
      check [115,"A";128,"B";97,"N";55,"ABC";55,"DEF";54,"1";12,"Y"] (fun m ->
          assert (not (M.again m) && M.has m 115 && M.is m 115 "A" && M.is m 128 "B");
          assert (M.bool m 12 && not (M.bool m 97) && M.char m 54 = '1');
          copy := M.string m 55;
          assert (M.is m 55 "ABC" && not (M.is m 55 "AB") && not (M.is m 55 "ABCD"));
          assert (not (M.has m 42 || M.is m 42 ""));
          bad m 42 1 (fun m -> M.string m 42);
          bad m 42 1 (fun m -> M.int m 42);
          bad m 42 1 (fun m -> M.bool m 42);
          bad m 42 1 (fun m -> M.char m 42);
          bad m 42 1 (fun m -> M.time m 42);
          bad m 42 1 (fun m -> M.scaled m 42 ~places:0));
      check [97,"Y";55,"ZYX"] (fun m -> assert (M.again m));
      check dup (fun m -> assert (M.again m));
      text "copied" "ABC" !copy);
  test "formats" (fun () ->
      check [11,"-012";12,"YY";13,"X";14,"1e2";15,"-";16,"12.3.4";17," 1"] (fun m ->
          equal "integer" (-12) (M.int m 11);
          bad m 12 6 (fun m -> M.char m 12);
          bad m 13 6 (fun m -> M.bool m 13);
          bad m 14 6 (fun m -> M.int m 14);
          bad m 15 6 (fun m -> M.int m 15);
          bad m 16 6 (fun m -> M.scaled m 16 ~places:3);
          bad m 17 6 (fun m -> M.int m 17));
      List.iter (fun value ->
          check [11,value] (fun m ->
              bad m 11 5 (fun m -> M.int m 11);
              bad m 11 5 (fun m -> M.scaled m 11 ~places:0)))
        ["4611686018427387904";"-4611686018427387905";String.make 100 '9']);
  test "scaled" (fun () ->
      List.iter (fun (value,places,want) ->
          check [44,value] (fun m ->
              equal value want (M.scaled m 44 ~places);
              if places = 0 then equal value want (M.int m 44)))
        ["101.2500",2,10125; "-0.01",2,-1; "-0",4,0; "1",18,1_000_000_000_000_000_000;
         string_of_int min_int,0,min_int; string_of_int max_int,0,max_int;
         "-4.61168601842738790400",18,min_int;"4.611686018427387903",18,max_int];
      List.iter (fun (value,places) ->
          check [44,value] (fun m -> bad m 44 5 (fun m -> M.scaled m 44 ~places)))
        ["0.00001",2;"-1.1",0;"5",18;"4.611686018427387904",18;"-4.611686018427387905",18];
      List.iter (fun places ->
          check [44,"1"] (fun m ->
              match M.scaled m 44 ~places with
              | exception Invalid_argument _ -> ()
              | _ -> failwith "places")) [-1;19]);
  test "time" (fun () ->
      let time value want = check [60,value] (fun m -> equal value want (M.time m 60)) in
      for i = 0 to 9 do
        let digits = String.sub "123456789" 0 i in
        let suffix = if i = 0 then "" else "." ^ digits in
        time ("19700101-00:00:00" ^ suffix) (int_of_string (digits ^ String.make (9-i) '0'))
      done;
      List.iter (fun (value,n) -> time value n)
        ["19691231-23:59:59.999999999",-1; "19691231-23:59:60",0;
         "19000301-00:00:00",-2_203_891_200_000_000_000;
         "20000229-00:00:00",951_782_400_000_000_000;
         "20161231-23:59:60.5",1_483_228_800_500_000_000];
      List.iter (fun value ->
          check [60,value] (fun m -> bad m 60 6 (fun m -> M.time m 60)))
        ["19000229-00:00:00";"21000229-00:00:00";"20230229-00:00:00";"20240431-00:00:00";
         "19700001-00:00:00";"19701301-00:00:00";"19700100-00:00:00";"19700101-24:00:00";
         "19700101-00:60:00";"19700101-00:00:61";"19700101-00:00:00.1234567890";
         "19700101-00:00:00.";"19700101T00:00:00";"19700101-00:00:0X";"x"]);
  test "sent" (fun () ->
      let n = S.expected s in
      let raw = encode v (header ~time:"19691231-23:59:59.999999999" n "D") in
      feed s raw (fun m -> equal "nanoseconds" (-1) (M.sent m));
      equal "count" (n+1) (S.expected s));
  test "group" (fun () ->
      let tags = [|279;269;453;448;447|] in
      let entries = [279,"0";269,"B";453,"2";448,"A";447,"X";448,"B";279,"1";269,"C"] in
      check ((268,"2") :: entries @ [55,"end"]) (fun m ->
          let got = ref [] in
          M.group m 268 ~tags (fun e ->
              assert (not (M.has e 55 || M.has e 268));
              let parties = ref [] in
              M.group e 453 ~tags:[|448;447|] (fun p ->
                  assert (not (M.has p 279));
                  parties := (M.string p 448,M.has p 447) :: !parties);
              got := (M.int e 279,M.char e 269,List.rev !parties) :: !got);
          assert (List.rev !got = [0,'B',["A",true;"B",false];1,'C',[]]));
      List.iter (fun body -> check body (fun m -> M.group m 268 ~tags unexpected))
        [[];[268,"0"]];
      List.iter (fun n -> check (number 268 n :: entries) (fun m ->
          bad m 268 16 (fun m -> M.group m 268 ~tags (fun _ -> ())))) [1;3]);
  test "binary fields" (fun () ->
      List.iter (fun (len,tag) ->
          let n = S.expected s in
          let fake = message v n "5" [58,"fake"] in
          let bytes = "\000\255=\001" ^ fake ^ "10=001\001tail" in
          let m = message v n "D" [number len (String.length bytes);tag,bytes;11,"safe"] in
          let count = ref 0 in
          feed ~chunk:1 s m (fun m ->
              incr count;
              text "data" bytes (M.string m tag);
              assert (M.is m tag bytes && M.is m 11 "safe"));
          equal "real deliveries" 1 !count) data);
  test "2 q, 2 r, 14" (fun () ->
      List.iter (fun reason ->
          let n = S.expected s in
          feed s (message v n "D" []) (fun _ -> raise (M.Invalid {tag=55;reason}));
          let r = one s in
          check_reject ~version:v r n reason;
          equal "tag" 55 (int r 371);
          equal "count" (n+1) (S.expected s)) (99 :: List.init 18 Fun.id))

let write ((version,_) as pair) accepted =
  let s = ready ~header:"50=TRADER\001" pair accepted in
  let send f = S.send s ~now:0 "D" f in
  let open Writer in
  test "writer" (fun () ->
      let bytes = "\001=\000\255" in
      let n = send (fun w ->
          int w 11 min_int; int w 38 max_int; char w 54 '2'; bool w 97 false;
          bool w 18 true; string w 55 "XYZ"; scaled w 44 10125 ~places:2;
          scaled w 31 min_int ~places:18; scaled w 32 max_int ~places:18;
          scaled w 33 12000 ~places:3; scaled w 36 (-1) ~places:4;
          scaled w 37 0 ~places:18; scaled w 39 1000 ~places:0;
          time w 60 (-1); time w 61 951_782_400_123_999_999;
          data w ~length:95 96 bytes) in
      let m = one s in
      assert (n = 2 && Peer.int m 34 = n && get m 50 = "TRADER");
      let body = List.filter (fun (t,_) -> not (List.mem t [35;34;49;56;50;52])) m in
      assert (body = [number 11 min_int;number 38 max_int;54,"2";97,"N";18,"Y";55,"XYZ";
                      44,"101.25";31,"-4.611686018427387904";32,"4.611686018427387903";
                      33,"12";36,"-0.0001";37,"0";39,"1000";60,"19691231-23:59:59.999";
                      61,"20000229-00:00:00.123";95,"4";96,bytes]));
  test "invalid writer" (fun () ->
      let reject f = invalid (fun () -> send f) in
      List.iter (fun tag ->
          reject (fun w -> int w tag 1);
          reject (fun w -> string w tag "x");
          reject (fun w -> char w tag '1');
          reject (fun w -> bool w tag false);
          reject (fun w -> time w tag 0);
          reject (fun w -> scaled w tag 1 ~places:2);
          reject (fun w -> data w ~length:tag 96 "x");
          reject (fun w -> data w ~length:95 tag "x");
          invalid (fun () -> create ~header:(fields [tag,"x"]) version))
        [min_int;-1;0;8;9;10;34;35;43;49;52;56;122];
      reject (fun w -> string w 11 "");
      reject (fun w -> string w 11 "a\001b");
      reject (fun w -> char w 11 '\001');
      reject (fun w -> data w ~length:95 96 "");
      reject (fun w -> data w ~length:95 97 "x");
      reject (fun w -> data w ~length:5001 5002 "x");
      List.iter (fun places -> reject (fun w -> scaled w 44 1 ~places)) [-1;19];
      List.iter (fun kind -> invalid (fun () -> S.send s ~now:0 kind (fun _ -> ())))
        ["0";"1";"2";"3";"4";"5";"A"];
      (match send (fun w -> int w 11 7; raise Exit) with
       | exception Exit -> ()
       | _ -> failwith "send swallowed exception");
      assert (S.unsent s = 0 && S.next s = 3);
      equal "number" 3 (send (fun w -> int w 11 8));
      equal "no leftovers" 8 (Peer.int (one s) 11))
