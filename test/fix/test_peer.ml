open Peer
open Model

(* Calculated separately with Python len(body) and sum(prefix + body) % 256,
   on bytes with SOH separators. *)
let examples = [
  "8=FIX.4.2|9=64|35=A|49=DESK|56=VENUE|34=1|52=20241202-09:00:00.000|98=0|108=30|10=142|";
  "8=FIX.4.4|9=121|35=D|34=72|49=TRADER|56=XNAS|52=20241202-09:30:01.023|11=A91|55=MSFT|54=1|60=20241202-09:30:01.022|38=500|40=2|44=417.25|10=230|";
  "8=FIX.4.4|9=139|35=8|49=XNAS|56=TRADER|34=83|52=20241202-09:30:01.039|37=991|11=A91|17=201|150=F|39=2|55=MSFT|54=1|38=500|32=500|31=417|151=0|14=500|6=417|10=189|";
  "8=FIXT.1.1|9=74|35=A|49=XEUR|56=MM|34=1|52=20241202-08:00:00.004|98=0|108=10|141=Y|1137=9|10=132|";
  "8=FIX.4.2|9=57|35=2|49=VENUE|56=DESK|34=9|52=20241202-09:01:47|7=6|16=0|10=062|";
  "8=FIXT.1.1|9=62|35=0|49=MM|56=XEUR|34=101|52=20241202-08:09:25.123|112=TEST-5|10=208|"
]

let () =
  let s = String.concat "" (List.map wire examples) in
  let ms = decode s in
  List.iter2 (fun (v,m) line -> Trace.text "wire" line (show (encode v m))) ms examples;
  let v = "FIX.4.4" in
  let m = header 2 "D" @ [number 95 (String.length s);96,s;11,"end"] in
  assert (decode (encode v m) = [v,m]);
  List.iter (fun bad ->
      match decode bad with
      | exception Failure _ -> ()
      | _ -> failwith "peer accepted damage")
    [change s 20; frame ~length:1 v (fields m)];
  let t = start v false in
  step t (incoming 1 "A" (logon v 30));
  List.iter (step t) [Send 1; Send 3; Send 2; incoming 5 "2" (request 1 0)];
  assert (List.map (fun m -> get m 35, int m 34) t.output =
          ["4",1; "D",2; "4",3; "D",4; "2",5]);
  assert (t.asked = [2;3;4] && t.expected = 2 && next t = 6);
  step t (incoming 2 "4" (gap 6));
  step t (incoming 6 "8" dup);
  assert (t.expected = 7 && t.given = [header 6 "8" @ dup]);
  step t Logout;
  step t (incoming 7 "5" []);
  assert (t.state = Over && t.expected = 8 && t.output = [])

let () =
  for seed = 1 to 60 do
    Trace.run "plain" seed (fun draw log ->
        let rec run t steps =
          if steps > 0 then
            if t.state = Over then run (start t.version (draw 2 = 0)) steps
            else begin
              let a = choose t draw in
              let raw = input t a in
              log (show raw);
              (match a with Receive m -> assert (decode raw = [t.version,m]) | _ -> ());
              let before = t.expected in
              step t a;
              assert (t.expected >= before);
              List.iter (fun m ->
                  assert (decode (encode t.version m) = [t.version,m]);
                  assert (int m 34 < next t)) t.output;
              run t (steps-1)
            end
        in
        run (start "FIXT.1.1" true) 150)
  done
