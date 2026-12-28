open Fix
open Peer
open Trace
module S = Session
module M = Message

let versions = [S.Fix42,"FIX.4.2"; S.Fix44,"FIX.4.4"; S.Fixt "9","FIXT.1.1"]

let test label f =
  try f () with exn ->
    Printf.eprintf "FIX %s\n%!" label;
    raise exn

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let unexpected (m : M.t @ local) = failwith ("unexpected delivery " ^ M.to_string m)
let nothing _ _ _ = failwith "unexpected write"

let feed ?(now=0) ?(chunk=max_int) s bytes (f : M.t @ local -> unit) =
  let pos = ref 0 in
  while !pos < String.length bytes do
    let before = !pos in
    S.receive s ~now (fun buf off len ->
        equal "read called once" before !pos;
        let n = min chunk (min len (String.length bytes - !pos)) in
        Bytes.blit_string bytes !pos buf off n;
        pos := !pos + n;
        n) f;
    if !pos = before then failwith "read made no progress"
  done

let collect ?(chunk=max_int) (write : (bytes -> int -> int -> int) @ local -> unit) =
  let out = Buffer.create 128 in
  let rec take () =
    let called = ref false in
    write (fun b off len ->
        if !called || len <= 0 then failwith "bad write";
        called := true;
        let n = min chunk len in
        Buffer.add_subbytes out b off n;
        n);
    if !called then take ()
  in
  take ();
  Buffer.contents out

let drain ?chunk s =
  let n = S.unsent s in
  let bytes = collect ?chunk (S.flush s) in
  equal "unsent" n (String.length bytes);
  equal "drained" 0 (S.unsent s);
  bytes

let messages s = List.map snd (decode (drain s))
let one s =
  match messages s with
  | [m] -> m
  | ms -> Printf.ksprintf failwith "expected one message, got %d" (List.length ms)

let create ?heartbeat ?header ?logon ?(resend=fun (_ : M.t @ local) -> true) version =
  S.create ?heartbeat ?header ?logon version ~sender:"DESK" ~target:"VENUE" ~resend

let connect ?(reset=false) accepted s =
  if accepted then S.accepted ~reset s ~now:0 else S.connected ~reset s ~now:0

let ready ?heartbeat ?header ?resend (version,v) accepted =
  let s = create ?heartbeat ?header ?resend version in
  connect accepted s;
  feed s (message v 1 "A" (logon v (Option.value heartbeat ~default:30))) unexpected;
  assert (S.state s = Ready && S.expected s = 2 && S.next s = 2);
  let a = one s in
  text "logon" "A" (get a 35);
  s

let check_reject ?(version="") m seq reason =
  text "reject" "3" (get m 35);
  equal "ref" seq (int m 45);
  match List.assoc_opt 373 m with
  | Some got -> equal "reason" reason (decimal got)
  | None -> assert (String.starts_with ~prefix:"FIX.4.2" version && reason > 11)

let check_stop s m =
  assert (S.state s = Over && S.tick_at s = max_int);
  text "logout" "5" (get m 35);
  if get m 58 = "" || S.reason s = "" then failwith "missing reason"

(* FIX leaves header order, diagnostic text and some Reject fields open.
   Fill those holes, then re-encode and compare the entire stream. *)
let compare_message version wanted (v,got) =
  text "version" version v;
  let kind = get wanted 35 in
  let free = match kind with
    | "3" -> [58;371;372]
    | "5" -> [58]
    | _ -> []
  in
  let remaining = ref wanted and seen = ref [] in
  let take (tag,value) =
    if List.mem tag !seen then failwith "duplicate output tag";
    seen := tag :: !seen;
    match List.assoc_opt tag !remaining with
    | None when List.mem tag free -> tag,value
    | None -> Printf.ksprintf failwith "unexpected %d=%s" tag value
    | Some expected ->
        remaining := List.remove_assoc tag !remaining;
        tag, (if (tag = 58 || tag = 112) && expected = "*" then value else expected)
  in
  let m = List.map take got in
  if !remaining <> [] then failwith ("missing " ^ show (fields !remaining));
  let body = List.filter (fun (t,_) -> not (List.mem t [35;34;49;56;52;43;122])) in
  if kind = "A" || kind = "D" then assert (body wanted = body m);
  encode version m

type pair = {
  s : S.t;
  t : Model.t;
  asked : int list ref;
  rejects : (int, fields) Hashtbl.t;
}

let verify p given =
  let t = p.t and s = p.s in
  let state = match t.state with
    | Waiting -> S.Logging_on | Ready -> Ready | Leaving -> Logging_out | Over -> Over in
  if S.state s <> state then failwith ("state " ^ S.reason s);
  equal "expected" t.expected (S.expected s);
  equal "next" (Model.next t) (S.next s);
  if t.asked <> !(p.asked) then failwith "resend decisions";
  if t.given <> given then failwith "deliveries";
  let raw = drain s in
  let actual = decode raw in
  equal ("messages " ^ show raw) (List.length t.output) (List.length actual);
  let expected = String.concat "" (List.map2 (compare_message t.version) t.output actual) in
  text "output" expected raw;
  List.iter (fun (_,m) ->
      if get m 35 = "3" then begin
        let n = int m 34 in
        let body = List.filter (fun (t,_) -> not (List.mem t [43;52;122])) m in
        if yes m 43 then assert (body = Hashtbl.find p.rejects n)
        else Hashtbl.add p.rejects n body
      end) actual;
  if state = Over && List.exists (fun m -> List.mem (58,"*") m) t.output then
    check_stop s (snd (List.hd (List.rev actual)));
  List.map snd actual

let start ?(reset=false) (version,v) accepted =
  let asked = ref [] in
  let resend (m : M.t @ local) =
    asked := !asked @ [M.seq m];
    assert (M.kind m = "D" && not (M.again m));
    Model.keep (M.int m 11)
  in
  let s = create ~resend version in
  let p = {s; t = Model.start ~reset v accepted; asked; rejects=Hashtbl.create 4} in
  connect ~reset accepted s;
  ignore (verify p []);
  p

let step ?(chunk=max_int) p a =
  let raw = Model.input p.t a and now = p.t.now * second in
  let given = ref [] in
  p.asked := [];
  (match a with
   | Model.Send id ->
       let seq = S.send p.s ~now "D" (fun w -> Writer.int w 11 id) in
       equal "send" (Model.next p.t) seq
   | Tick seconds -> S.tick p.s ~now:(seconds * second)
   | Logout -> S.logout p.s ~now "done"
   | _ ->
       feed ~now ~chunk p.s raw (fun m ->
           text "delivered" (show raw) (M.to_string m);
           match decode raw with
           | [_,fields] ->
               equal "seq" (int fields 34) (M.seq m);
               text "kind" (get fields 35) (M.kind m);
               assert (M.again m = (yes fields 43 || yes fields 97));
               given := fields :: !given
           | _ -> failwith "delivered damage"));
  Model.step p.t a;
  verify p !given

let play p a = ignore (step p a)
let trial version accepted seed =
  Trace.run "peer" seed (fun draw log ->
      let fresh () =
        let reset = draw 4 = 0 in
        log (if reset then "connect reset" else "connect");
        start ~reset version accepted
      in
      let p = ref (fresh ()) in
      for _ = 1 to 180 do
        if !p.t.state = Over then p := fresh ();
        let t = !p.t in
        let a = Model.choose t draw in
        let line = match a with
          | Send id -> "send " ^ string_of_int id
          | Tick seconds -> "tick " ^ string_of_int seconds
          | Logout -> "logout"
          | _ -> show (Model.input t a)
        in
        log (Printf.sprintf "%d/%d %s" t.expected (Model.next t) line);
        ignore (step ~chunk:(1 + draw 100) !p a)
      done)
