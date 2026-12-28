(* Orders over FIX 4.4. [Working] decides what to send and [Fix.Session] gets it
   there. What is left to write is this: which field means what, and which of our
   messages each answer is about. *)
open Fix
open Working

(* Prices go out with two decimals, and a tick is 0.25. *)
let places = 2
let tick = 25

type answer = Accepted of { price : int; left : int } | Rejected

(* A message of ours. Each has a ClOrdID (11) of its own, counting from 1. One about
   an order that is already there names the one it follows (41), here [after]. *)
type request = { order : int; after : int; mutable answer : answer option }

type desk = {
  orders : Working.t;
  mutable last : int;  (* ClOrdID *)
  requests : (int, request) Hashtbl.t;  (* By ClOrdID, *)
  numbers : (int, int) Hashtbl.t;  (* and that by MsgSeqNum. *)
  waiting : (int, request Queue.t) Hashtbl.t;  (* By order, oldest first. *)
  latest : (int, int) Hashtbl.t;  (* The last ClOrdID of each order. *)
  mutable lost : int list;  (* Orders the exchange missed something about, *)
  mutable asked : int list;  (* and those we have asked it about. *)
  fills : (string, unit) Hashtbl.t;  (* By ExecID (17). Keep it with the position. *)
  mutable stopped : bool;  (* Until a person has looked. *)
}

let desk () =
  { orders = Working.create (); last = 0; requests = Hashtbl.create 64;
    numbers = Hashtbl.create 64; waiting = Hashtbl.create 64; latest = Hashtbl.create 64;
    lost = []; asked = []; fills = Hashtbl.create 64; stopped = false }

let find table (m @ local) tag =
  match Hashtbl.find_opt table (Message.int m tag) with
  | Some x -> x
  | None -> raise (Message.Invalid { tag; reason = 5 })

(* The last ClOrdID of an order that wasn't turned down. *)
let current d id =
  let rec go number =
    match Hashtbl.find d.requests number with
    | { answer = Some Rejected; after; _ } when after > 0 -> go after
    | _ -> number
  in
  go (Hashtbl.find d.latest id)

let instrument (w @ local) id ~now =
  Writer.string w 55 "ESZ6";
  Writer.char w 54 (match side id with Buy -> '1' | Sell -> '2');
  Writer.time w 60 now

(* Nothing goes out while we don't know how an order stands. Once we do, call
   [Working.update] again before [send]. *)
let sure d = d.lost = [] && d.asked = [] && not d.stopped

let send d s ~now =
  while Session.state s = Ready && sure d && unsent d.orders > 0 do
    let #{ id; action; price; total; _ } = take d.orders in
    d.last <- d.last + 1;
    let number = d.last in
    let after = if action = New then 0 else current d id in
    let kind = match action with New -> "D" | Reduce | Move -> "G" | Cancel -> "F" in
    let seq = Session.send s ~now kind (fun w ->
      Writer.int w 11 number;
      if after > 0 then Writer.int w 41 after;
      instrument w id ~now;
      match action with
      | Cancel -> Writer.int w 38 (traded d.orders id + left d.orders id)
      | New | Reduce | Move ->
          Writer.int w 38 total; Writer.char w 40 '2';
          Writer.scaled w 44 (price * tick) ~places)
    in
    let request = { order = id; after; answer = None } in
    if action = New then Hashtbl.replace d.waiting id (Queue.create ());
    Queue.add request (Hashtbl.find d.waiting id);
    Hashtbl.replace d.requests number request;
    Hashtbl.replace d.numbers seq number;
    Hashtbl.replace d.latest id number
  done

(* A broker may turn down a second change before it has answered the first.
   [Working] wants the answers in the order we asked, so hold that one back. *)
let answer d request a =
  request.answer <- Some a;
  let waiting = Hashtbl.find d.waiting request.order in
  let rec pass_on () =
    match Queue.peek_opt waiting with
    | Some { answer = Some a; order; _ } ->
        ignore (Queue.pop waiting : request);
        (match a with
         | Accepted { price; left } -> accepted d.orders order ~price ~left
         | Rejected -> rejected d.orders order);
        pass_on ()
    | Some { answer = None; _ } | None -> ()
  in
  pass_on ()

(* A price, in ticks. *)
let ticks (m @ local) tag = Message.scaled m tag ~places / tick

let without id = List.filter (fun other -> other <> id)

(* What became of the last request about an order that we know of. If the exchange
   never had it, the order is as it was before, so ask about the request before that,
   until there is none without an answer. *)
let on_status d r (m @ local) =
  match Message.char m 39 with
  | '8' ->
      d.asked <- without r.order d.asked;
      answer d r Rejected;
      if not (Queue.is_empty (Hashtbl.find d.waiting r.order)) then d.lost <- r.order :: d.lost
  | 'A' | 'E' | '6' -> d.asked <- without r.order d.asked  (* The answer is yet to come. *)
  | _ ->
      let price = ticks m 44 and left = Message.int m 151 in
      d.asked <- without r.order d.asked;
      Queue.clear (Hashtbl.find d.waiting r.order);
      found d.orders r.order ~price ~left

let on_message d (m @ local) =
  match Message.kind m with
  | "8" ->
      let r = find d.requests m 11 in
      (match Message.char m 150 with
       | '0' | '5' -> answer d r (Accepted { price = ticks m 44; left = Message.int m 151 })
       | '4' when r.answer = None -> answer d r (Accepted { price = ticks m 44; left = 0 })
       | '3' | '4' | 'C' -> closed d.orders r.order
       | '8' -> answer d r Rejected
       | 'F' ->
           let id = Message.string m 17 and price = ticks m 31 and lots = Message.int m 32 in
           if not (Hashtbl.mem d.fills id) then begin
             Hashtbl.replace d.fills id ();
             filled d.orders r.order ~price ~lots
           end
       | 'G' | 'H' -> d.stopped <- true  (* A trade was corrected, or cancelled. *)
       | 'I' -> on_status d r m
       | _ -> ())
  | "9" -> answer d (find d.requests m 11) Rejected
  | "3" -> answer d (Hashtbl.find d.requests (find d.numbers m 45)) Rejected
  | _ -> ()

(* An order is never sent twice: by now the price may be wrong. Nor is a question,
   which [ask] puts again. *)
let resend d (m @ local) =
  let id = (Hashtbl.find d.requests (Message.int m 11)).order in
  d.asked <- without id d.asked;
  d.lost <- id :: without id d.lost;
  false

(* Ask what became of those instead, with an OrderStatusRequest (H). *)
let ask d s ~now =
  if Session.state s = Ready then begin
    List.iter (fun id ->
      ignore (Session.send s ~now "H" (fun w ->
        Writer.int w 11 (current d id); instrument w id ~now) : int);
      d.asked <- id :: d.asked) d.lost;
    d.lost <- []
  end

(* The other side, joined by strings instead of a socket. *)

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
  let trade id c (w @ local) =
    Writer.string w 17 id; Writer.char w 150 c;
    Writer.scaled w 31 (400 * tick) ~places; Writer.int w 32 4
  in
  connect ();

  (* A bid for ten at 100.00, of which four trade. We hear so twice. *)
  want d.orders Buy ~price:400 ~lots:10; update d.orders ~limit:50;
  send d s ~now; to_exchange ();
  assert (!got = ["D", 1, 0]);
  report "8" 1 (status '0' ~left:10);
  report "8" 1 (trade "E1" 'F');
  report "8" 1 (trade "E1" 'F');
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

  (* The exchange cancels the trade. That takes a person. *)
  report "8" 1 (trade "E2" 'H');
  to_desk ();
  update d.orders ~limit:50; send d s ~now; to_exchange ();
  assert (!got = [] && position d.orders = 4)
