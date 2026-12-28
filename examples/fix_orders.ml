(* Orders over FIX 4.4, to copy and adapt. [Working] decides what to send and
   [Fix.Session] gets it there. What is left to write is this: which field means what,
   and which of our messages each answer is about.

   [fix_example.ml] goes through it step by step. [test/fix/test_orders.ml] tries it on
   an exchange that does everything at random. *)
open Fix
open Working

(* Prices go out with two decimals, and a tick is 0.25. *)
let places = 2
let tick = 25

type answer =
  | Accepted of { price : int; left : int }
  | Rejected
  | Filled  (* A new order that traded before they answered. *)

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
  mutable asked : int list;  (* and the ClOrdIDs we have asked it about. *)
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

let waiting d id = Hashtbl.find d.waiting id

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
    Queue.add request (waiting d id);
    Hashtbl.replace d.requests number request;
    Hashtbl.replace d.numbers seq number;
    Hashtbl.replace d.latest id number
  done

(* A broker may turn down a second change before it has answered the first.
   [Working] wants the answers in the order we asked, so hold that one back. *)
let answer d request a =
  request.answer <- Some a;
  let waiting = waiting d request.order in
  let rec pass_on () =
    match Queue.peek_opt waiting with
    | Some { answer = Some a; order; _ } ->
        ignore (Queue.pop waiting : request);
        (match a with
         | Accepted { price; left } -> accepted d.orders order ~price ~left
         | Rejected -> rejected d.orders order
         | Filled -> ());  (* [Working] took the fill for the answer. *)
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
  let id = r.order in
  match Message.char m 39 with
  | '8' ->
      answer d r Rejected;
      if not (Queue.is_empty (waiting d id)) then d.lost <- id :: d.lost
  | 'A' | 'E' | '6' -> ()  (* The answer is yet to come. *)
  | _ when not (live d.orders id) -> ()
  | _ ->
      (* They may have counted trades (14) that we have yet to hear of. Until we do,
         those lots can still trade as far as [Working] knows. *)
      let unheard = Message.int m 14 - traded d.orders id in
      let price = ticks m 44 and left = Message.int m 151 + Int.max 0 unheard in
      Queue.iter (fun r ->
        if r.answer = None then r.answer <- Some (Accepted { price; left })) (waiting d id);
      Queue.clear (waiting d id);
      found d.orders id ~price ~left

let on_fill d r (m @ local) =
  let id = Message.string m 17 and price = ticks m 31 and lots = Message.int m 32 in
  if not (Hashtbl.mem d.fills id) then begin
    Hashtbl.replace d.fills id ();
    filled d.orders r.order ~price ~lots;
    match Queue.peek_opt (waiting d r.order) with
    | Some ({ after = 0; answer = None; _ } as first) -> answer d first Filled
    | Some _ | None -> ()
  end

let on_report d (m @ local) =
  match Message.kind m with
  | "8" when Message.is m 150 "G" || Message.is m 150 "H" ->
      d.stopped <- true  (* A trade was corrected, or cancelled. *)
  | "8" ->
      let r = find d.requests m 11 in
      (match Message.char m 150 with
       | '0' | '5' -> answer d r (Accepted { price = ticks m 44; left = Message.int m 151 })
       | '4' when r.answer = None -> answer d r (Accepted { price = ticks m 44; left = 0 })
       | '3' | '4' | 'C' -> closed d.orders r.order
       | '8' -> answer d r Rejected
       | 'F' -> on_fill d r m
       | 'I' ->
           (* We may have asked twice, and acted on the first answer since. *)
           let number = Message.int m 11 in
           if List.mem number d.asked then begin
             on_status d r m;
             d.asked <- without number d.asked
           end
       | _ -> ())
  | "9" -> answer d (find d.requests m 11) Rejected
  | "3" -> answer d (Hashtbl.find d.requests (find d.numbers m 45)) Rejected
  | _ -> ()

(* If it is about nothing we know, or we can't read it, our numbers may be wrong. *)
let on_message d (m @ local) =
  try on_report d m with Message.Invalid _ as e -> d.stopped <- true; raise e

(* An order is never sent twice: by now the price may be wrong. Nor is a question,
   which [ask] puts again. *)
let resend d (m @ local) =
  let number = Message.int m 11 in
  let id = (Hashtbl.find d.requests number).order in
  d.asked <- without number d.asked;
  d.lost <- id :: without id d.lost;
  false

(* Ask what became of those instead, with an OrderStatusRequest (H). *)
let ask d s ~now =
  if Session.state s = Ready then begin
    List.iter (fun id ->
      let number = current d id in
      ignore (Session.send s ~now "H" (fun w ->
        Writer.int w 11 number; instrument w id ~now) : int);
      d.asked <- number :: d.asked) d.lost;
    d.lost <- []
  end
