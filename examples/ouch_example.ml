(* Nasdaq OUCH 5.0, sections 2 and 3. One port, visible day orders, no
   optional fields or broken trades. A lot is one share and a tick is $0.0001. *)
open Working

let put b i n = Bytes.set_int32_be b i (Int32.of_int n)
let number b i = Int32.to_int (Bytes.get_int32_be b i)
let put_price b i p = Bytes.set_int64_be b i (Int64.of_int p)
let get_price b i = Int64.to_int (Bytes.get_int64_be b i)
let alpha b i s = Bytes.blit_string s 0 b i (String.length s)

type order = {
  book : t; id : int;
  mutable last : int; mutable aiq : int; mutable sent : int; mutable answered : int;
}
type stock = { symbol : string; w : t; orders : (int, order) Hashtbl.t }

let stock symbol =
  if String.length symbol > 8 then invalid_arg "Long symbol";
  { symbol; w = create (); orders = Hashtbl.create 16 }

(* UserRefNum starts at one. Remember which number to go back to if
   Nasdaq turns down a replace, even with another already on its way. *)
let register port o =
  Dynarray.add_last port (o, o.last, o.sent);
  o.last <- Dynarray.length port;
  o.last

let send port { symbol; w; orders } =
  let #{ id; action; side; price; total } = take w in
  let slot = slot w id in
  if action = New then
    Hashtbl.replace orders slot { book = w; id; last = 0; aiq = 0; sent = 0; answered = 0 };
  let o = Hashtbl.find orders slot in
  o.sent <- o.sent + 1;
  match action with
  | New ->
      let n = register port o and b = Bytes.make 47 ' ' in
      Bytes.set b 0 'O';
      put b 1 n;
      Bytes.set b 5 (if side = Buy then 'B' else 'S');
      put b 6 total;
      alpha b 10 symbol;
      put_price b 18 price;
      alpha b 26 ("0YPNN" ^ string_of_int n);
      Bytes.set_uint16_be b 45 0;
      b
  | Move ->
      let b = Bytes.make 40 ' ' in
      Bytes.set b 0 'U';
      put b 1 o.last;
      let n = register port o in
      put b 5 n;
      put b 9 (total + o.aiq);
      put_price b 13 price;
      alpha b 21 ("0YN" ^ string_of_int n);
      Bytes.set_uint16_be b 38 0;
      b
  | Reduce | Cancel ->
      let b = Bytes.create 9 in
      Bytes.set b 0 'X';
      put b 1 o.last;
      put b 5 (if action = Cancel then 0 else total);
      b

(* One complete reply, in sequence. Only a user cancel answers an X. *)
let receive port b =
  let kind = Bytes.get b 0 in
  let n = number b (if kind = 'U' then 13 else 9) in
  let o, previous, nth = Dynarray.get port (n - 1) in
  let w = o.book and id = o.id in
  let answer price left =
    o.answered <- o.answered + 1;
    accepted w id ~price ~left
  in
  let ack qty px state =
    answer (get_price b px) (if Bytes.get b state = 'D' then 0 else number b qty)
  in
  (match kind with
  | 'A' -> ack 14 26 47
  | 'U' ->
      (* An X gets no answer if self-match prevention left it nothing to do. *)
      while live w id && o.answered < nth - 1 do answer (price w id) (left w id) done;
      ack 18 30 51
  | 'E' -> filled w id ~price:(get_price b 17) ~lots:(number b 13)
  | 'C' when Bytes.get b 17 = 'U' ->
      if live w id then answer (price w id) (left w id - number b 13)
  | 'C' | 'D' ->
      let lots = number b 13 in
      if Bytes.get b 17 = 'Q' then o.aiq <- o.aiq + lots;
      dropped w id ~lots
  | 'J' when previous = 0 -> rejected w id
  | 'J' ->
      o.last <- previous;
      o.answered <- o.sent;
      if live w id then found w id ~price:(price w id) ~left:(left w id)
  | _ -> invalid_arg "Unexpected OUCH reply");
  (* Nasdaq ignores whatever reaches an order with nothing left. *)
  if live w id && left w id = 0 then closed w id

(* A small exchange for the session below. Echo the order fields from
   the wire, taking executions and self-matches off a replacement. *)
let reply kind length n =
  let b = Bytes.make length '\000' in
  Bytes.set b 0 kind;
  put b 9 n;
  b

let book enter request ~spent =
  let replace = Bytes.get request 0 = 'U' in
  let d = if replace then 4 else 0 in
  let n = number request (1 + d) in
  let b = reply (if replace then 'U' else 'A') (64 + d) (number request 1) in
  put b (9 + d) n;
  Bytes.set b (13 + d) (Bytes.get enter 5);
  put b (14 + d) (number request (if replace then 9 else 6) - spent);
  Bytes.blit enter 10 b (18 + d) 8;
  Bytes.blit request (if replace then 13 else 18) b (26 + d) 10;
  Bytes.set_int64_be b (36 + d) (Int64.of_int n);
  Bytes.blit enter 28 b (44 + d) 3;
  Bytes.set b (47 + d) 'L';
  Bytes.blit request (if replace then 24 else 31) b (48 + d) 14;
  b

let cancel n lots reason =
  let b = reply 'C' 18 n in
  put b 13 lots;
  Bytes.set b 17 reason;
  b

let reject request reason =
  let replace = Bytes.get request 0 = 'U' in
  let b = reply 'J' 29 (number request (if replace then 5 else 1)) in
  Bytes.set_uint16_be b 13 reason;
  Bytes.blit request (if replace then 24 else 31) b 15 14;
  b

let execute n lots price =
  let b = reply 'E' 36 n in
  put b 13 lots;
  put_price b 17 price;
  Bytes.set b 25 'A';
  Bytes.set_int64_be b 26 (Int64.of_int n);
  b

let () =
  let port = Dynarray.create () in
  let send = send port and hear = receive port in
  let a = stock "TEST" and b = stock "NEXT" in
  let w = a.w in
  let buy = place w Buy ~price:123_400 ~lots:500 in
  let sell = place b.w Sell ~price:200_000 ~lots:20 in
  let enter = send a in
  (* O: 1 ref, 5 side, 6 shares, 10 symbol, 18 $12.34, 26 flags, 31 ClOrdID, 45 length. *)
  assert (Bytes.to_string enter =
    "O\x00\x00\x00\x01B\x00\x00\x01\xf4TEST    \x00\x00\x00\x00\x00\x01\xe2\x08\
     0YPNN1             \x00\x00");
  let offer = send b in
  assert (number offer 1 = 2 && Bytes.get offer 5 = 'S');
  hear (book enter enter ~spent:0);
  hear (book offer offer ~spent:0);
  assert (left w buy = 500 && left b.w sell = 20);
  let aiq = reply 'D' 32 1 in
  put aiq 13 20; Bytes.set aiq 17 'Q'; put aiq 18 20;
  put_price aiq 22 123_400; alpha aiq 30 "AD";
  hear aiq;
  assert (left w buy = 480 && traded w buy = 0);
  let amend price lots = change w buy ~price ~lots; send a in
  let move = amend 123_500 480 in
  (* U: 1 old ref, 5 new ref, 9 shares incl. 20 prevented, 13 $12.35,
     21 flags, 24 ClOrdID, 38 length. *)
  assert (Bytes.to_string move =
    "U\x00\x00\x00\x01\x00\x00\x00\x03\x00\x00\x01\xf4\x00\x00\x00\x00\x00\x01\xe2\x6c\
     0YN3             \x00\x00");
  hear (execute 1 100 123_400);
  assert (position w = 100 && cash w = -12_340_000 && unanswered w buy = 1);
  hear (book enter move ~spent:120);
  assert (price w buy = 123_500 && left w buy = 380);
  let reduce = amend 123_500 200 in
  (* X: 1 last ref, 5 intended size including the 100 already bought. *)
  assert (Bytes.to_string reduce = "X\x00\x00\x00\x03\x00\x00\x01\x2c");
  hear (cancel 3 10 'S');
  assert (left w buy = 370 && unanswered w buy = 1);
  hear (cancel 3 170 'U');
  assert (left w buy = 200 && unanswered w buy = 0);
  let first = amend 123_600 200 in
  let second = amend 123_700 200 in
  assert (number first 5 = 4 && number second 1 = 4 && number second 5 = 5);
  hear (reject first 0x15);
  (* Nasdaq ignores the second replace. The next cancel must name the third ref. *)
  assert (unanswered w buy = 0 && wanted_at w Buy ~price:123_500 = 200);
  let pull = amend 123_500 0 in
  assert (Bytes.to_string pull = "X\x00\x00\x00\x03\x00\x00\x00\x00");
  hear (cancel (number pull 1) 200 'U');
  assert (count w = 0 && could_sell b.w = 20);
  (* An invalid replace takes the original order off the book. *)
  change b.w sell ~price:201_000 ~lots:1_000_000;
  let invalid = send b in
  assert (number invalid 5 = 6 && number invalid 9 = 1_000_000);
  hear (cancel (number invalid 1) 20 'Z');
  assert (count b.w = 0);
  (* This time all of it trades before the replace arrives. No reply follows. *)
  let bid () = place w Buy ~price:123_400 ~lots:10 in
  let id = bid () in
  let order = send a in
  hear (book order order ~spent:0);
  change w id ~price:123_500 ~lots:10;
  let late = send a in
  assert (number late 1 = number order 1 && number late 9 = 10);
  hear (execute (number order 1) 10 123_400);
  assert (count w = 0 && position w = 110);
  let id = bid () in
  hear (reject (send a) 0x07);
  assert (not (live w id));
  (* Self-match prevention takes four before a cut to eight arrives. *)
  let id = bid () in
  let order = send a in
  hear (book order order ~spent:0);
  change w id ~price:123_400 ~lots:8;
  let cut = send a in
  change w id ~price:123_500 ~lots:8;
  let move = send a in
  assert (Bytes.get cut 0 = 'X' && Bytes.get move 0 = 'U');
  hear (cancel (number order 1) 4 'Q');
  hear (book order move ~spent:4);
  assert (left w id = 4 && unanswered w id = 0 && could_buy w = 4)
