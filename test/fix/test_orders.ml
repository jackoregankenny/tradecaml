(* The example's orders on an exchange that fills, refuses, delays and repeats at
   random, while the connection drops and the exchange forgets what it last received.
   After every step, nothing that could still trade may take the position past the
   limit. Once it all goes quiet, the two sides have to agree. *)
open Fix
open Working
open Fix_orders

let now = 1_790_000_000_000_000_000
let limit = 10

type request = { kind : string; id : int; after : int; buy : bool; lots : int; price : int }

type at_exchange = {
  mutable id : int;  (* The last ClOrdID it accepted, *)
  mutable ids : int list;  (* and all of them. *)
  buy : bool;
  mutable price : int;
  mutable total : int;
  mutable traded : int;
  mutable live : bool;
  mutable told : bool;  (* That it was accepted. It may trade before that. *)
}

let rec fields (w @ local) = function
  | [] -> ()
  | (tag, value) :: rest -> Writer.string w tag value; fields w rest

let run seed =
  let random = Random.State.make [| seed |] in
  let draw n = Random.State.int random n in
  let quiet = ref false in
  (* Whether something goes wrong, one time in [n]. *)
  let trouble n = not !quiet && draw n = 0 in

  let desk = desk () in
  let s = Session.create Fix44 ~sender:"DESK" ~target:"EXCH" ~resend:(fun m -> resend desk m) in
  let exchange () = Session.create Fix44 ~sender:"EXCH" ~target:"DESK" ~resend:(fun _ -> true) in
  let s' = ref (exchange ()) and saved = Buffer.create 1000 in

  (* {1 The exchange} *)

  let orders = ref [] and position' = ref 0 and trades = ref 0 in
  let requests = Queue.create () in  (* It has yet to deal with these, *)
  let reports = ref [] in  (* and to send these. *)
  let left o = if o.live then Int.max 0 (o.total - o.traded) else 0 in
  let report ?(first=false) kind id body =
    reports := if first then (kind, id, body) :: !reports else !reports @ [kind, id, body]
  in
  let price tag n = tag, Printf.sprintf "%d.%02d" (n / 100) (n mod 100) in
  let accepts c o = report "8" o.id [150, c; price 44 o.price; 151, string_of_int (left o)] in
  let tell o = if not o.told then (o.told <- true; accepts "0" o) in
  let deal_with { kind; id; after; buy; lots; price = p } =
    let known id = List.find_opt (fun o -> List.mem id o.ids) !orders in
    match kind, known (if kind = "H" then id else after) with
    | "D", _ when trouble 8 -> report "8" id [150, "8"]
    | "D", _ ->
        let o = { id; ids = [id]; buy; price = p; total = lots; traded = 0; live = true;
                  told = false } in
        orders := o :: !orders;
        if not (trouble 3) then tell o
    | "H", None -> report "8" id [150, "I"; 39, "8"]
    | "H", Some o ->
        (* This may come before reports of trades it has counted. *)
        report ~first:(trouble 2) "8" id
          [150, "I"; 39, (if o.live then "1" else "4"); price 44 o.price;
           14, string_of_int o.traded; 151, string_of_int (left o)]
    | ("F" | "G"), Some o when o.live && o.id = after && not (trouble 6) ->
        tell o;
        o.id <- id; o.ids <- id :: o.ids;
        if kind = "F" then (o.live <- false; accepts "4" o)
        else begin
          o.total <- lots; o.price <- p;
          accepts "5" o;
          o.live <- left o > 0
        end
    | _ -> report "9" id [434, "1"]
  in
  let any f =
    match List.filter (fun o -> left o > 0) !orders with
    | [] -> ()
    | open_ -> f (List.nth open_ (draw (List.length open_)))
  in
  let trade o =
    let lots = 1 + draw (left o) in
    incr trades;
    o.traded <- o.traded + lots;
    position' := !position' + if o.buy then lots else - lots;
    let fill = [150, "F"; 17, string_of_int !trades; price 31 o.price; 32, string_of_int lots] in
    report "8" o.id fill;
    if trouble 4 then report "8" o.id fill;
    o.live <- left o > 0
  in

  (* {1 The connection} *)

  let out = Buffer.create 1000 and back = Buffer.create 1000 in
  let push s wire = Session.flush s (fun b off n -> Buffer.add_subbytes wire b off n; n) in
  let pull s wire most (f @ local) =
    let bytes = Buffer.contents wire in
    let n = Int.min most (String.length bytes) and pos = ref 0 in
    Buffer.clear wire;
    Buffer.add_substring wire bytes n (String.length bytes - n);
    while !pos < n do
      Session.receive s ~now (fun b off room ->
        let k = Int.min room (n - !pos) in
        Bytes.blit_string bytes !pos b off k;
        pos := !pos + k; k) f
    done
  in
  let to_exchange most =
    push s out;
    pull !s' out most (fun m ->
      let int tag = if Message.has m tag then Message.int m tag else 0 in
      let r = { kind = Message.kind m; id = int 11; after = int 41; buy = Message.is m 54 "1";
                lots = int 38; price = if Message.has m 44 then Message.scaled m 44 ~places:2 else 0 } in
      (* It may turn a change down before it gets to those ahead of it. *)
      if r.after > 0 && not (Queue.is_empty requests) && trouble 3 then report "9" r.id [434, "1"]
      else Queue.add r requests;
      (* A question put again after a drop is one it may have had already. *)
      if r.kind = "H" && trouble 3 then Queue.add r requests)
  in
  let to_desk most =
    while Session.state !s' = Ready && !reports <> [] && not (trouble 3) do
      let kind, id, body = List.hd !reports in
      reports := List.tl !reports;
      ignore (Session.send !s' ~now kind (fun w -> Writer.int w 11 id; fields w body) : int)
    done;
    Session.save !s' (fun b off n -> Buffer.add_subbytes saved b off n; n);
    push !s' back;
    pull s back most (fun m -> on_message desk m);
    ask desk s ~now
  in
  let connect () =
    Buffer.clear out; Buffer.clear back;
    Session.connected s ~now; Session.accepted !s' ~now
  in
  let drop () =
    Session.disconnected s; Session.disconnected !s';
    if draw 2 = 0 then begin
      (* It has dealt with the last few messages, but doesn't know that it had them. *)
      let expected = Int.max 1 (Session.expected !s' - draw 4) in
      s' := exchange ();
      ignore (Session.restore !s' ~sent:(Buffer.contents saved) ~expected : int)
    end;
    connect ()
  in

  (* {1 Both} *)

  let decide () =
    if sure desk then begin
      let bid = 396 + draw 4 and ask = 400 + draw 4 in
      want desk.orders Buy ~price:bid ~lots:(draw 12);
      want desk.orders Buy ~price:(bid - 1) ~lots:(draw 4);
      want desk.orders Sell ~price:ask ~lots:(draw 12);
      update desk.orders ~limit;
      send desk s ~now
    end
  in
  let could buy = List.fold_left (fun n o ->
    if o.buy = buy then n + left o else n) 0 !orders in
  let check () =
    assert (Session.state s <> Over && Session.state !s' <> Over && not desk.stopped);
    assert (!position' + could true <= limit && !position' - could false >= - limit)
  in
  let settle () =
    for _ = 1 to 30 do
      to_exchange max_int;
      while not (Queue.is_empty requests) do deal_with (Queue.pop requests) done;
      List.iter (fun o -> if o.live then tell o) !orders;
      to_desk max_int;
      check ()
    done
  in
  connect ();
  for _ = 1 to 300 do
    (match draw 48 with
     | n when n < 14 -> to_exchange (1 + draw 400)
     | n when n < 28 -> to_desk (1 + draw 400)
     | n when n < 35 -> decide ()
     | n when n < 39 -> any trade
     | 39 -> any (fun o -> o.live <- false; accepts "4" o)  (* It cancels one unasked. *)
     | n when n < 47 -> if not (Queue.is_empty requests) then deal_with (Queue.pop requests)
     | _ -> drop ());
    check ()
  done;
  quiet := true;
  settle ();
  send desk s ~now;
  settle ();
  for lots = 0 to 1 do
    want desk.orders Buy ~price:398 ~lots; update desk.orders ~limit;
    send desk s ~now;
    settle ();
    assert (sure desk && position desk.orders = !position');
    assert (could_buy desk.orders = could true && could_sell desk.orders = could false);
    assert (could true = Int.min lots (limit - !position') && could false = 0)
  done

let () =
  let seeds = match Sys.argv with [| _; n |] -> int_of_string n | _ -> 4000 in
  for seed = 1 to seeds do
    try run seed with e -> Printf.eprintf "seed %d\n%!" seed; raise e
  done
