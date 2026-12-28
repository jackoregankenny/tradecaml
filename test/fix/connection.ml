open Check
open Peer
open Trace

type order = {
  id : int;
  seq : int;
  mutable seen : bool;
  mutable refused : bool;
  mutable lost : bool;
  mutable due : bool;
}

type side = {
  name : string;
  mutable session : S.t;
  journal : Buffer.t;
  mutable orders : order list;
  mutable last : int;
}

(* A checksum can't tell two errors that cancel out. These don't: it takes 64 to
   come to a multiple of 256, and a digit becomes something else. *)
let damage s i =
  String.mapi (fun j c -> if i = j then Char.chr ((Char.code c + 100) land 255) else c) s

let trial version seed =
  run "connection" seed (fun draw log ->
      let note fmt = Printf.ksprintf log fmt in
      let now = ref 0 and serial = ref 0 in
      let make name target =
        let orders = ref [] in
        let fresh () =
          let resend (m : M.t @ local) =
            let id = M.int m 11 in
            let o = List.find (fun o -> o.id = id) !orders in
            equal "original" o.seq (M.seq m);
            if M.again m then failwith "resend received a replay";
            (* Only refuse a message once its first copy is off the wire. *)
            if o.lost && id mod 4 = 0 then o.refused <- true;
            note "%s resend %d %b" name id (not o.refused);
            not o.refused
          in
          S.create version ~sender:name ~target ~resend
        in
        let side = {name; session=fresh (); journal=Buffer.create 256; orders=[];
                    last=0} in
        let send () =
          let s = side.session in
          if S.state s = Ready then begin
            incr serial;
            let id = !serial in
            let seq = S.send s ~now:!now "D" (fun w -> Fix.Writer.int w 11 id) in
            note "%s send %d at %d" name id seq;
            side.orders <- {id;seq;seen=false;refused=false;lost=false;due=true} :: side.orders;
            orders := side.orders
          end
        in
        let crash peer =
          let s = side.session in
          let expected = max 1 (S.expected s - draw 10) in
          let next = S.next s in
          (* No part of this last, uncommitted record has reached flush. *)
          let tail = if S.state s <> Ready || draw 2 = 0 then "" else begin
              ignore (S.send s ~now:!now "D" (fun w -> Fix.Writer.int w 11 (-1)));
              let bytes = collect (S.save s) in
              String.sub bytes 0 (draw (String.length bytes))
            end in
          note "%s restore %d/%d plus %d bytes" name expected next (String.length tail);
          let s = fresh () in
          let kept = S.restore s ~sent:(Buffer.contents side.journal ^ tail) ~expected in
          equal "kept" (Buffer.length side.journal) kept;
          equal "restored next" next (S.next s);
          equal "restored expected" expected (S.expected s);
          side.session <- s;
          List.iter (fun o -> if o.seq >= expected then o.due <- true) peer.orders;
          side.last <- expected - 1
        in
        side,send,crash
      in
      let a,send_a,crash_a = make "A" "B" and b,send_b,crash_b = make "B" "A" in
      let sides = [a;b] in
      let save x =
        Buffer.add_string x.journal (collect ~chunk:(1 + draw 120) (S.save x.session))
      in
      let connect () =
        let x,y = if draw 2 = 0 then a,b else b,a in
        note "%s connects" x.name;
        S.accepted y.session ~now:!now;
        S.connected x.session ~now:!now
      in
      let cut () =
        log "cut";
        List.iter save sides;
        if draw 3 = 0 then crash_a b;
        if draw 3 = 0 then crash_b a;
        List.iter (fun x ->
            List.iter (fun o -> o.lost <- true) x.orders;
            S.disconnected x.session) sides;
        connect ()
      in
      let deliver x y (m : M.t @ local) =
        let seq = M.seq m and id = M.int m 11 in
        note "%s receives %d at %d" y.name id seq;
        text "order" "D" (M.kind m);
        let o = List.find (fun o -> o.id = id) x.orders in
        equal "sequence" o.seq seq;
        if o.refused then failwith "received after refusal";
        if seq <= y.last then failwith "duplicate or out of order";
        if not o.due then failwith "not due after restore";
        if (o.lost || o.seen) && not (M.again m) then failwith "unmarked replay";
        if List.exists (fun p -> p.seq < seq && p.due && not p.refused) x.orders
        then failwith "order skipped";
        o.seen <- true;
        o.due <- false;
        y.last <- seq
      in
      let move ~noisy x y =
        save x;
        let part = if noisy then 1 + draw 270 else max_int in
        let bytes = ref "" in
        S.flush x.session (fun b off len ->
            let n = min part len in
            bytes := Bytes.sub_string b off n;
            n);
        let bytes = !bytes in
        let corrupt = noisy && bytes <> "" && S.state x.session = Ready &&
                      S.state y.session = Ready && draw 16 = 0 in
        let bytes = if corrupt then damage bytes (draw (String.length bytes)) else bytes in
        if bytes <> "" then begin
          note "%s %d bytes%s" x.name (String.length bytes) (if corrupt then " damaged" else "");
          feed ~now:!now ~chunk:(1 + draw 150) y.session bytes (deliver x y);
          if S.state y.session = Over then failwith ("hung up " ^ S.reason y.session)
        end;
        bytes
      in
      let quiet x y = S.state x.session = Ready && S.unsent x.session = 0 &&
                      S.next x.session = S.expected y.session in
      let settle () =
        (* One original and two replays per outstanding number, plus handshakes,
           probes and requests. Count wire messages, including gap fills. *)
        let behind x y = max 0 (S.next x.session - S.expected y.session) in
        let limit = 32 + 3 * (behind a b + behind b a) in
        let left = ref limit in
        let drain x y =
          let bytes = move ~noisy:false x y in
          (* The first write may be the tail of an earlier message.
             Count new headers. No data fields are sent here. *)
          let frames = String.split_on_char '\001' bytes
            |> List.filter (String.starts_with ~prefix:"8=FIX") in
          left := !left - List.length frames;
          if !left < 0 then failwith "too many recovery messages"
        in
        let rec loop rounds =
          if rounds > 60 then failwith "did not settle";
          drain a b;
          drain b a;
          if not (quiet a b && quiet b a) then begin
            if List.for_all (fun x -> S.unsent x.session = 0) sides then begin
              now := !now + 30 * second;
              List.iter (fun x -> S.tick x.session ~now:!now) sides
            end;
            loop (rounds+1)
          end
        in
        loop 0;
        List.iter (fun x -> List.iter (fun o ->
            if o.due && not o.refused then Printf.ksprintf failwith "lost %d" o.id) x.orders) sides
      in
      connect ();
      settle ();
      send_a (); send_b ();
      cut ();
      settle ();
      for _ = 1 to 200 do
        now := !now + 1_000_000;
        if draw 4 = 0 then send_a ();
        if draw 4 = 0 then send_b ();
        let x,y = if draw 2 = 0 then a,b else b,a in
        ignore (move ~noisy:true x y);
        if draw 18 = 0 then cut ()
      done;
      settle ();
      send_a (); send_b ();
      settle ())
