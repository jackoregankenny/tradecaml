open Check
open Fix

let write (w : Writer.t @ local) =
  Writer.int w 11 123;
  Writer.bool w 97 false;
  Writer.time w 60 (-1);
  Writer.scaled w 44 12345 ~places:2;
  Writer.string w 55 "IBM";
  Writer.char w 54 '1'

let read (m : Message.t @ local) =
  assert (Message.kind m = "AE" && Message.int m 11 = 123 && not (Message.again m));
  assert (Message.time m 60 = -1_000_000 && Message.scaled m 44 ~places:2 = 12345);
  assert (Message.is m 55 "IBM" && Message.char m 54 = '1')

let check () =
  let a = create Session.Fix44 in
  let b = Session.create Session.Fix44 ~sender:"VENUE" ~target:"DESK" ~resend:(fun _ -> true) in
  let called = ref 0 and wire = Bytes.create 1024 and len = ref 0 in
  let put b off n = Bytes.blit b off wire 0 n; len := n; n in
  let take b off n =
    assert (n >= !len);
    Bytes.blit wire 0 b off !len;
    !len
  in
  let deliver (m : Message.t @ local) = incr called; read m in
  let move a b =
    Session.flush a put;
    Session.receive b ~now:0 take deliver
  in
  let day () =
    Session.accepted ~reset:true b ~now:0;
    Session.connected ~reset:true a ~now:0;
    move a b;
    move b a
  in
  let trade () =
    for _ = 1 to 100_000 do
      ignore (Session.send a ~now:0 "AE" write);
      move a b
    done
  in
  (* Let the journal reach its full size before measuring the next day. *)
  day ();
  trade ();
  Session.disconnected a;
  Session.disconnected b;
  day ();
  let start = Gc.allocated_bytes () in
  let overhead = Gc.allocated_bytes () -. start in
  let before = Gc.allocated_bytes () in
  trade ();
  let bytes = Gc.allocated_bytes () -. before -. overhead in
  assert (!called = 200_000);
  if bytes > 0. then Printf.ksprintf failwith "allocated %.0f bytes" bytes
