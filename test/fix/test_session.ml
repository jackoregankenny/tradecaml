(* What the README shows, over a real pair of sockets. *)
open Fix

let order (w @ local) =
  Writer.string w 11 "42"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

(* Call this when there is something to read, and by [Session.tick_at]. *)
let step s socket file ~readable ~now f =
  if readable then Session.receive s ~now (Unix.read socket) f;
  Session.tick s ~now;
  Session.save s (Unix.write file);
  Session.flush s (Unix.write socket);
  if Session.state s = Over then (Unix.close socket; Session.disconnected s)

let now = 1_790_000_000_000_000_000
let nothing (_ @ local) = assert false

let session sender target =
  Session.create Fix44 ~sender ~target ~resend:(fun m -> Message.has m 96)

(* Each side reads and answers until neither has more to say. *)
let rec talk sides =
  let sides = List.filter (fun ((s, _, _), _) -> Session.state s <> Off) sides in
  let readable, _, _ = Unix.select (List.map (fun ((_, socket, _), _) -> socket) sides) [] [] 0. in
  if readable <> [] || List.exists (fun ((s, _, _), _) -> Session.unsent s > 0) sides then begin
    List.iter (fun ((s, socket, file), f) ->
      step s socket file ~readable:(List.mem socket readable) ~now f) sides;
    talk sides
  end

let connect s s' files =
  let socket, socket' = Unix.(socketpair PF_UNIX SOCK_STREAM 0) in
  Session.connected s ~now; Session.accepted s' ~now;
  (s, socket, fst files), (s', socket', snd files)

let () =
  let path = Filename.temp_file "fix" ".sent" and path' = Filename.temp_file "fix" ".sent" in
  let append path = Unix.(openfile path [O_WRONLY; O_APPEND] 0) in
  let files = append path, append path' in
  let s = session "DESK" "EXCH" and s' = session "EXCH" "DESK" in
  let desk, exchange = connect s s' files in
  talk [desk, nothing; exchange, nothing];
  assert (Session.state s = Ready && Session.state s' = Ready);
  let number = Session.send s ~now "D" order in
  let got = ref 0 in
  talk [desk, nothing; exchange, fun m ->
    assert (Message.seq m = number && Message.kind m = "D");
    got := Message.scaled m 44 ~places:2];
  assert (!got = 10125);

  (* We stop before these are sent. One is an order, which [session] won't send
     again. The other is a text with separators in it, and a message inside. *)
  let text = "a\0018=FIX.4.4\0019=5\00135=0\00110=161\001\000" in
  ignore (Session.send s ~now "D" order : int);
  ignore (Session.send s ~now "B" (fun w -> Writer.data w ~length:95 96 text) : int);
  Session.save s (Unix.write (fst files));
  let expected = Session.expected s in
  let _, socket, _ = desk and _, socket', _ = exchange in
  Unix.close socket; Unix.close socket'; Session.disconnected s';

  (* The last save was cut short, so that message was never sent. *)
  let size = (Unix.stat path).st_size in
  Unix.truncate path (size - 1);
  let restore () =
    let s = session "DESK" "EXCH" in
    let sent = In_channel.with_open_bin path In_channel.input_all in
    Unix.truncate path (Session.restore s ~sent ~expected);
    s
  in
  let s = restore () in
  assert (Session.next s = number + 2 && Session.expected s = expected);
  let desk, exchange = connect s s' files in
  (* This time the text gets a number, after the order and the Logon. *)
  Session.save s (Unix.write (fst files));
  talk [desk, nothing; exchange, nothing];
  ignore (Session.send s ~now "B" (fun w -> Writer.data w ~length:95 96 text) : int);
  let _, socket, _ = desk and _, socket', _ = exchange in
  Session.save s (Unix.write (fst files));
  Unix.close socket; Unix.close socket'; Session.disconnected s';

  (* The file is good to carry on from, and has the text to send again. *)
  let s = restore () in
  let desk, exchange = connect s s' files in
  let texts = ref 0 in
  talk [desk, nothing; exchange, fun m ->
    assert (Message.again m && Message.string m 96 = text);
    incr texts];
  assert (!texts = 1 && Session.expected s' = Session.next s);

  Session.logout s ~now "done for the day";
  talk [desk, nothing; exchange, nothing];
  assert (Session.state s = Off && Session.reason s' = "done for the day");
  List.iter Unix.close [fst files; snd files];
  List.iter Sys.remove [path; path']
