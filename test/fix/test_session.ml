(* What the README shows, over a real pair of sockets, with files and crashes. *)
open Fix

let order (w @ local) =
  Writer.string w 11 "42"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

(* A number, in a file of its own. *)
let store file n =
  ignore (Unix.lseek file 0 SEEK_SET : int);
  ignore (Unix.write_substring file (Printf.sprintf "%19d" n) 0 19 : int)

(* Call this when there is something to read, and by [Session.tick_at]. *)
let step s socket ~sent ~expected ~readable ~now f =
  if readable then Session.receive s ~now (Unix.read socket) f;
  Session.tick s ~now;
  Session.save s (Unix.write sent);
  store expected (Session.expected s);
  Session.flush s (Unix.write socket);
  if Session.state s = Over then (Unix.close socket; Session.disconnected s)

let now = 1_790_000_000_000_000_000
let nothing (_ @ local) = assert false

(* What one side keeps. Each time both start from 1 it gets another of these. *)
type files = { dir : string; sent : Unix.file_descr; expected : Unix.file_descr }

let files () =
  let dir = Filename.temp_dir "fix" "" in
  let file name flags = Unix.openfile (Filename.concat dir name) (O_RDWR :: O_CREAT :: flags) 0o600 in
  { dir; sent = file "sent" [O_APPEND]; expected = file "expected" [] }

let read files name =
  In_channel.with_open_bin (Filename.concat files.dir name) In_channel.input_all

let forget files =
  Unix.close files.sent; Unix.close files.expected;
  List.iter (fun name -> Sys.remove (Filename.concat files.dir name)) ["sent"; "expected"];
  Sys.rmdir files.dir

let session sender target =
  Session.create Fix44 ~sender ~target ~resend:(fun m -> Message.has m 96 || Message.has m 17)

(* No number yet means that nothing they sent has been dealt with. *)
let restore sender target files =
  let s = session sender target in
  let expected = match read files "expected" with
    | "" -> 1
    | n -> int_of_string (String.trim n)
  in
  Unix.ftruncate files.sent (Session.restore s ~sent:(read files "sent") ~expected);
  s

type side = { s : Session.t; socket : Unix.file_descr; files : files }

let connect ?reset (s, files) (s', files') =
  let socket, socket' = Unix.(socketpair PF_UNIX SOCK_STREAM 0) in
  Session.connected ?reset s ~now; Session.accepted ?reset s' ~now;
  { s; socket; files }, { s = s'; socket = socket'; files = files' }

(* Each side reads and answers until neither has more to say. *)
let rec talk sides =
  let sides = List.filter (fun (x, _) -> Session.state x.s <> Off) sides in
  let readable, _, _ = Unix.select (List.map (fun (x, _) -> x.socket) sides) [] [] 0. in
  if readable <> [] || List.exists (fun (x, _) -> Session.unsent x.s > 0) sides then begin
    List.iter (fun ({ s; socket; files }, f) ->
      step s socket ~sent:files.sent ~expected:files.expected
        ~readable:(List.mem socket readable) ~now f) sides;
    talk sides
  end

(* The desk stops at once, and the exchange loses the connection. *)
let crash desk exchange =
  Unix.close desk.socket; Unix.close exchange.socket;
  Session.disconnected exchange.s

let () =
  let mine = files () and theirs = files () in
  let s' = session "EXCH" "DESK" in
  let desk, exchange = connect (session "DESK" "EXCH", mine) (s', theirs) in
  talk [desk, nothing; exchange, nothing];
  assert (Session.state desk.s = Ready && Session.state s' = Ready);
  let number = Session.send desk.s ~now "D" order in
  let got = ref 0 in
  talk [desk, nothing; exchange, fun m ->
    assert (Message.seq m = number && Message.kind m = "D");
    got := Message.scaled m 44 ~places:2];
  assert (!got = 10125);

  (* We stop before these are sent. One is an order, which [session] won't send
     again. The other is a text with separators in it, and a message inside. The last
     save was cut short, so that message was never sent. *)
  let text = "a\0018=FIX.4.4\0019=5\00135=0\00110=161\001\000" in
  let news (w @ local) = Writer.data w ~length:95 96 text in
  ignore (Session.send desk.s ~now "D" order : int);
  ignore (Session.send desk.s ~now "B" news : int);
  Session.save desk.s (Unix.write mine.sent);
  Unix.ftruncate mine.sent ((Unix.fstat mine.sent).st_size - 1);
  crash desk exchange;
  let s = restore "DESK" "EXCH" mine in
  assert (Session.next s = number + 2 && Session.expected s = Session.expected desk.s);
  let desk, exchange = connect (s, mine) (s', theirs) in
  talk [desk, nothing; exchange, nothing];

  (* This time the text is saved whole, but not sent. So it is sent again. *)
  ignore (Session.send desk.s ~now "B" news : int);
  Session.save desk.s (Unix.write mine.sent);
  crash desk exchange;
  let desk, exchange = connect (restore "DESK" "EXCH" mine, mine) (s', theirs) in
  let texts = ref 0 in
  talk [desk, nothing; exchange, fun m ->
    assert (Message.again m && Message.string m 96 = text);
    incr texts];
  assert (!texts = 1 && Session.expected s' = Session.next desk.s);

  (* We stop while dealing with the second of three fills. That one comes again, and
     so does the first, as the number hadn't been stored: the ExecID tells. *)
  let fill id = ignore (Session.send s' ~now "8" (fun w -> Writer.int w 17 id) : int) in
  let fills = ref [] in
  let on_fill (m @ local) =
    let id = Message.int m 17 in
    if List.mem id !fills then assert (Message.again m) else fills := id :: !fills
  in
  List.iter fill [1; 2; 3];
  (match talk [exchange, nothing; desk, fun m -> on_fill m; if Message.int m 17 = 2 then raise Exit] with
   | () -> assert false
   | exception Exit -> ());
  assert (!fills = [2; 1]);
  crash desk exchange;
  let desk, exchange = connect (restore "DESK" "EXCH" mine, mine) (s', theirs) in
  talk [desk, on_fill; exchange, nothing];
  assert (!fills = [3; 2; 1] && Session.expected desk.s = Session.next s');

  Session.logout desk.s ~now "done for the day";
  talk [desk, nothing; exchange, nothing];
  assert (Session.state desk.s = Off && Session.reason s' = "done for the day");

  (* The next day both start from 1, in new files. Fills go missing in a crash, and
     come again: the number in the new files is one that goes with them. *)
  let mine' = files () and theirs' = files () in
  let desk, exchange = connect ~reset:true (desk.s, mine') (s', theirs') in
  talk [desk, nothing; exchange, nothing];
  assert (Session.next desk.s = 2 && Session.expected desk.s = 2);
  List.iter fill [4; 5];
  Session.save s' (Unix.write theirs'.sent);
  crash desk exchange;
  let desk, exchange = connect (restore "DESK" "EXCH" mine', mine') (s', theirs') in
  talk [desk, on_fill; exchange, nothing];
  assert (!fills = [5; 4; 3; 2; 1]);
  Unix.close desk.socket; Unix.close exchange.socket;
  List.iter forget [mine; theirs; mine'; theirs']
