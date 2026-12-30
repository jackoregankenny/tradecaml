open Wire
module M = Message

type version = Fix42 | Fix44 | Fixt of string
type state = Off | Logging_on | Ready | Logging_out | Over

type t = {
  version : version; version_str : string; sender : string; target : string;
  heartbeat : int; logon : Writer.t @ local -> unit; resend : M.t @ local -> bool;
  prefix : string;  (* How each of our messages starts, up to its length. *)
  sender_target : string;  (* Fixed 49/56/34 header tags between MsgType and MsgSeqNum. *)
  header : string;  (* What follows SendingTime in each of them. *)

  mutable state : state;
  mutable reason : string;
  mutable accept : bool;  (* They opened this connection. *)
  mutable fresh : bool;  (* Both sides are to start from 1 on it. *)

  (* What arrived, up to [limit] in the buffer of [input]. *)
  input : cursor;
  mutable limit : int;
  mutable receiving : bool;
  mutable left : bool;  (* An exception cut the last [receive] short. *)
  letters : string array;  (* The kinds of one letter, *)
  mutable words : string list;  (* and those longer we have seen. *)

  mutable inside : bool;  (* One of the caller's functions, other than [receive]'s. *)

  (* Every byte sent since number 1. Message [n] starts at [index.(n)]. Those
     sent again are in between, and in no index. *)
  out : writer;
  mutable used : int;  (* Past the last whole message. *)
  mutable saved : int;
  mutable flushed : int;
  mutable saving : bool;  (* [save] is in use. *)
  mutable index : int array;
  mutable next : int;
  replay : cursor;  (* Reads our own messages back. *)

  mutable expected : int;
  mutable highest : int;  (* The highest number to arrive too early, *)
  mutable asked : int;  (* and what it was when we last asked for the rest. *)
  mutable last : int;  (* The number of a Logout that came too early. *)
  mutable owed : bool;  (* We have yet to answer it. *)

  (* Times. [max_int] is never. *)
  mutable now : int;
  mutable interval : int;  (* Of heartbeats, in seconds. *)
  mutable spoke : int;  (* When we last sent something, *)
  mutable heard : int;  (* and they did, or we last asked if they were there. *)
  mutable testing : bool;  (* We have asked, and heard nothing since. *)
  mutable retry : int;  (* When to ask again for what is missing. *)
  mutable deadline : int;  (* When to stop waiting for their Logout. *)
}

let[@zero_alloc] state t = t.state
let[@zero_alloc] next t = t.next
let[@zero_alloc] expected t = t.expected
let[@zero_alloc] unsent t = t.used - t.flushed
let[@zero_alloc] unsaved t = t.used - t.saved
let reason t = t.reason

let version = function Fix42 -> "FIX.4.2" | Fix44 -> "FIX.4.4" | Fixt _ -> "FIXT.1.1"

(* The kinds that are the session's own business. *)
let own = function "0" | "1" | "2" | "3" | "4" | "5" | "A" -> true | _ -> false

let nothing (_ @ local) = ()
let invalid tag reason = raise (M.Invalid { tag; reason })

let second = 1_000_000_000
let after now ns = if now > max_int - ns then max_int else now + ns
let interval t = if t.interval > max_int / second then max_int else t.interval * second

(* No kind of message is longer than this. *)
let long_kind = 32

(* If the clock is put back, so are the times we count from: what matters to them
   is how long has passed. *)
let advance t now =
  let now = Int.max now 0 in
  if now < t.now then begin
    let back = t.now - now in
    let earlier time = if time = max_int then max_int else time - back in
    t.spoke <- t.spoke - back; t.heard <- t.heard - back;
    t.retry <- earlier t.retry; t.deadline <- earlier t.deadline
  end;
  t.now <- now

let outside t =
  if t.inside then invalid_arg "Session: called from inside a function given to it"

(* Call a function of the caller's that mustn't change [t]: we are halfway through
   something. *)
let call t (f @ local) =
  outside t;
  t.inside <- true;
  match f () with
  | x -> t.inside <- false; x
  | exception e -> t.inside <- false; raise e

let due t time = time < max_int && time <= t.now

let check_header s =
  let c = cursor (Bytes.of_string s) in
  while c.pos < length s do
    if not (read_field c (length s)) then invalid_arg "Session.create: header is cut short";
    let i = c.m.stop - 3 in
    check_tag c.m.fields.(i);
    if c.m.fields.(i+1) = c.m.fields.(i+2) then invalid_arg "Session.create: empty header field"
  done

let create ?(heartbeat=30) ?(header="") ?(logon=nothing) v ~sender ~target ~resend =
  if heartbeat < 1 then invalid_arg "Session.create: heartbeat must be positive";
  check_text sender; check_text target; check_header header;
  (match v with Fixt id -> check_text id | Fix42 | Fix44 -> ());
  let version_str = version v in
  { version = v; version_str; sender; target; heartbeat; logon; resend;
    prefix = "8=" ^ version_str ^ "\0019=";
    sender_target = "\00149=" ^ sender ^ "\00156=" ^ target ^ "\00134="; header;
    state = Off; reason = ""; accept = false; fresh = false;
    input = cursor (Bytes.create 8192); limit = 0; receiving = false; left = false;
    letters = Array.init 256 (fun i -> String.make 1 (Char.chr i)); words = [];
    inside = false;
    out = { bytes = Bytes.create 8192; pos = 0 };
    used = 0; saved = 0; flushed = 0; saving = false;
    index = Grow.ints 128; next = 1; replay = cursor (Bytes.create 0);
    expected = 1; highest = 0; asked = 0; last = max_int; owed = false;
    now = 0; interval = heartbeat; spoke = 0; heard = 0; testing = false;
    retry = max_int; deadline = max_int }

(* {1 Writing messages} *)

let copy_fields w (m : message @ local) start stop =
  let n = stop - start in
  reserve w n;
  Bytes.blit m.buf start w.bytes w.pos n;
  w.pos <- w.pos + n

(* Room for the PossDupFlag and OrigSendingTime a message needs if it is sent
   again, which mustn't make it too long. *)
let spare = 31

(* Add message [seq] to [out]. It is a new one if [seq] is next. Otherwise it was
   first sent at [original], or so we say: if the clock has been put back since, they
   would refuse a message first sent after now. Nothing counts until [used] moves, so
   if [f] raises what it wrote is overwritten. *)
let write t seq kind original (f : (Writer.t @ local -> unit) @ local) =
  outside t;
  let w = t.out and is_new = seq = t.next in
  w.pos <- t.used;
  text w t.prefix;
  (* The length comes first but is known last. Leave room for six digits and the
     separator, then close the gap. *)
  let length_at = w.pos in
  let body = length_at + 7 in
  reserve w 7; w.pos <- body;
  text w "35="; text w kind; text w t.sender_target; number w seq; separator w;
  if not is_new then (field w 43 "Y"; timestamp w 122 (Int.min original t.now));
  timestamp w 52 t.now;
  if length t.header > 0 then text w t.header;
  call t (fun () -> f w);
  let n = w.pos - body in
  w.pos <- length_at;
  number w n; separator w;
  let spare = if is_new && (kind = "3" || not (own kind)) then spare else 0 in
  if w.pos + n + 7 + spare - t.used > longest then invalid_arg "Session: message too long";
  Bytes.blit w.bytes body w.bytes w.pos n;
  w.pos <- w.pos + n;
  let sum = checksum w.bytes t.used w.pos in
  reserve w 7;
  let b = w.bytes and p = w.pos in
  unsafe_put b p '1'; unsafe_put b (p + 1) '0'; unsafe_put b (p + 2) '=';
  let h = sum / 100 in
  unsafe_put b (p + 3) (of_code (48 + h));
  put2 b (p + 4) (sum - h * 100);
  unsafe_put b (p + 6) '\001';
  w.pos <- p + 7;
  if is_new then begin
    if seq = Array.length t.index then t.index <- Grow.ints_keep t.index (2*seq) ~fill:0;
    t.index.(seq) <- t.used;
    t.next <- seq + 1
  end;
  t.used <- w.pos; t.spoke <- t.now

let emit t kind (f @ local) = write t t.next kind 0 f

let send t ~now kind (f @ local) =
  outside t;
  if t.state <> Ready then invalid_arg "Session.send: not Ready";
  if own kind then invalid_arg "Session.send: the session sends this kind itself";
  check_text kind;
  if length kind > long_kind then invalid_arg "Session.send: kind too long";
  advance t now;
  let seq = t.next in
  emit t kind f; seq

(* {1 Coming and going} *)

let over t reason = t.state <- Over; t.reason <- reason
let goodbye t s = emit t "5" (fun w -> if s <> "" then Writer.string w 58 s)
let hang_up t reason = goodbye t reason; over t reason

let logon t =
  emit t "A" (fun w ->
    integer w 98 0; integer w 108 t.interval;
    if t.fresh then field w 141 "Y";
    (match t.version with Fixt id -> field w 1137 id | Fix42 | Fix44 -> ());
    t.logon w)

let start t now ~accept ~fresh =
  outside t;
  if t.state <> Off then invalid_arg "Session: already connected";
  advance t now;
  if fresh then begin
    t.next <- 1; t.expected <- 1; t.used <- 0; t.saved <- 0; t.flushed <- 0
  end;
  t.accept <- accept; t.fresh <- fresh; t.interval <- t.heartbeat;
  t.highest <- 0; t.asked <- 0; t.last <- max_int; t.owed <- false;
  t.spoke <- t.now; t.heard <- t.now; t.testing <- false; t.retry <- max_int;
  if not accept then logon t;
  t.state <- Logging_on

let connected ?(reset=false) t ~now = start t now ~accept:false ~fresh:reset
let accepted ?(reset=false) t ~now = start t now ~accept:true ~fresh:reset

let disconnected t =
  outside t;
  if t.receiving then invalid_arg "Session.disconnected: wait until receive returns";
  t.state <- Off; t.flushed <- t.used;
  restart t.input 0; t.limit <- 0; t.left <- false

(* Wait ten seconds at most for the other side to finish. *)
let leave t = t.state <- Logging_out; t.deadline <- after t.now (10 * second)

let logout t ~now reason =
  outside t;
  match t.state with
  | Off | Logging_out | Over -> ()
  | Ready -> advance t now; goodbye t reason; leave t
  | Logging_on ->
      (* There is no session to finish yet. Nor do we know who they are, if they
         opened the connection. *)
      advance t now;
      if not t.accept then goodbye t reason;
      over t ""

let finish t reason =
  if t.state = Ready || t.owed then goodbye t "";
  over t reason

(* Their Logout. If something before it is missing, that has to come first: there
   may be no next time to ask for it. *)
let farewell t m ~early =
  let reason = if M.has m 58 then M.string m 58 else "" in
  if early then begin
    if t.state = Ready then (t.owed <- true; leave t);
    t.last <- m.seq; t.reason <- reason
  end else finish t reason

(* {1 Sending again} *)

(* Set what a message says of itself, and return its PossDupFlag. We remember 256
   kinds at most, and [""] stands for one that is too long. *)
let identify t m =
  let dup = M.is m 43 "Y" in
  let start = m.fields.(7) in
  let n = m.fields.(8) - start in
  let rec word = function
    | s :: rest -> if M.is m 35 s then s else word rest
    | [] ->
        let s = M.string m 35 in
        if List.length t.words < 256 then t.words <- s :: t.words;
        s
  in
  m.kind <-
    (if n = 1 then t.letters.(code (get m.buf start))
     else if n > long_kind then "" else word t.words);
  m.again <- dup || M.is m 97 "Y";
  let seq_i = find m 34 0 in
  m.seq <- if seq_i < 0 then -1 else unsigned m.buf (Array.unsafe_get m.fields (seq_i + 1)) (Array.unsafe_get m.fields (seq_i + 2));
  dup

(* Where the caller's fields start, in a message of ours. *)
let body t m = m.fields.(find m 52 0 + 2) + 1 + length t.header

let original t n =
  let c = t.replay in
  c.m.buf <- t.out.bytes;
  restart c t.index.(n);
  match frame c t.used with
  | Complete -> ignore (identify t c.m : bool); c.m.sent <- M.time c.m 52; c.m
  | More | Damaged | Lost -> failwith "Session: what was sent has changed"

let wanted t (m @ local) =
  m.kind = "3" || (not (own m.kind) && (try call t (fun () -> t.resend m) with M.Invalid _ -> false))

let resend t m =
  let first = M.int m 7 and last = M.int m 16 in
  if first < 1 || first >= t.next then invalid 7 5;
  if last <> 0 && last < first then invalid 16 5;
  let stop = if last = 0 || last >= t.next then t.next else last + 1 in
  (* Everything before [filled] has been sent again, or skipped. *)
  let local_ filled = ref first in
  let local_ skip_to n =
    if !filled < n then
      write t !filled "4" t.now (fun w -> field w 123 "Y"; integer w 36 n)
  in
  for n = first to stop - 1 do
    let old = original t n in
    if wanted t old then begin
      skip_to n;
      write t n old.kind old.sent (fun w ->
        copy_fields w old (body t old) (t.replay.pos - 7));
      filled := n + 1
    end
  done;
  skip_to stop [@nontail]

(* {1 What arrives} *)

(* A side that is asked answers up to its latest, so one request covers whatever
   else comes too early before the answer. Ask again only if that runs dry. *)
let ask t =
  emit t "2" (fun w -> integer w 7 t.expected; integer w 16 0);
  t.asked <- t.highest;
  t.retry <- after t.now (interval t)

(* Every number below [n] has come. *)
let progress t n =
  if n <> t.expected then begin
    t.expected <- n;
    t.retry <- if n > t.highest then max_int else after t.now (interval t)
  end

let reject t m tag reason =
  emit t "3" (fun w ->
    integer w 45 m.seq;
    if tag > 0 then integer w 371 tag;
    if m.kind <> "" then field w 372 m.kind;
    match t.version with
    | Fix42 when reason > 11 -> ()  (* It has no such reasons. *)
    | Fix42 | Fix44 | Fixt _ -> integer w 373 reason)

let[@inline] check_fields m =
  if m.bad then begin
    let i = ref 0 in
    while !i < m.stop do
      let k = Array.unsafe_get m.fields !i in
      if k = 0 then invalid 0 0;
      if k < 0 then invalid (-k) 6;
      if Array.unsafe_get m.fields (!i+1) = Array.unsafe_get m.fields (!i+2) then invalid k 4;
      i := !i + 3
    done
  end

let check_time t m ~dup =
  m.sent <- (try M.time m 52 with M.Invalid { reason = 5; _ } -> invalid 52 6);
  let slack = 120 * second in
  if after t.now slack < m.sent || after m.sent slack < t.now then invalid 52 10;
  (* Some leave 122 out of a gap fill, where it says nothing. *)
  if dup && (m.kind <> "4" || M.has m 122) && M.time m 122 > m.sent then invalid 122 10

(* Both sides start from 1, or neither. If we asked for it and their answer is
   number 1, they did, whether or not it says so. *)
let agreed t m =
  let theirs = M.is m 141 "Y" in
  if t.fresh then m.seq = 1 && (theirs || not t.accept) else not theirs

let welcome t m =
  if M.int m 98 <> 0 then invalid 98 5;
  (match t.version with
   | Fixt id -> if M.string m 1137 <> id then invalid 1137 5
   | Fix42 | Fix44 -> ());
  let interval = M.int m 108 in
  if interval < 1 then invalid 108 5;
  t.interval <- interval;
  if t.accept then logon t;
  t.state <- Ready

(* If [resend] or [logon] raises, what we were sending is incomplete. They can ask
   for it again next time. *)
let or_over t (f @ local) =
  try f () with
  | M.Invalid _ as e -> raise e
  | e -> over t "A function given to the session raised"; raise e

let deliver t m (f : (M.t @ local -> unit) @ local) =
  try f m with M.Invalid { tag; reason } -> reject t m tag reason

(* A message whose number is expected, or higher if [early]. *)
let act t m ~dup ~early (f @ local) =
  match m.kind with
  | "A" when t.state = Logging_on -> or_over t (fun () -> welcome t m)
  | "2" when not dup -> or_over t (fun () -> resend t m)
  | "5" when not dup -> farewell t m ~early
  | _ when early -> ()
  | "4" ->
      if M.has m 123 then ignore (M.bool m 123 : bool);
      let n = M.int m 36 in
      if n < t.expected then invalid 36 5;
      progress t n
  | "3" -> (try f m with M.Invalid _ -> ())  (* Two sides could do this for ever. *)
  | kind when dup && own kind -> ()
  | "0" -> ()
  | "1" ->
      let i = find m 112 0 in
      if i < 0 then invalid 112 1;
      let start = m.fields.(i+1) and stop = m.fields.(i+2) in
      if stop - start > longest/2 then invalid 112 5;
      emit t "0" (fun w -> tag w 112; copy_fields w m start (stop + 1))
  | "A" -> invalid 35 11
  | _ -> deliver t m f

let handle t m (f @ local) =
  let dup = identify t m in
  let seq = m.seq and opening = t.state = Logging_on in
  let named = M.is m 49 t.target && M.is m 56 t.sender in
  (* A SequenceReset that isn't a gap fill counts whatever its number. *)
  let reset = m.kind = "4" && (not (M.has m 123) || M.is m 123 "N") in
  let early = seq > t.expected && not reset in
  if opening && t.accept && not (named && m.kind = "A") then over t "Logon refused"
  else if not (M.is m 8 t.version_str) then hang_up t "Incorrect BeginString"
  else if opening && m.kind = "5" then farewell t m ~early:false
  else if opening && m.kind <> "A" then hang_up t "Expected Logon"
  else if seq < 0 || seq = max_int then hang_up t "Invalid MsgSeqNum"
  else if opening && not (agreed t m) then hang_up t "ResetSeqNumFlag mismatch"
  else if seq < t.expected && not reset then begin
    if not dup then
      hang_up t (Printf.sprintf "MsgSeqNum too low, expecting %d but received %d" t.expected seq)
  end else begin
    let before = t.expected in
    if early then t.highest <- Int.max t.highest seq
    else if not reset then progress t (seq + 1);
    (match
       if not named then invalid (if M.is m 49 t.target then 56 else 49) 9;
       check_fields m;
       if m.kind = "" then invalid 35 11;
       check_time t m ~dup;
       act t m ~dup ~early f
     with
     | () -> ()
     | exception M.Invalid { tag; reason } ->
         reject t m tag reason;
         if reason = 9 || reason = 10 || opening then begin
           (* We never had it, so it can come again once this is put right. *)
           t.expected <- before;
           if reason = 9 then hang_up t "CompID problem"
           else if reason = 10 then hang_up t "SendingTime accuracy problem"
           else over t "Invalid Logon"
         end);
    if early && (t.expected > t.asked || due t t.retry) then
      match t.state with
      | Ready | Logging_out -> ask t
      | Off | Logging_on | Over -> ()
  end

let rec consume t (f @ local) =
  let c = t.input in
  if t.state = Over then (restart c 0; t.limit <- 0)
  else if c.start < t.limit then
    match frame c t.limit with
    | More -> ()
    | Damaged -> consume t f
    | Lost ->
        let reason = "Damaged message with data in it" in
        if t.accept && t.state = Logging_on then over t reason else hang_up t reason;
        consume t f
    | Complete ->
        t.heard <- t.now; t.testing <- false;
        match handle t c.m f with
        | () -> dealt_with t; consume t f
        | exception e -> dealt_with t; t.left <- true; raise e

and dealt_with t =
  restart t.input t.input.pos;
  if t.state = Logging_out && t.expected > t.last then finish t t.reason

(* Make room to read into, moving what is left to the front. *)
let make_room t =
  let c = t.input in
  if c.start = t.limit then (restart c 0; t.limit <- 0)
  else if t.limit = size c.m.buf then begin
    let n = t.limit - c.start in
    let buf = if c.start = 0 then Bytes.create (2*n) else c.m.buf in
    Bytes.blit c.m.buf c.start buf 0 n;
    c.m.buf <- buf; restart c 0; t.limit <- n
  end

let receive t ~now (read @ local) (f @ local) =
  outside t;
  if t.state = Off then invalid_arg "Session.receive: not connected";
  if t.receiving then invalid_arg "Session.receive: already receiving";
  let n =
    if t.left then -1 else begin
      make_room t;
      let buf = t.input.m.buf in
      let room = size buf - t.limit in
      t.inside <- true;
      let n =
        match read buf t.limit room with
        | n -> t.inside <- false; n
        | exception e -> t.inside <- false; raise e
      in
      if n < 0 || n > room then invalid_arg "Session.receive: read returned a wrong count";
      t.limit <- t.limit + n;
      n
    end
  in
  advance t now;
  t.left <- false; t.receiving <- true;
  (match consume t f with
   | () -> t.receiving <- false
   | exception e -> t.receiving <- false; raise e);
  if n = 0 then disconnected t

let transfer t off stop (write @ local) =
  if off >= stop then off else
  let n = call t (fun () -> write t.out.bytes off (stop - off)) in
  if n < 0 || n > stop - off then invalid_arg "Session: write returned a wrong count";
  off + n

let save t (write @ local) =
  outside t;
  t.saving <- true;
  t.saved <- transfer t t.saved t.used write

let flush t (write @ local) =
  outside t;
  t.flushed <- transfer t t.flushed (if t.saving then t.saved else t.used) write

(* {1 Time} *)

(* When to ask if they are there, or give up on them if we have. *)
let silence t = after (after t.heard (interval t)) (interval t / 5)
let quiet t = after t.spoke (interval t)

let[@zero_alloc] tick_at t =
  match t.state with
  | Off | Over -> max_int
  | Logging_on -> silence t
  | Logging_out -> t.deadline
  | Ready -> Int.min (silence t) (Int.min t.retry (quiet t))

let tick t ~now =
  outside t;
  advance t now;
  match t.state with
  | Off | Over -> ()
  | Logging_on -> if due t (silence t) then over t "Logon timeout"
  | Logging_out -> if due t t.deadline then finish t "Logout timeout"
  | Ready when t.testing && due t (silence t) -> hang_up t "TestRequest timeout"
  | Ready ->
      if due t t.retry then ask t;
      if due t (silence t) then begin
        emit t "1" (fun w -> integer w 112 t.next);
        t.heard <- t.now; t.testing <- true
      end else if due t (quiet t) then emit t "0" nothing

(* {1 Starting again after a crash} *)

(* Go through the messages from [off] on, and return where the last whole one
   stops. *)
let rec load t c off =
  let bytes = c.m.buf in
  restart c off;
  let there = Int.min (size bytes - off) (length t.prefix) in
  if not (matches bytes off t.prefix there) then invalid 0 0;
  match if off = size bytes then More else frame c (size bytes) with
  | More -> off
  | Damaged | Lost -> invalid 0 0
  | Complete ->
      let m = c.m in
      let dup = identify t m in
      if not (M.is m 49 t.sender && M.is m 56 t.target) then invalid 0 0;
      if not dup then begin
        let stop = body t m in
        let start = stop - length t.header in
        if m.seq <> t.next || stop > c.pos - 7 || not (matches bytes start t.header (stop - start))
        then invalid 0 0;
        if t.next = Array.length t.index then
          t.index <- Grow.ints_keep t.index (2 * t.next) ~fill:0;
        t.index.(t.next) <- off;
        t.next <- t.next + 1
      end;
      ignore (M.time m 52 : int);
      load t c c.pos

let restore t ~sent ~expected =
  outside t;
  if t.state <> Off || t.used > 0 || t.expected > 1 then
    invalid_arg "Session.restore: already used";
  if expected < 1 then invalid_arg "Session.restore: numbers start from 1";
  let bytes = Bytes.of_string sent in
  match load t (cursor bytes) 0 with
  | exception M.Invalid _ ->
      t.next <- 1;
      invalid_arg "Session.restore: not what this session sent"
  | kept ->
      t.out.bytes <- bytes;
      t.used <- kept; t.saved <- kept; t.flushed <- kept;
      t.expected <- expected; t.saving <- true;
      kept
