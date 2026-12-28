open Wire
module M = Message

type version = Fix42 | Fix44 | Fixt of string
type state = Off | Logging_on | Ready | Logging_out | Over
type t = {
  prefix : string; version : version; sender : string; target : string; header : string;
  heartbeat : int; logon : Writer.t @ local -> unit; resend : M.t @ local -> bool;
  input : cursor; replay : cursor; mutable limit : int; mutable receiving : bool; mutable fresh : bool;
  kinds : string array; mutable longer : string list;
  out : writer; mutable used : int; mutable flushed : int; mutable saved : int;
  mutable saving : bool; mutable writing : bool; mutable index : int array; mutable next : int;
  mutable state : state; mutable reason : string; mutable accept : bool; mutable reset : bool;
  mutable expected : int; mutable highest : int; mutable asked : int; mutable retry : int;
  mutable now : int; mutable beat : int; mutable last : int; mutable heard : int;
  mutable testing : bool; mutable deadline : int;
}

let[@zero_alloc] state t = t.state
let[@zero_alloc] next t = t.next
let[@zero_alloc] expected t = t.expected
let[@zero_alloc] unsent t = t.used - t.flushed
let reason t = t.reason
let version = function Fix42 -> "FIX.4.2" | Fix44 -> "FIX.4.4" | Fixt _ -> "FIXT.1.1"
let admin = function "0" | "1" | "2" | "3" | "4" | "5" | "A" -> true | _ -> false
let empty (_ @ local) = ()
let interval t = if t.beat > max_int / 1_000_000_000 then max_int else t.beat * 1_000_000_000
let after now n = if now > max_int - n then max_int else now + n
(* Rounding min_int down to milliseconds would put 52 outside the range
   that can be read back from the journal. *)
let earliest = min_int / 1_000_000 * 1_000_000
let advance t now = t.now <- max earliest (max now t.now)

let create ?(heartbeat=30) ?(header="") ?(logon=empty) v ~sender ~target ~resend =
  if heartbeat < 1 then invalid_arg "FIX: heartbeat";
  check sender; check target;
  (match v with Fixt id -> check id | _ -> ());
  let c = cursor (Bytes.of_string header) in
  while c.pos < length header do
    if not (read_field c (length header)) then invalid_arg "FIX: incomplete header";
    let i = c.m.stop-3 in
    check_tag c.m.fields.(i);
    if c.m.fields.(i+1) = c.m.fields.(i+2) then invalid_arg "FIX: empty header field"
  done;
  { prefix = "8=" ^ version v ^ "\0019="; version = v; sender; target; header; heartbeat; logon;
    resend; input = cursor (Bytes.create 8192); replay = cursor (Bytes.create 0); limit = 0;
    receiving = false; fresh = true; kinds = Array.init 256 (fun i -> String.make 1 (Char.chr i)); longer = [];
    out = { bytes = Bytes.create 8192; pos = 0 }; used = 0; flushed = 0; saved = 0;
    saving = false; writing = false; index = Grow.ints 128; next = 1; state = Off;
    reason = ""; accept = false; reset = false; expected = 1; highest = 0; asked = 0;
    retry = max_int; now = min_int; beat = heartbeat; last = 0; heard = 0;
    testing = false; deadline = max_int }

let identify t m =
  let a = m.fields.(7) and n = m.fields.(8) - m.fields.(7) in
  let rec lookup = function
    | [] -> let s = M.string m 35 in t.longer <- s :: t.longer; s
    | s :: more -> if M.is m 35 s then s else lookup more
  in
  m.kind <- (if n = 1 then t.kinds.(code (get m.buf a)) else lookup t.longer);
  m.again <- M.is m 43 "Y" || M.is m 97 "Y";
  m.seq <- M.int m 34

let index t off =
  if t.next = Array.length t.index then
    t.index <- Grow.ints_keep t.index (2*t.next) ~fill:0;
  t.index.(t.next) <- off; t.next <- t.next+1

(* Only [used] bytes are committed. A failed writer leaves its scratch
   after that point. Six digits suffice for any permitted BodyLength. *)
let queue t seq kind original (f : (Writer.t @ local -> unit) @ local) =
  if t.writing then invalid_arg "FIX: recursive write";
  let w = t.out in
  w.pos <- t.used; text w t.prefix;
  let len = w.pos in
  reserve w 7; w.pos <- len+7;
  field w 35 kind; field w 49 t.sender; field w 56 t.target; integer w 34 seq;
  if seq <> t.next then (field w 43 "Y"; timestamp w 122 original);
  timestamp w 52 t.now; text w t.header;
  t.writing <- true;
  (try f w with e -> t.writing <- false; raise e);
  t.writing <- false;
  let n = w.pos - len - 7 in
  w.pos <- len; number w n; finish w;
  (* Leave room for PossDupFlag and OrigSendingTime on a replay. *)
  let extra = if seq = t.next && (kind = "3" || not (admin kind)) then 31 else 0 in
  if w.pos + n + 7 + extra - t.used > 1_000_000 then invalid_arg "FIX: too long";
  Bytes.blit w.bytes (len+7) w.bytes w.pos n; w.pos <- w.pos+n;
  let sum = checksum w.bytes t.used w.pos in
  tag w 10; digits w sum 3; finish w;
  if seq = t.next then index t t.used;
  t.used <- w.pos; t.last <- t.now; t.fresh <- false

let emit t kind (f @ local) = queue t t.next kind 0 f
let send t ~now kind (f @ local) =
  if t.state <> Ready || admin kind then invalid_arg "FIX: send";
  check kind; advance t now;
  let n = t.next in emit t kind f; n

let transfer t off stop (write @ local) =
  if off >= stop then off else
  let n = write t.out.bytes off (stop-off) in
  if n < 0 || n > stop-off then invalid_arg "FIX: write count";
  off+n

let save t (write @ local) =
  t.saving <- true; t.saved <- transfer t t.saved t.used write
let flush t (write @ local) =
  t.flushed <- transfer t t.flushed (if t.saving then t.saved else t.used) write

let logon t =
  emit t "A" (fun w ->
    integer w 98 0; integer w 108 t.beat;
    if t.reset then field w 141 "Y";
    (match t.version with Fixt id -> field w 1137 id | _ -> ());
    t.logon w)

let start t now accept reset =
  if t.state <> Off then invalid_arg "FIX: connected";
  advance t now;
  if reset then (t.next <- 1; t.expected <- 1; t.used <- 0; t.saved <- 0; t.flushed <- 0);
  t.accept <- accept; t.reset <- reset; t.beat <- t.heartbeat;
  t.last <- t.now; t.heard <- t.now; t.testing <- false;
  t.highest <- 0; t.asked <- 0; t.retry <- max_int;
  if not accept then logon t;
  t.state <- Logging_on

let accepted ?(reset=false) t ~now = start t now true reset
let connected ?(reset=false) t ~now = start t now false reset
let disconnected t = t.state <- Off; t.flushed <- t.used; reset t.input 0; t.limit <- 0
let over t reason = t.state <- Over; t.reason <- reason
let goodbye t s = emit t "5" (fun w -> if s <> "" then Writer.string w 58 s)
let hang t s = goodbye t s; over t s
let logout t ~now s =
  if t.state = Ready || t.state = Logging_on then begin
    advance t now; goodbye t s; t.state <- Logging_out; t.deadline <- after t.now 10_000_000_000
  end

let invalid tag reason = raise (M.Invalid { tag; reason })
let reject t m tag reason =
  emit t "3" (fun w ->
    integer w 45 m.seq; integer w 371 tag;
    if m.kind <> "" then field w 372 m.kind;
    integer w 373 reason)

(* The fixed header ends at SendingTime on originals and replays alike. *)
let body t m = m.fields.(find m 52 0 + 2) + 1 + length t.header

let copy_fields w m a stop =
  let n = stop-a in
  reserve w n; Bytes.blit m.buf a w.bytes w.pos n; w.pos <- w.pos+n

let original t n =
  let c = t.replay in
  c.m.buf <- t.out.bytes; reset c t.index.(n);
  if frame c t.used <> Complete then invalid_arg "FIX: corrupt journal";
  identify t c.m; c.m.sent <- M.time c.m 52; c.m

let answer t m =
  let first = M.int m 7 and last = M.int m 16 in
  if first < 1 || first >= t.next then invalid 7 5;
  if last <> 0 && last < first then invalid 16 5;
  let stop = if last = 0 || last >= t.next then t.next else last+1 in
  let local_ gap = ref first in
  let local_ fill until =
    if !gap < until then queue t !gap "4" t.now (fun w -> field w 123 "Y"; integer w 36 until)
  in
  for n = first to stop-1 do
    let old = original t n in
    if old.kind = "3" || (not (admin old.kind) && t.resend old) then begin
      fill n; gap := n+1;
      queue t n old.kind old.sent (fun w -> copy_fields w old (body t old) (t.replay.pos-7))
    end
  done;
  fill stop; t.replay.m.buf <- t.input.m.buf

(* [asked] is fixed for the life of a request. Later high numbers can be
   covered by the same reply. Allow another request if progress stalls. *)
let request t =
  emit t "2" (fun w -> integer w 7 t.expected; integer w 16 0);
  t.asked <- t.highest; t.retry <- after t.now (interval t)

let progress t n =
  if n <> t.expected then t.retry <- (if n > t.highest then max_int else after t.now (interval t));
  t.expected <- n

let check_fields m =
  let i = ref 0 in
  while !i < m.stop do
    let k = m.fields.(!i) in
    if k <= 0 then invalid 0 0;
    if m.fields.(!i+1) = m.fields.(!i+2) then invalid k 4;
    i := !i + 3
  done

let check_time t m dup =
  m.sent <- (try M.time m 52 with M.Invalid {reason; _} -> invalid 52 (if reason=1 then 1 else 6));
  if after t.now 120_000_000_000 < m.sent || after m.sent 120_000_000_000 < t.now then invalid 52 10;
  if dup && M.time m 122 > m.sent then invalid 122 10

exception Pause
let deliver t m (f : (M.t @ local -> unit) @ local) =
  try f m with M.Invalid { tag; reason } -> reject t m tag reason; raise Pause

let dispatch t m dup high (f @ local) =
  match m.kind with
  | "A" when t.state = Logging_on ->
      if t.reset && m.seq <> 1 ||
         (M.is m 141 "Y" <> t.reset && not (t.reset && not t.accept && m.seq = 1))
      then hang t "ResetSeqNumFlag mismatch"
      else begin
        if t.accept then begin
          let n = M.int m 108 in
          if n < 1 then invalid 108 5;
          t.beat <- n; logon t
        end;
        t.state <- Ready
      end
  | "5" when not dup ->
      if t.state = Ready then goodbye t "";
      over t (if M.has m 58 then M.string m 58 else "")
  | "2" when not dup -> answer t m
  | _ when high -> ()
  | "4" -> let n = M.int m 36 in if n < t.expected then invalid 36 5; progress t n
  | "3" -> deliver t m f
  | k when dup && admin k -> ()
  | "A" -> invalid 35 11
  | "0" -> ()
  | "1" ->
      let i = find m 112 0 in
      if i < 0 then invalid 112 1;
      emit t "0" (fun w -> tag w 112; copy_fields w m m.fields.(i+1) (m.fields.(i+2)+1))
  | _ -> deliver t m f

let handle t m (f @ local) =
  let opening = t.state = Logging_on in
  let names = M.is m 49 t.target && M.is m 56 t.sender in
  let dup = M.is m 43 "Y" in
  let reset = M.is m 35 "4" && not (M.is m 123 "Y") in
  let seq = try identify t m; m.seq with M.Invalid _ -> 0 in
  let high = seq > t.expected && not reset in
  if opening && t.accept && (not names || m.kind <> "A") then over t "Logon refused"
  else if not (M.is m 8 (version t.version)) then hang t "Incorrect BeginString"
  else if opening && m.kind <> "A" && m.kind <> "5" then hang t "Expected Logon"
  else if seq <= 0 then hang t "Invalid MsgSeqNum"
  else if seq < t.expected && not reset then begin
    if not dup then hang t (Printf.sprintf "MsgSeqNum too low, expecting %d but received %d" t.expected seq)
  end else if seq = max_int && seq = t.expected && not reset then hang t "MsgSeqNum exhausted"
  else begin
    if not high && not reset then progress t (seq+1);
    if high then t.highest <- max t.highest seq;
    (try
       if not names then invalid (if M.is m 49 t.target then 56 else 49) 9;
       check_fields m; check_time t m dup;
       dispatch t m dup high f
     with M.Invalid { tag; reason } ->
       reject t m tag reason;
       if reason = 9 then hang t "CompID problem"
       else if reason = 10 then hang t "SendingTime accuracy problem"
       else if opening then over t "Invalid Logon");
    if high && t.state = Ready && t.expected > t.asked then request t
  end

let rec consume t (f @ local) =
  let c = t.input in
  if t.state <> Over && c.start < t.limit then
    match frame c t.limit with
    | More -> ()
    | Damaged -> consume t f
    | Complete ->
        (match handle t c.m f with
         | () -> reset c c.pos; consume t f
         | exception Pause -> reset c c.pos
         | exception e -> reset c c.pos; raise e)

let receive t ~now (read @ local) (f @ local) =
  if t.state = Off || t.receiving then invalid_arg "FIX: receive";
  let c = t.input in
  if c.start = t.limit then (reset c 0; t.limit <- 0);
  if t.limit = size c.m.buf then begin
    let n = t.limit - c.start in
    let b = if c.start = 0 then Bytes.create (2*n) else c.m.buf in
    Bytes.blit c.m.buf c.start b 0 n;
    c.m.buf <- b; t.limit <- n; reset c 0
  end;
  let room = size c.m.buf - t.limit in
  let n = read c.m.buf t.limit room in
  if n < 0 || n > room then invalid_arg "FIX: read count";
  if n > 0 then t.fresh <- false;
  advance t now; t.limit <- t.limit+n; t.heard <- t.now; t.testing <- false;
  t.receiving <- true;
  (try consume t f with e -> t.receiving <- false; raise e);
  t.receiving <- false;
  if n = 0 then disconnected t

let silence t = after (after t.heard (interval t)) (interval t / 5)
let[@zero_alloc] tick_at t =
  match t.state with
  | Off | Over -> max_int
  | Logging_out -> t.deadline
  | Logging_on -> silence t
  | Ready -> Int.min (silence t) (Int.min t.retry (after t.last (interval t)))

let tick t ~now =
  advance t now;
  let due at = at <> max_int && t.now >= at in
  match t.state with
  | Logging_out when due t.deadline -> over t "Logout timeout"
  | Logging_on when due (silence t) -> over t "Logon timeout"
  | Ready ->
      if due (silence t) && t.testing then hang t "TestRequest timeout"
      else begin
        if due t.retry && t.expected <= t.highest then request t;
        if due (silence t) then begin
          emit t "1" (fun w -> integer w 112 t.next); t.heard <- t.now; t.testing <- true
        end else if due (after t.last (interval t)) then emit t "0" empty
      end
  | _ -> ()

let bad () = invalid_arg "FIX: invalid journal"
let restore t ~sent ~expected =
  if t.state <> Off || not t.fresh || expected < 1 then bad ();
  let b = Bytes.of_string sent in
  let c = cursor b in
  t.out.bytes <- b;
  let rec load off =
    if off < size b then begin
      if not (matches b off t.prefix (min (size b-off) (length t.prefix)-1)) then bad ();
      reset c off;
      match frame c (size b) with
      | More ->
          let a = off + length t.prefix in
          if c.m.stop >= 6 then begin
            let z = c.m.fields.(5) in
            let n = unsigned b a z in
            if n < 1 || n > 1_000_000 || size b - z >= n+8 then bad ()
          end else if size b > a && unsigned b a (size b) < 0 then bad ()
      | Damaged -> bad ()
      | Complete ->
          let m = c.m in
          check_fields m; identify t m;
          let dup = M.is m 43 "Y" in
          if m.stop < (if dup then 30 else 24) ||
             not (M.is m 49 t.sender && M.is m 56 t.target) ||
             m.fields.(9) <> 49 || m.fields.(12) <> 56 || m.fields.(15) <> 34 ||
             m.fields.(if dup then 24 else 18) <> 52 then bad ();
          let a = body t m and len = length t.header in
          if a > c.pos-7 || not (matches b (a-len) t.header (len-1)) then bad ();
          let time = M.time m 52 in
          if time < t.now then bad ();
          if dup then begin
            if m.seq < 1 || m.seq >= t.next || m.fields.(18) <> 43 || m.fields.(21) <> 122 ||
               M.time m 122 > time then bad ();
            if m.kind = "4" then begin
              let n = M.int m 36 in
              if not (M.is m 123 "Y") || n <= m.seq || n > t.next then bad ()
            end else begin
              let old = original t m.seq in
              let start = body t old in
              if old.kind <> m.kind || (admin m.kind && m.kind <> "3") ||
                 old.sent <> M.time m 122 || t.replay.pos-start <> c.pos-a then bad ();
              for i = 0 to c.pos-a-8 do if get b (start+i) <> get b (a+i) then bad () done
            end
          end else begin
            if m.seq <> t.next || M.has m 43 || M.has m 122 || m.kind = "4" then bad ();
            index t off
          end;
          t.used <- c.pos; t.now <- max t.now time; load c.pos
    end
  in
  (try load 0 with M.Invalid _ | Invalid_argument _ ->
     t.used <- 0; t.next <- 1; t.now <- min_int; bad ());
  t.fresh <- false; t.saved <- t.used; t.flushed <- t.used; t.expected <- expected
