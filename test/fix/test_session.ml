open Fix
open Session

let order (w @ local) =
  Writer.string w 11 "42"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

let trade s ~now =
  if state s = Ready then ignore (send s ~now "D" order : int)

let now = 1_700_000_000_000_000_000
let take b off len = Bytes.sub_string b off len
let pipe ?(chunk=max_int) a b f =
  while unsent a > 0 do
    flush a (fun src i n ->
      let took = ref 0 in
      receive b ~now (fun buf off size ->
        took := min n (min chunk size); Bytes.blit src i buf off !took; !took) f;
      !took)
  done

let none (_ @ local) = assert false
let join a b =
  connected a ~now; accepted b ~now;
  pipe ~chunk:1 a b none; pipe ~chunk:1 b a none;
  assert (state a = Ready && state b = Ready)

let make sender target = create Fix44 ~sender ~target ~resend:(fun _ -> true)
let () =
  let a = make "A" "B" and b = make "B" "A" in
  join a b; trade a ~now;
  pipe a b (fun m ->
    assert (Message.kind m = "D" && Message.scaled m 44 ~places:2 = 10125);
    trade b ~now);
  pipe b a (fun m -> assert (Message.is m 11 "42"));
  let binary = "\0018=FIX.4.4\0019=100\00110=000\001\000" in
  let send_one () =
    ignore (send a ~now "AB" (fun w ->
      Writer.data w ~length:95 96 binary; Writer.int w 11 min_int;
      Writer.scaled w 44 max_int ~places:18; Writer.time w 60 (-1)) : int)
  in
  let read (m @ local) =
    assert (Message.kind m = "AB" && Message.string m 96 = binary);
    assert (Message.int m 11 = min_int && Message.scaled m 44 ~places:18 = max_int);
    assert (Message.time m 60 = -1_000_000)
  in
  send_one (); pipe ~chunk:1 a b read;
  send_one (); disconnected a; disconnected b; join a b;
  pipe b a none;
  pipe ~chunk:1 a b (fun m -> assert (Message.again m); read m);
  assert (expected b = next a);
  let journal = ref "" in
  save a (fun buf off len -> journal := take buf off len; len);
  let cut = make "A" "B" in
  let sent = String.sub !journal 0 (String.length !journal - 1) in
  assert (restore cut ~sent ~expected:(expected a) < String.length sent);
  assert (next cut = next a);
  let c = make "A" "B" in
  assert (restore c ~sent:!journal ~expected:(expected a) = String.length !journal);
  assert (next a = next c && unsent c = 0);
  disconnected b; join c b

(* Give the callbacks something to close over. *)
let () =
  let a = make "A" "B" and b = make "B" "A" in
  join a b;
  let step now =
    let seq = send a ~now "D" (fun w -> order w; Writer.time w 60 now) in
    flush a (fun src i n ->
      receive b ~now (fun buf j _ -> Bytes.blit src i buf j n; n)
        (fun m -> assert (Message.seq m = seq && Message.time m 60 = now));
      n);
    tick b ~now:(now + 36_000_000_000)
  in
  step now;
  let before = Gc.minor_words () in
  step (now + 36_000_000_000);
  let words = Gc.minor_words () -. before in
  if words > 2. then failwith (Printf.sprintf "allocated %.0f words" words)

let () =
  let a = make "A" "B" and b = make "B" "A" in
  join a b;
  trade a ~now; trade b ~now;
  disconnected a; disconnected b; join a b;
  let seen = ref 0 in
  let again (m @ local) = assert (Message.again m); incr seen in
  pipe a b again; pipe b a again; pipe a b again;
  assert (!seen = 2 && expected a = next b && expected b = next a);
  trade a ~now; trade a ~now;
  let buf = Bytes.create (unsent a) in
  flush a (fun b off n -> Bytes.blit b off buf 0 n; n);
  let deliver b i _ = let n = Bytes.length buf in Bytes.blit buf 0 b i n; n in
  (try receive b ~now deliver (fun _ -> raise Exit); assert false with Exit -> ());
  receive b ~now (fun _ _ _ -> assert false)
    (fun m -> assert (Message.seq m = next a - 1); incr seen);
  assert (!seen = 3 && state b = Ready)
