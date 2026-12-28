open Fix
open Session

let now = 1_700_000_000_000_000_000
let make sender target = create Fix44 ~sender ~target ~resend:(fun _ -> false)
let desk = make "DESK" "EXCH"
let exchange = make "EXCH" "DESK"
let none (_ @ local) = assert false
let move a b f =
  flush a (fun src i n ->
    receive b ~now (fun buf off size -> assert (n <= size); Bytes.blit src i buf off n; n) f;
    n)

let start () =
  disconnected desk; disconnected exchange;
  connected ~reset:true desk ~now; accepted ~reset:true exchange ~now;
  move desk exchange none; move exchange desk none

let order (w @ local) =
  Writer.string w 11 "12345678"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.time w 60 now; Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

let report (w @ local) =
  Writer.string w 37 "91234567"; Writer.string w 17 "10000001";
  Writer.char w 150 'F'; Writer.char w 39 '2'; Writer.int w 151 0;
  Writer.int w 14 100; Writer.scaled w 6 10125 ~places:2;
  Writer.scaled w 31 10125 ~places:2; Writer.int w 32 100; order w

let read (m @ local) =
  if Message.char m 150 <> 'F' || Message.int m 11 <> 12345678 || Message.char m 54 <> '1' ||
     Message.scaled m 31 ~places:2 <> 10125 || Message.int m 32 <> 100 || Message.int m 151 <> 0
  then failwith "ExecutionReport"

(* Reset outside the timed batch so the journal is warm and bounded. *)
let batch = 1000
let measure name prepare step =
  let elapsed = ref 0. and words = ref 0. in
  for run = 0 to 1000 do
    start (); prepare ();
    let before = Gc.minor_words () and start = Unix.gettimeofday () in
    for _ = 1 to batch do step () done;
    let time = Unix.gettimeofday () -. start and allocated = Gc.minor_words () -. before in
    if run > 0 then (elapsed := !elapsed +. time; words := !words +. allocated)
  done;
  Printf.printf "%-32s %8.1f ns/op  %.5f minor words/op\n%!" name
    (!elapsed *. 1000.) (!words /. 1e6)

let () =
  start ();
  let replies = Array.init batch (fun _ ->
    ignore (send exchange ~now "8" report : int);
    let buf = Bytes.create (unsent exchange) in
    flush exchange (fun b off n -> Bytes.blit b off buf 0 n; n);
    buf)
  in
  let i = ref 0 in
  let incoming b off _ =
    let src = replies.(!i) in incr i;
    let n = Bytes.length src in Bytes.blit src 0 b off n; n
  in
  measure "Receive ExecutionReport" (fun () -> i := 0) (fun () -> receive desk ~now incoming read);
  measure "Send NewOrderSingle" (fun () -> ()) (fun () -> ignore (send desk ~now "D" order : int))
