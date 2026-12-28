open Fix
open Session

let peer = Sys.argv.(1)
let spec = Sys.argv.(2)
let dir = Sys.argv.(3)
let version = Sys.argv.(4)
let initiate = Sys.argv.(5) = "initiator"
let case = Sys.argv.(6)
let now () = int_of_float (Unix.gettimeofday () *. 1e9)
let check ok message = if not ok then failwith message
let address port = Unix.ADDR_INET (Unix.inet_addr_loopback, port)

let make () =
  let v = match version with
    | "FIX.4.2" -> Fix42 | "FIX.4.4" -> Fix44 | _ -> Fixt "9"
  in
  create v ~sender:"ML" ~target:"GO" ~heartbeat:(if case = "idle" then 1 else 30)
    ~resend:(fun _ -> case <> "gap")

let order t id =
  let now = now () in
  ignore (send t ~now "D" (fun w ->
    Writer.int w 11 id;
    if id mod 10 = 0 then begin
      Writer.int w 78 2;
      Writer.string w 79 "left"; Writer.int w 80 50;
      Writer.string w 79 "right"; Writer.int w 80 50
    end;
    Writer.int w 21 1; Writer.string w 55 "ABC"; Writer.int w 54 1;
    Writer.time w 60 now; Writer.int w 38 100; Writer.int w 40 1) : int)

let reports = ref 0
let news = ref false
let rejected = ref false

let incoming (m @ local) =
  let module M = Message in
  match M.kind m with
  | "8" ->
      incr reports;
      let id = !reports in
      let replay = id > 10 && id <= 20 && List.mem case ["cut"; "restore"; "gap"] in
      check (M.int m 11 = id && M.int m 17 = id && M.int m 37 = id
             && M.again m = replay && M.is m 43 "Y" = replay && M.has m 122 = replay)
        (Printf.sprintf "expected report %d, replay=%b, got %s" id replay (M.to_string m))
  | "B" when case = "traffic" && not !news ->
      let lines = ref [] in
      M.group m 33 ~tags:[|58|] (fun line -> lines := M.string line 58 :: !lines);
      check (!lines = ["two"; "one"] && M.is m 96 "a\001b\001c") "bad News";
      news := true
  | "3" when case = "peer-bad-id" && not !rejected ->
      check (M.int m 373 = 9 && M.int m 45 = 2 && M.is m 58 "CompID problem")
        "wrong Reject";
      rejected := true
  | _ -> failwith (M.to_string m)

let journal = dir ^ "/sent"
let open_journal () = Unix.openfile journal [O_CREAT; O_RDWR; O_CLOEXEC] 0o600
let file = ref (open_journal ())
let last_read = ref 0
let probe = ref 0

let persist t =
  save t (fun bytes off len ->
    if case = "idle" then begin
      let fields = String.split_on_char '\001' (Bytes.sub_string bytes off len) in
      if List.mem "35=1" fields then probe := now ()
    end;
    check (Unix.lseek !file off SEEK_SET = off) "seek";
    Unix.write !file bytes off len)

let tear t =
  Out_channel.with_open_text (dir ^ "/received") (fun ch ->
    Printf.fprintf ch "%d %d\n" (expected t) !reports);
  order t 21;
  save t (fun bytes off _ -> Unix.write !file bytes off 15);
  Unix.close !file;
  reports := 0

let recover () =
  let t = make () in
  let sent = In_channel.with_open_bin journal In_channel.input_all in
  let received = In_channel.with_open_text (dir ^ "/received") input_line in
  let expected, count = Scanf.sscanf received "%d %d" (fun n c -> n, c) in
  reports := count;
  let length = restore t ~sent ~expected in
  check (length = String.length sent - 15 && next t = 22) "wrong recovery offset or number";
  file := open_journal ();
  Unix.ftruncate !file length;
  t

(* Use the session's own deadline even when neither socket is ready. *)
let pump fd t done_ =
  while unsent t > 0 || not (done_ ()) do
    check (state t <> Off && (state t <> Over || unsent t > 0))
      ("unexpected disconnect: " ^ reason t);
    persist t;
    let read = if state t = Over then [] else [fd] in
    let write = if unsent t > 0 then [fd] else [] in
    let timeout = min 12. (max 0. (float (tick_at t - now ()) /. 1e9)) in
    let readable, writable, _ = Unix.select read write [] timeout in
    if writable <> [] then flush t (Unix.write fd);
    if readable <> [] then begin
      last_read := now ();
      receive t ~now:!last_read (Unix.read fd) incoming
    end;
    let time = now () in
    if time >= tick_at t then tick t ~now:time
  done

let idle pid fd t =
  let start = now () in
  pump fd t (fun () -> now () - start >= 4_000_000_000);
  check (state t = Ready && expected t >= 5 && next t >= 5 && !probe = 0)
    "missing heartbeat or early TestRequest";
  Unix.kill pid Sys.sigstop;
  ignore (Unix.waitpid [WUNTRACED] pid);
  pump fd t (fun () -> state t = Over);
  (* Allow scheduling and the time between tick and save. *)
  let on_time elapsed = elapsed >= 1_190_000_000 && elapsed < 1_500_000_000 in
  check (reason t = "TestRequest timeout" && on_time (!probe - !last_read)
         && on_time (now () - !probe)) "wrong TestRequest or timeout"

let run pid events commands connect =
  let event wanted =
    let got = input_line events in
    if got <> wanted then failwith ("expected " ^ wanted ^ ", got " ^ got)
  in
  let logon ?(reset=false) t =
    let fd = connect () in
    if reset then begin
      Unix.rename journal (journal ^ ".old");
      Unix.close !file;
      file := open_journal ()
    end;
    (if initiate then connected else accepted) ~reset t ~now:(now ());
    pump fd t (fun () -> state t = Ready);
    event "up";
    fd
  in
  let close fd t count =
    Unix.close fd;
    disconnected t;
    event ("down " ^ string_of_int count)
  in
  let finish fd t count =
    pump fd t (fun () -> state t = Over);
    if not (String.starts_with ~prefix:"peer-" case) then event "logout";
    check (!reports = count) "wrong number of reports";
    close fd t count
  in
  let clean fd t count =
    logout t ~now:(now ()) "";
    finish fd t count;
    check (reason t = "") "unclean Logout"
  in
  let trade fd t first last =
    for id = first to last do order t id done;
    pump fd t (fun () -> !reports = last)
  in
  let t = make () in
  let fd = logon t in
  match case with
  | "traffic" ->
      trade fd t 1 1000;
      pump fd t (fun () -> !news);
      clean fd t 1000
  | "cut" | "gap" | "restore" ->
      trade fd t 1 10;
      (* Both stores have 11..20, but neither side gets a whole message. *)
      for id = 11 to 20 do order t id done;
      persist t;
      flush t (fun b off _ -> Unix.write fd b off 15);
      output_string commands "burst\n"; Stdlib.flush commands;
      event "sent";
      let ready, _, _ = Unix.select [fd] [] [] 3. in
      check (ready <> [] && Unix.read fd (Bytes.create 1) 0 1 = 1) "no return traffic";
      if case = "restore" then tear t;
      close fd t 10;
      let t = if case = "restore" then recover () else t in
      let fd = logon t in
      (* The gap fill also covers Logon #22 and ResendRequest #23. *)
      pump fd t (fun () -> !reports = 20 && expected t = 24);
      trade fd t 21 30;
      clean fd t 30
  | "reset" ->
      trade fd t 1 10;
      clean fd t 10;
      let fd = logon ~reset:true t in
      check (next t = 2 && expected t = 2) "did not restart at 1";
      trade fd t 11 20;
      clean fd t 20
  | "idle" -> idle pid fd t
  | "bad-id" | "low" ->
      order t 1;
      pump fd t (fun () -> state t = Over);
      let why = if case = "bad-id" then "CompID problem"
        else "MsgSeqNum too low, expecting 2 but received 1" in
      (* Neither counts. *)
      check (reason t = why && expected t = 2) "wrong reason or expected number";
      event "logout";
      close fd t 1
  | "peer-bad-id" | "peer-low" ->
      order t 1;
      persist t;
      (* Swap the letters of our name (same checksum), or send #2 twice. *)
      flush t (fun b off len ->
        let bytes = Bytes.sub b off len in
        if case = "peer-bad-id" then begin
          let i = Bytes.index bytes 'M' in
          Bytes.set bytes i 'L'; Bytes.set bytes (i+1) 'M'
        end;
        let write () = check (Unix.write fd bytes 0 len = len) "short order" in
        write ();
        if case = "peer-low" then write ();
        len);
      let count = if case = "peer-bad-id" then 0 else 1 in
      finish fd t count;
      (* QuickFIX puts the CompID reason on Reject and leaves Logout empty. *)
      check (if count = 0 then !rejected && reason t = ""
             else reason t = "MsgSeqNum too low, expecting 3 but received 2")
        "wrong QuickFIX reason"
  | _ -> failwith "unknown case"

let () =
  Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
  let socket () = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  let listener = socket () in
  let port =
    if initiate then "0"
    else begin
      Unix.bind listener (address 0);
      Unix.listen listener 1;
      match Unix.getsockname listener with
      | ADDR_INET (_, port) -> string_of_int port
      | _ -> assert false
    end
  in
  let input, commands = Unix.pipe ~cloexec:true () in
  let events, output = Unix.pipe ~cloexec:true () in
  let args = [|peer; version; case; port; dir; spec|] in
  let pid = Unix.create_process peer args input output Unix.stderr in
  let signals = [Sys.sigint; Sys.sigterm; Sys.sighup; Sys.sigalrm] in
  let stop () =
    ignore (Unix.sigprocmask SIG_BLOCK signals);
    Unix.kill pid Sys.sigkill;
    ignore (Unix.waitpid [] pid)
  in
  (* An exception from a signal handler can bypass Fun.protect. The peer
     may be stopped, so closing the command pipe alone cannot free it. *)
  let interrupt _ =
    stop ();
    prerr_endline "interrupted or timed out";
    Unix._exit 2
  in
  Fun.protect ~finally:stop (fun () ->
    List.iter (fun signal -> Sys.Safe.set_signal signal (Signal_handle interrupt)) signals;
    ignore (Unix.alarm 12);
    Unix.close input; Unix.close output;
    let events = Unix.in_channel_of_descr events in
    let port = int_of_string (input_line events) in
    let connect () =
      if initiate then begin
        let fd = socket () in
        Unix.connect fd (address port); fd
      end else fst (Unix.accept listener)
    in
    run pid events (Unix.out_channel_of_descr commands) connect)
