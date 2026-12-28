open Peer

type state = Waiting | Ready | Leaving | Over
type action =
  | Receive of fields
  | Damaged of string
  | Damaged_data of string
  | Bad_field of string * int
  | Wrong_version
  | Tick of int
  | Send of int
  | Logout

type t = {
  version : string;
  accepted : bool;
  reset : bool;
  mutable state : state;
  mutable expected : int;
  mutable high : int;
  mutable heartbeat : int;
  mutable now : int;
  mutable sent : fields list;
  mutable output : fields list;
  mutable given : fields list;
  mutable asked : int list;
  mutable last : int;
  mutable owed : bool;
}

let time t = Printf.sprintf "19700101-00:%02d:%02d.000" (t.now / 60) (t.now mod 60)
let next t = 1 + List.length t.sent
let queue t m = t.output <- t.output @ [m]
let send t kind body =
  let m = [35,kind; number 34 (next t); 49,"DESK"; 56,"VENUE"; 52,time t] @ body in
  t.sent <- t.sent @ [m];
  queue t m

let start ?(reset=false) version accepted =
  let t = { version; accepted; reset; state = Waiting; expected = 1; high = 0; now = 0; heartbeat = 30;
            sent = []; output = []; given = []; asked = []; last = max_int; owed = false } in
  if not accepted then send t "A" (logon ~reset version 30);
  t

let clear t = t.output <- []; t.given <- []; t.asked <- []
let reject t seq reason tag =
  let ref_tag = if tag = 0 then [] else [number 371 tag] in
  let reason = if t.version = "FIX.4.2" && reason > 11 then [] else [number 373 reason] in
  send t "3" (number 45 seq :: reason @ ref_tag)

let stop t =
  t.state <- Over;
  send t "5" [58,"*"]

let ask t n =
  if t.expected > t.high then begin
    t.high <- n;
    send t "2" (request t.expected 0)
  end

let finish t =
  if t.state = Ready || t.owed then send t "5" [];
  t.state <- Over

let keep id = id mod 3 <> 0

(* List the survivors. The spaces between them are the gap fills. *)
let resend t seq first last =
  let finish = if last = 0 then next t else min (next t) (last + 1) in
  let wanted m =
    let n = int m 34 in
    first <= n && n < finish &&
    match get m 35 with
    | "3" -> true
    | "D" -> t.asked <- t.asked @ [n]; keep (int m 11)
    | _ -> false
  in
  let fill a b =
    if a < b then queue t ([35,"4"; number 34 a; 49,"DESK"; 56,"VENUE"; 52,stamp] @ gap b)
  in
  let rec walk n = function
    | [] -> fill n finish
    | m :: rest ->
        fill n (int m 34);
        queue t (m @ dup);
        walk (int m 34 + 1) rest
  in
  if first < 1 || first >= next t then reject t seq 5 7
  else walk first (List.filter wanted t.sent)

let receive t m =
  let seq = int m 34 and kind = get m 35 and duplicate = yes m 43 in
  let count () = if seq = t.expected then t.expected <- seq + 1 in
  let fatal reason = reject t seq reason 0; stop t in
  let reply () = resend t seq (int m 7) (int m 16) in
  let wrong_name = get m 49 <> "VENUE" || get m 56 <> "DESK" in
  if t.state = Waiting && t.accepted && (kind <> "A" || wrong_name) then t.state <- Over
  else if t.state = Waiting && kind = "5" then t.state <- Over
  else if t.state = Waiting && kind <> "A" then stop t
  else if wrong_name then fatal 9
  else if get m 52 < "19691231-23:58:00" || get m 52 > "19700101-00:02:00.000000000" then fatal 10
  else if duplicate && kind <> "4" && not (List.mem_assoc 122 m) then
    (count (); reject t seq 1 122)
  else if duplicate && List.mem_assoc 122 m && get m 122 > get m 52 then fatal 10
  else if t.state = Waiting && List.exists (fun tag -> not (List.mem_assoc tag m))
      (98 :: 108 :: if t.version = "FIXT.1.1" then [1137] else []) then
    (reject t seq 1 0; t.state <- Over)
  else if t.state = Waiting then begin
    if yes m 141 <> t.reset && not (t.reset && not t.accepted && seq = 1) then stop t
    else begin
      if t.accepted then begin
        t.heartbeat <- int m 108;
        send t "A" (logon ~reset:t.reset t.version t.heartbeat)
      end;
      t.state <- Ready;
      if seq > t.expected then ask t seq else count ()
    end
  end else if kind = "4" && List.mem (List.assoc_opt 123 m) [None; Some "N"] then begin
    let n = int m 36 in
    if n < t.expected then reject t seq 5 36 else t.expected <- n
  end else if seq < t.expected then begin
    if not duplicate then stop t
  end else if kind = "5" && not duplicate && seq > t.expected then begin
    if t.state = Ready then t.owed <- true;
    t.state <- Leaving;
    t.last <- seq;
    ask t seq
  end else if kind = "5" && not duplicate then begin
    count ();
    finish t
  end else if seq > t.expected then begin
    if kind = "2" && not duplicate then reply ();
    ask t seq
  end else begin
    count ();
    match kind with
    | "4" when not (yes m 123) -> reject t seq 6 123
    | "4" ->
        if int m 36 <= seq then reject t seq 5 36 else t.expected <- int m 36
    | ("0" | "1" | "2" | "5" | "A") when duplicate -> ()
    | "0" -> ()
    | "1" -> send t "0" [112,get m 112]
    | "2" -> reply ()
    | "A" -> reject t seq 11 0
    | _ -> t.given <- [m]
  end

let step t action =
  clear t;
  match action with
  | Damaged_data _ when t.state = Waiting && t.accepted -> t.state <- Over
  | Wrong_version | Damaged_data _ -> stop t
  | Receive m when List.assoc_opt 34 m = None || List.assoc_opt 34 m = Some "bad" -> stop t
  | Receive m when List.assoc_opt 52 m = None || List.assoc_opt 52 m = Some "bad" ->
      reject t t.expected (if List.mem_assoc 52 m then 6 else 1) 52;
      t.expected <- t.expected + 1
  | Receive m ->
      receive t m;
      if t.state = Leaving && t.expected > t.last then finish t
  | Tick seconds ->
      t.now <- seconds;
      if t.state = Leaving then finish t
      else if seconds = t.heartbeat then send t "0" []
      else if seconds = t.heartbeat * 6 / 5 then send t "1" [112,"*"]
      else stop t
  | Send id -> send t "D" [number 11 id]
  | Damaged _ -> ()
  | Bad_field (_, reason) ->
      reject t t.expected reason 0;
      t.expected <- t.expected + 1
  | Logout -> send t "5" [58,"done"]; t.state <- Leaving

let input t = function
  | Receive m -> encode t.version m
  | Damaged raw | Damaged_data raw -> raw
  | Bad_field (s,_) -> frame t.version (fields (header t.expected "D") ^ s ^ "\001")
  | Wrong_version -> message "FIX.4.1" t.expected "D" []
  | Tick _ | Send _ | Logout -> ""

let incoming n kind body = Receive (header n kind @ body)
let replace m tag value =
  List.map (fun (t,v) -> t, if t = tag then value else v) m

let choose t draw =
  let n = t.expected and high = t.expected + 1 + draw 5 in
  let at = incoming n and bad tag v = Receive (replace (header n "D") tag v) in
  let order = [number 11 (draw 1000)] and test = [112,"hello"] in
  let range () =
    let first = 1 + draw (next t - 1) in
    request first (if draw 2 = 0 then 0 else first + draw 5)
  in
  match t.state with
  | Over -> invalid_arg "finished"
  | Waiting ->
      let m = header 1 "A" @ logon ~reset:t.reset t.version (if t.accepted then 10 else 30) in
      (match draw 18 with
       | 0 -> at "D" order
       | 1 -> Receive (replace m 49 "OTHER")
       | 2 when not t.reset -> Receive (replace m 34 (string_of_int high))
       | 3 -> Damaged (change (encode t.version m) 15)
       | 4 -> Receive (header 1 "A" @ logon ~reset:(not t.reset) t.version 30)
       | 5 -> Receive (replace m 52 "19700101-00:02:01.000")
       | 6 -> Receive (List.remove_assoc 98 m)
       | 7 -> Receive (List.remove_assoc (if t.version = "FIXT.1.1" then 1137 else 108) m)
       | 8 -> Damaged_data (change (encode t.version (m @ [95,"3";96,"x\001y"])) 15)
       | _ -> Receive m)
  | Leaving ->
      (match draw 6 with
       | 0 -> Tick 10
       | 1 | 2 -> at "D" order
       | 3 -> incoming high "5" []
       | 4 -> at "4" (gap high)
       | _ -> at "5" [])
  | Ready when t.now = t.heartbeat -> Tick (t.heartbeat * 6 / 5)
  | Ready when t.now > 0 -> Tick (t.heartbeat * 12 / 5)
  | Ready ->
      match draw 72 with
      | 0 -> at "5" [58,"bye"]
      | 1 -> incoming high "5" []
      | 2 -> Logout
      | 3 -> incoming (n-1) "D" order
      | 4 -> bad 56 "ELSE"
      | 5 -> bad 52 "19700101-00:02:01.000"
      | 6 -> at "D" [43,"Y";122,"19700101-00:00:01.000"]
      | 7 -> at "D" [43,"Y"]
      | 8 -> at "A" (logon t.version 30)
      | 9 -> at "3" [45,"1";373,"5"]
      | 10 -> at "0" []
      | 11 -> at "1" test
      | 12 -> at "1" (dup @ test)
      | 13 -> at "2" (dup @ range ())
      | 14 -> at "5" dup
      | 15 -> at "A" (dup @ logon t.version 30)
      | 16 -> incoming high "4" (gap (high+1))
      | 17 -> at "4" (gap n)
      | 18 -> at "4" (gap (n-1))
      | 19 -> incoming (n-1) "4" (gap high)
      | 20 -> incoming high "4" [number 36 (n-1)]
      | 21 -> incoming (n-1) "4" [123,"N"; number 36 high]
      | 22 -> at "4" [number 36 n]
      | 23 -> at "2" (request 0 0)
      | 24 -> at "2" (request (next t) 0)
      | 25 | 26 -> incoming high "2" (range ())
      | 27 | 28 | 29 -> at "2" (range ())
      | 30 -> Bad_field ("11=",4)
      | 31 -> Bad_field ("x=y",0)
      | 32 -> Bad_field ("55",0)
      | 33 -> Damaged (frame ~length:9999 t.version (fields (header n "D")))
      | 34 -> Damaged (change (message t.version n "D" order) 12)
      | 35 -> at "D" (dup @ order)
      | 36 -> at "D" ((97,"Y") :: order)
      | 37 -> incoming (n-1) "D" (dup @ order)
      | 38 | 39 -> incoming high "D" order
      | 40 | 41 -> at "4" (gap high)
      | 42 -> Wrong_version
      | 43 -> bad 52 "bad"
      | 44 -> bad 34 "bad"
      | 45 -> Receive (List.remove_assoc 34 (header n "D"))
      | 46 -> Receive (List.remove_assoc 52 (header n "D"))
      | 47 | 48 when t.high = 0 && t.heartbeat mod 5 = 0 -> Tick t.heartbeat
      | 49 -> Receive (List.hd (header n "D") :: List.rev (List.tl (header n "D")) @ order)
      | 50 -> at "D" [95,"7";96,"x\0018=FIX";11,"tail"]
      | 51 -> at "3" (dup @ [45,"1";373,"1"])
      | 52 -> incoming (n-1) "4" [123,"Y";number 36 high]
      | 53 -> Damaged_data (change (message t.version n "D" [95,"7";96,"x\0018=FIX"]) 12)
      | 54 -> at "4" [123,"X"; number 36 high]
      | 55 -> incoming high "4" [123,"X"; number 36 (high+1)]
      | k when k < 60 -> at "8" order
      | _ -> Send (draw 500)
