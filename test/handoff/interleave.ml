open Mem
open Effect.Deep

type fiber = Done | Before of int * op * (int64 -> fiber)

let start f =
  match_with f () {
    retc = (fun () -> Done);
    exnc = raise;
    effc = (fun (type a) (e : a Effect.t) ->
      match e with
      | Step (i, op) -> Some (fun (k : (a, fiber) continuation) -> Before (i, op, continue k))
      | _ -> None)
  }

let serial step domain f =
  let rec run = function
    | Done -> ()
    | Before (i, op, k) -> run (k (step domain i op))
  in
  run (start f)

let independent i a j b =
  match a, b with
  | New _, _ | _, New _ -> false
  | _ -> i <> j

(* Replay a depth first traversal, writer first. Skip an adjacent reader,
   writer pair on different locations. Swapping them preserves both return
   values, both vector clocks and every conflict, and moves the writer
   earlier. Repeat until no such pair remains. All observations by the model
   share one address (Mark), so we never swap them with each other.

   This checks all SC outcomes and races for these finite programs, assuming
   the Mem contract. Race freedom lets us use SC. It says nothing about
   longer runs, the real Mem implementation or progress on hardware. *)
let explore name schedules setup =
  let time = Sys.time () and count = ref 0 in
  let rec replay path pending =
    let step = memory () in
    let write = serial step 0 and read = serial step 1 in
    let writer, reader, finish =
      try setup write read with e -> Printf.eprintf "%s setup\n%!" name; raise e
    in
    (* A path lists the depths where we chose the reader voluntarily.
       Branch again only beyond the replayed prefix. *)
    let last = match path with [] -> -1 | d :: _ -> d in
    let rec run previous w r depth back =
      match w, r with
      | Done, Done ->
          finish ();
          incr count;
          back
      | Done, Before (j, b, k) -> run None w (k (step 1 j b)) (depth + 1) back
      | Before (i, a, k), _ ->
          let skip = match previous with
            | None -> false
            | Some (j, b) -> independent i a j b in
          match r with
          | Done when skip -> back
          | Before (j, b, h) when skip || List.mem depth path ->
              run (Some (j, b)) w (h (step 1 j b)) (depth + 1) back
          | _ ->
              let back = match r with
                | Before _ when depth > last -> (depth :: path) :: back
                | _ -> back in
              run None (k (step 0 i a)) r (depth + 1) back
    in
    match run None (start writer) (start reader) 0 pending with
    | next :: rest -> replay next rest
    | [] -> ()
    | exception e ->
        Printf.eprintf "%s, reader branches at" name;
        List.iter (Printf.eprintf " %d") (List.rev path);
        prerr_newline ();
        raise e
  in
  replay [] [];
  Printf.printf "%s  %d schedules  %.4fs CPU\n%!" name !count (Sys.time () -. time);
  (* A change to how we skip orders could skip too many, and still pass. *)
  if !count <> schedules then failwith "not the number of schedules there should be"

let once run f =
  let result = ref None in
  run (fun () -> result := Some (f ()));
  Option.get !result

(* A next can free the old row and then see a new push in the same
   call. Bound each observation by what was possible during its call. *)
let ring capacity room filled write read =
  let open Ring in
  let t = once write (fun () -> create ~width:2 ~capacity) in
  let w = once write (fun () -> writer t) and r = once read (fun () -> reader t) in
  let sent = ref [] and offered = ref None and taken = ref 0 in
  let releasing = ref 0 and released = ref 0 in
  let push_one () =
    let i = List.length !sent + 1 in
    set w 0 i; set w 1 (-i);
    mark ();
    offered := Some i;
    let can_push = List.length !sent - !released < room in
    let ok = try push w; true with Invalid_argument _ -> false in
    mark ();
    if ok then begin
      assert (List.length !sent - !releasing < room);
      sent := !sent @ [i]
    end else begin
      assert (not can_push);
      assert (!taken <= List.length !sent)
    end;
    offered := None
  in
  let take () =
    mark ();
    releasing := !taken;
    let available = List.length !sent > !taken in
    let ok = next r in
    mark ();
    released := !releasing;
    if ok then begin
      let i = List.nth (!sent @ Option.to_list !offered) !taken in
      incr taken;
      assert (get r 0 = i && get r 1 = -i && get r 0 = i)
    end else assert (not available)
  in
  (* Put the writer one push short of two laps. *)
  for _ = 1 to 2 * room - 1 do write push_one; read take; read take done;
  if filled then begin
    for _ = 1 to room do write push_one done
  end;
  write (fun () -> assert (full w = filled));
  let finish () =
    for _ = 1 to room + 1 do read take done;
    assert (!taken = List.length !sent);
    write (fun () -> assert (not (full w)));
    write push_one; read take; read take;
    assert (!taken = List.length !sent)
  in
  (fun () -> push_one (); push_one ()), (fun () -> take (); take (); take ()), finish

let latest keys initial publications polls write read =
  let open Latest in
  let t = once write (fun () -> create ~width:2 ~keys) in
  let w = once write (fun () -> writer t) and r = once read (fun () -> reader t) in
  let history = Array.make keys [] and seen = Array.make keys 0 in
  let started = ref 0 and finished = ref 0 in
  let send k =
    let i = !started + 1 in
    set w 0 i; set w 1 (-i);
    mark ();
    started := i;
    history.(k) <- history.(k) @ [i];
    publish w k;
    mark ();
    finished := i
  in
  let take () =
    mark ();
    let before = !finished in
    let k = next r in
    mark ();
    (* For each key, discard only publications actually covered by a
       previous row. The earliest remaining publication determines order. *)
    let first = ref max_int and key = ref (-1) in
    Array.iteri (fun j rows ->
      List.iter (fun i ->
        if i > seen.(j) && i < !first then (first := i; key := j)) rows) history;
    if k = -1 then assert (!first > before)
    else begin
      assert (k = !key && k >= 0);
      let rows = history.(k) in
      let i = get r 0 in
      assert (i > seen.(k) && List.mem i rows);
      assert (List.for_all (fun n -> n > before || n <= i) rows);
      assert (get r 1 = -i && get r 0 = i);
      seen.(k) <- i
    end
  in
  write (fun () -> List.iter send initial);
  let finish () =
    for _ = 1 to keys + 1 do read take done;
    Array.iteri (fun k rows ->
      match List.rev rows with [] -> () | i :: _ -> assert (seen.(k) = i)) history
  in
  (fun () -> List.iter send publications), (fun () -> for _ = 1 to polls do take () done), finish

(* Exercise the last legal allocation with a small simulated heap. *)
let limits () =
  let invalid f =
    match f () with
    | exception Invalid_argument _ -> ()
    | _ -> failwith "oversized row accepted"
  in
  serial (memory ()) 0 (fun () ->
    let n = Words.most in
    ignore (Ring.create ~capacity:n ~width:1);
    ignore (Ring.create ~capacity:3 ~width:(n / 4));
    invalid (fun () -> Ring.create ~capacity:(n + 1) ~width:1);
    invalid (fun () -> Ring.create ~capacity:3 ~width:(n / 4 + 1));
    ignore (Latest.create ~keys:1 ~width:(n / 3));
    ignore (Latest.create ~keys:(n / 3) ~width:1);
    invalid (fun () -> Latest.create ~keys:1 ~width:(n / 3 + 1));
    invalid (fun () -> Latest.create ~keys:(n / 3 + 1) ~width:1))

let () =
  limits ();
  List.iter (fun (capacity, room, full, empty) ->
    explore (Printf.sprintf "ring %d full" capacity) full (ring capacity room true);
    explore (Printf.sprintf "ring %d empty" capacity) empty (ring capacity room false))
    [1, 1, 754, 810; 2, 2, 878, 1142; 3, 4, 554, 1142];
  explore "first publication" 31 (latest 1 [] [0] 2);
  explore "one key" 798 (latest 1 [0] [0;0;0] 2);
  explore "two keys" 474 (latest 2 [0;1] [0;1;0] 2);
  (* With all three waiting and one in hand, there is no room left for changed keys. *)
  explore "three keys" 3536 (latest 3 [0;1;2] [0;1;2] 3);
  explore "old and new keys" 650 (latest 3 [1] [0;1;2] 2)
