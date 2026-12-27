let range n = Array.init n Fun.id

let counts () =
  assert (Cores.count () >= 1);
  List.iter (fun cores ->
    match Cores.map ~cores Fun.id [||] with
    | exception Invalid_argument _ -> ()
    | _ -> assert false) [0; -1];
  let here = Multicore.current_domain () in
  let domain _ = Multicore.current_domain () in
  assert (Cores.map ~cores:1 domain (range 20) = Array.make 20 here);
  assert (Cores.map ~cores:max_int domain [|0|] = [|here|]);
  assert (Cores.map ~cores:8 (fun _ -> assert false) [||] = [||]);
  let xs = range (Cores.count () + 10) in
  assert (Cores.map ~cores:max_int succ xs = Array.map succ xs);
  assert (Cores.map ~cores:max_int sqrt [|4.; 1.; 9.|] = [|2.; 1.; 3.|])

let wait until =
  let rec loop n =
    if not (until ()) then begin
      if n = 0 then failwith "workers did not meet";
      Thread.delay 0.001;
      loop (n - 1)
    end
  in
  loop 5000

(* Job 0 cannot finish until the other domain has taken all the rest. *)
let uneven () =
  let last = Atomic.make false in
  let job i =
    if i = 0 then wait (fun () -> Atomic.get last);
    if i = 99 then Atomic.set last true;
    Multicore.current_domain (), i * i
  in
  let results = Cores.map ~cores:2 job (range 100) in
  let slow, _ = results.(0) and fast, _ = results.(1) in
  assert (slow <> fast);
  Array.iteri (fun i (domain, square) ->
    assert (domain = (if i = 0 then slow else fast));
    assert (square = i * i)) results

exception Failed of int

let[@inline never] fail i = raise (Failed i)

let failures cores =
  let started = Atomic.make 0 and failing = Atomic.make false in
  let finished = Atomic.make 0 in
  let job i =
    Atomic.incr started;
    if i = 1 then begin
      wait (fun () -> Atomic.get started >= cores);
      Atomic.set failing true;
      fail i
    end;
    if cores > 1 then begin
      wait (fun () -> Atomic.get failing);
      Thread.delay 0.01
    end;
    if i = 0 then fail i;
    Atomic.incr finished
  in
  match Cores.map ~cores job (range 100) with
  | exception Failed 0 ->
      assert (Atomic.get started = cores);
      assert (Atomic.get finished = max 0 (cores - 2))
  | _ -> assert false

let backtrace () =
  let here = Multicore.current_domain () and ready = Atomic.make false in
  let job i =
    if Multicore.current_domain () <> here then begin
      Atomic.set ready true;
      fail i
    end;
    wait (fun () -> Atomic.get ready)
  in
  Printexc.record_backtrace true;
  match Cores.map ~cores:2 job [|0; 1|] with
  | exception Failed _ ->
      let trace = Printexc.get_raw_backtrace () in
      let slots = Option.get (Printexc.backtrace_slots trace) in
      let name = Option.get (Printexc.Slot.name slots.(0)) in
      assert (String.ends_with ~suffix:"Test_cores.fail" name)
  | _ -> assert false

let nested () =
  let outer (i : int) =
    let here = Multicore.current_domain () in
    let inner j =
      assert (Multicore.current_domain () = here);
      i + j
    in
    Array.fold_left ( + ) 0 (Cores.map ~cores:8 inner (range 10))
  in
  List.iter (fun cores ->
    assert (Cores.map ~cores outer (range 50) = Array.init 50 (fun i -> 10 * i + 45))) [1; 4]

let pressure () =
  let job i =
    let xs = List.init (i mod 1000) (fun j -> i + j) in
    string_of_int (List.fold_left ( + ) i xs)
  in
  let xs = range 2000 in
  let expected = Array.map job xs in
  for _ = 1 to 5 do
    assert (Cores.map ~cores:4 job xs = expected)
  done

let () =
  counts ();
  failures 1;
  if Cores.count () > 1 then begin
    uneven ();
    failures (min 3 (Cores.count ()));
    backtrace ();
    uneven ()
  end;
  nested ();
  pressure ()
