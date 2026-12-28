open Handoff

(* Give a stalled peer a deadline even if the other worker raised. *)
let run write read =
  let deadline = Unix.gettimeofday () +. 30. in
  let wait ready =
    let tries = ref 0 in
    while not (ready ()) do
      Domain.cpu_relax ();
      incr tries;
      if !tries land 1023 = 0 then begin
        if Unix.gettimeofday () > deadline then failwith "stalled handoff";
        (* On a busy machine the other side may be waiting for this core. *)
        Unix.sleepf 1e-6
      end
    done
  in
  let jobs = Cores.map ~cores:2 (fun writer ->
    if writer then write wait else read wait;
    Multicore.current_domain ()) [|true; false|] in
  assert (jobs.(0) <> jobs.(1))

let n = 50_000

let ring () =
  let open Ring in
  let t = create ~capacity:3 ~width:2 in
  let write wait =
    let w = writer t in
    for i = 1 to n do
      set w 0 i; set w 1 (-i);
      wait (fun () -> not (full w));
      push w
    done
  in
  let read wait =
    let r = reader t in
    for i = 1 to n do
      wait (fun () -> next r);
      assert (get r 0 = i && get r 1 = -i)
    done;
    assert (not (next r))
  in
  run write read

let latest () =
  let open Latest in
  let keys = 4 in
  let t = create ~keys ~width:2 in
  let holding = Atomic.make false and passed = Atomic.make false and done_ = Atomic.make false in
  let write wait =
    let w = writer t in
    for i = 1 to n do
      set w 0 i; set w 1 (-i);
      publish w (i mod keys);
      if i = 1 then wait (fun () -> Atomic.get holding);
      if i = 100 then Atomic.set passed true
    done;
    Atomic.set done_ true
  in
  let read wait =
    let r = reader t and seen = Array.make keys 0 in
    (* Hold the first row while the writer reuses the other slots. *)
    wait (fun () -> next r = 1);
    assert (get r 0 = 1);
    Atomic.set holding true;
    wait (fun () -> Atomic.get passed);
    assert (get r 0 = 1 && get r 1 = -1);
    seen.(1) <- 1;
    wait (fun () ->
      let finished = Atomic.get done_ in
      let k = next r in
      if k = -1 then finished
      else begin
        let i = get r 0 in
        assert (i mod keys = k && i > seen.(k) && i <= n && get r 1 = -i);
        seen.(k) <- i;
        false
      end);
    for i = n - keys + 1 to n do assert (seen.(i mod keys) = i) done
  in
  run write read

let () =
  if Cores.count () > 1 then begin
    let start = Unix.gettimeofday () in
    ring ();
    latest ();
    Printf.printf "Two domains  %.4fs wall\n%!" (Unix.gettimeofday () -. start)
  end
