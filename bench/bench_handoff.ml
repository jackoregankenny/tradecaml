(* scripts/bench.sh bench_handoff. One writer, one reader. Time the work on
   both sides, including field access, contention and GC, excluding setup and
   thread creation. Both implementations fill and consume every field. *)
open Handoff
module Latency = Stats.Latency

external ns : unit -> int @@ portable = "table_bench_ns" [@@noalloc]

let spawn (type a : value mod portable contended) (f : unit -> a @ portable) =
  let result : a option Atomic.t = Atomic.make None in
  let worker @ portable = fun () ->
    try Atomic.set result (Some (f ())) with exn ->
      Printf.eprintf "reader failed: %s\n%!" (Printexc.to_string exn);
      Unix._exit 1
  in
  let domain = (Multicore.current_domain () + 1) mod Multicore.max_domains () in
  match Multicore.spawn_on ~domain worker () with
  | Failed _ -> failwith "cannot start second domain"
  | Spawned ->
    let rec join () =
      match Atomic.get result with
      | Some x -> x
      | None -> Domain.cpu_relax (); join ()
    in
    join

let wait flag =
  while not (Atomic.get flag) do Domain.cpu_relax () done

let capacity = 1024
let warm = 10_000

(* A bounded Queue. Fill outside the lock and give the reader the array,
   so that neither side holds the lock while working on a row. *)
module Locked_queue = struct
  type t : sync_data = { lock : Mutex.t; rows : int array Queue.t; width : int }
  [@@unsafe_allow_any_mode_crossing]

  let create width = { lock = Mutex.create (); rows = Queue.create (); width }

  let rec push t row =
    Mutex.lock t.lock;
    if Queue.length t.rows < capacity then begin
      Queue.add row t.rows;
      Mutex.unlock t.lock
    end else begin
      Mutex.unlock t.lock;
      Domain.cpu_relax (); push t row
    end

  let writer t n = push t (Array.init t.width (fun i -> n + i))

  let rec reader t () =
    Mutex.lock t.lock;
    if Queue.is_empty t.rows then begin
      Mutex.unlock t.lock;
      Domain.cpu_relax (); reader t ()
    end else begin
      let row = Queue.take t.rows in
      Mutex.unlock t.lock;
      let sum = ref 0 in
      for i = 0 to t.width - 1 do sum := !sum + row.(i) done;
      !sum
    end
end

module Rings = struct
  type t = Ring.t * int
  let create width = Ring.create ~width ~capacity, width

  let writer (t, width) =
    let w = Ring.writer t in
    fun n ->
      while Ring.full w do Domain.cpu_relax () done;
      for i = 0 to width - 1 do Ring.set w i (n + i) done;
      Ring.push w

  let reader (t, width) =
    let r = Ring.reader t in
    fun () ->
      while not (Ring.next r) do Domain.cpu_relax () done;
      let sum = ref 0 in
      for i = 0 to width - 1 do sum := !sum + Ring.get r i done;
      !sum
end

module Stream (Q : sig
  @@ portable
  type t : sync_data
  val create : int -> t
  val writer : t -> int -> unit
  val reader : t -> unit -> int
end) = struct
  let throughput name width n =
    let q = Q.create width and ready = Atomic.make false in
    let send = Q.writer q in
    let join = spawn (fun () ->
      let take = Q.reader q in
      for _ = 1 to warm do ignore (take ()) done;
      Atomic.set ready true;
      let before = Gc.minor_words () and sum = ref 0 in
      for _ = 1 to n do sum := !sum + take () done;
      ((ns (), Gc.minor_words () -. before, !sum) : int * float * int))
    in
    for n = 1 to warm do send n done;
    wait ready;
    let before = Gc.minor_words () and start = ns () in
    for i = 1 to n do send i done;
    let words = Gc.minor_words () -. before in
    let stop, read, sum = join () in
    if sum <> n * width * (n + width) / 2 then failwith "bad sum";
    Printf.printf "%-8s width %d  %11.0f rows/s  %.5f / %.5f minor words/row\n%!"
      name width (float n *. 1e9 /. float (stop - start)) (words /. float n) (read /. float n)

  (* Single outstanding row. Half the round trip is an estimate, including
     the two clock reads and turnaround. Histogram updates are outside it. *)
  let ping name =
    let n = 100_000 in
    let a = Q.create 1 and b = Q.create 1 in
    let send = Q.writer a and take = Q.reader b in
    let h = Latency.create ~bits:10 ~limit:1_000_000_000 in
    let join = spawn (fun () ->
      let take = Q.reader a and send = Q.writer b in
      for _ = 1 to warm do send (take ()) done;
      let before = Gc.minor_words () in
      for _ = 1 to n do send (take ()) done;
      Gc.minor_words () -. before)
    in
    for i = 1 to warm do send i; ignore (take ()) done;
    let before = Gc.minor_words () in
    for i = 1 to n do
      let start = ns () in
      send i;
      let echo = take () in
      let elapsed = ns () - start in
      if echo <> i then failwith "bad echo";
      Latency.record h (elapsed / 2)
    done;
    let words = Gc.minor_words () -. before in
    let read = join () in
    let q p = match Latency.quantile h p with Value x -> x | _ -> failwith "latency" in
    Printf.printf "%-8s RTT/2  %5d / %5d / %6d ns  %.5f / %.5f minor words/round\n%!"
      name (q 0.5) (q 0.99) (q 0.999) (words /. float n) (read /. float n)
end

(* Two fields per key. A preallocated FIFO of dirty keys lets the mutex
   version coalesce in O(1) too. Copy both fields before dropping the lock. *)
module Locked_rows = struct
  type t : sync_data = {
    lock : Mutex.t; rows : int array; dirty : bool array; fifo : int array;
    mutable head : int; mutable count : int;
  }
  [@@unsafe_allow_any_mode_crossing]

  let create keys =
    { lock = Mutex.create (); rows = Array.make (2 * keys) 0;
      dirty = Array.make keys false; fifo = Array.make keys 0; head = 0; count = 0 }

  let writer t k n =
    let second = n + k in
    Mutex.lock t.lock;
    t.rows.(2*k) <- n;
    t.rows.(2*k+1) <- second;
    if not t.dirty.(k) then begin
      t.dirty.(k) <- true;
      t.fifo.((t.head + t.count) mod Array.length t.fifo) <- k;
      t.count <- t.count + 1
    end;
    Mutex.unlock t.lock

  let reader t () =
    Mutex.lock t.lock;
    if t.count = 0 then (Mutex.unlock t.lock; -1)
    else begin
      let k = t.fifo.(t.head) in
      t.head <- (t.head + 1) mod Array.length t.fifo;
      t.count <- t.count - 1;
      t.dirty.(k) <- false;
      let a = t.rows.(2*k) and b = t.rows.(2*k+1) in
      Mutex.unlock t.lock;
      if b <> a + k then failwith "bad row";
      k
    end
end

module Quotes = struct
  type t = Latest.t
  let create keys = Latest.create ~keys ~width:2

  let writer t =
    let w = Latest.writer t in
    fun k n ->
      Latest.set w 0 n;
      Latest.set w 1 (n + k);
      Latest.publish w k

  let reader t =
    let r = Latest.reader t in
    fun () ->
      let k = Latest.next r in
      if k >= 0 && Latest.get r 1 <> Latest.get r 0 + k then failwith "bad row";
      k
end

(* A fixed trace, repeated as needed. For skew, 90% go to 1% of keys. *)
let trace keys skew =
  let random = Random.State.make [|7|] in
  Array.init 262_144 (fun _ ->
    if skew && Random.State.int random 10 < 9 then Random.State.int random 100
    else Random.State.int random keys)

module Snapshot (Q : sig
  @@ portable
  type t : sync_data
  val create : int -> t
  val writer : t -> int -> int -> unit
  val reader : t -> unit -> int
end) = struct
  (* Writer time includes trace lookup and setting both fields. Time individual
     successful next + get calls, including the clock cost, excluding empty
     polls and waits. Cap each frame at one pass, as a busy feed may never
     empty. A key may change again during the frame. *)
  let run name keys feed frames =
    let t = Q.create keys and ready = Atomic.make false and start = Atomic.make 0 in
    let publish = Q.writer t in
    let join = spawn (fun () ->
      let next = Q.reader t in
      Atomic.set ready true;
      while Atomic.get start = 0 do Domain.cpu_relax () done;
      let origin = Atomic.get start in
      let rec drain left changed elapsed =
        let time = ns () in
        let k = next () in
        let stop = ns () in
        if k < 0 then Domain.cpu_relax ();
        let changed = if k < 0 then changed else changed + 1 in
        let elapsed = if k < 0 then elapsed else elapsed + (stop - time) in
        if (if frames then k < 0 || left = 1 else stop >= origin + 300_000_000)
        then #(changed, elapsed)
        else drain (left - 1) changed elapsed
      in
      let rec draw frame changed elapsed =
        if frame = 36 then #(changed, elapsed)
        else begin
          (* Centre the frames so even the last competes with the writer. *)
          let due = origin + (2 * frame + 1) * 1_000_000_000 / 240 in
          while ns () < due do Domain.cpu_relax () done;
          let #(changed, elapsed) = drain keys changed elapsed in
          draw (frame + 1) changed elapsed
        end
      in
      let before = Gc.minor_words () in
      let #(changed, elapsed) = if frames then draw 0 0 0 else drain keys 0 0 in
      ((changed, elapsed, Gc.minor_words () -. before) : int * int * float))
    in
    wait ready;
    let rec write origin i =
      for j = i to i + 1023 do publish feed.(j land (Array.length feed - 1)) j done;
      if ns () < origin + 300_000_000 then write origin (i + 1024) else i + 1024
    in
    let before = Gc.minor_words () and origin = ns () in
    Atomic.set start origin;
    let n = write origin 0 in
    let elapsed = ns () - origin and words = Gc.minor_words () -. before in
    let changed, time, read = join () in
    if changed = 0 then failwith "no changes";
    Printf.printf "%-18s %-6s %7.1f ns/publish  %7.1f ns/next  %8d changes  %.5f / %.5f minor words/op\n%!"
      name (if frames then "120 Hz" else "drain") (float elapsed /. float n)
      (float time /. float changed) changed (words /. float n) (read /. float changed)
end

module R = Stream (Rings)
module M = Stream (Locked_queue)
module L = Snapshot (Quotes)
module A = Snapshot (Locked_rows)

let () =
  if Multicore.max_domains () < 2 then failwith "need two domains";
  Printf.printf "2 domains, minor words writer / reader, capacity %d\n%!" capacity;
  List.iter (fun width ->
    R.throughput "Ring" width 1_000_000;
    M.throughput "Mutex" width 1_000_000) [1; 4; 8];
  Printf.printf "Width 1, median / p99 / p99.9\n%!";
  R.ping "Ring"; M.ping "Mutex";
  let total = ref 0 in
  for _ = 1 to 100_000 do
    let start = ns () in
    total := !total + (ns () - start)
  done;
  Printf.printf "Width 2, next includes clock (empty interval %.1f ns)\n%!" (float !total /. 1e5);
  List.iter (fun (keys, skew, label) ->
    let feed = trace keys skew in
    List.iter (fun frames ->
      L.run ("Latest " ^ label) keys feed frames;
      A.run ("Mutex " ^ label) keys feed frames) [false; true])
    [1, false, "1"; 10_000, false, "10k uniform"; 10_000, true, "10k skew"]
