(* scripts/bench.sh itch_bench [--generated]. Include all table growth
   and per-stock book creation. Touch the mapped input before timing. *)
open Md

let generated () =
  let b = Buffer.create 32_000_000 in
  let header len code i =
    Buffer.add_uint16_be b len;
    Buffer.add_char b code;
    Buffer.add_uint16_be b (1 + i mod 32);
    Buffer.add_uint16_be b 0;
    Buffer.add_uint16_be b 0;
    Buffer.add_int32_be b (Int32.of_int i);
    Buffer.add_int64_be b (Int64.of_int i)
  in
  for batch = 0 to 99 do
    let first = batch * 4096 in
    for i = first to first + 4095 do
      header 36 'A' i;
      Buffer.add_char b (if i land 32 = 0 then 'B' else 'S');
      Buffer.add_int32_be b 100l;
      Buffer.add_string b "TEST    ";
      Buffer.add_int32_be b (Int32.of_int (100_000 + i mod 64 * 100 + i mod 17))
    done;
    for i = first to first + 4095 do
      header 31 'E' i;
      Buffer.add_int32_be b 25l;
      Buffer.add_int64_be b (Int64.of_int i);
      header 19 'D' i
    done
  done;
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (Buffer.length b) in
  for i = 0 to Buffer.length b - 1 do data.{i} <- Buffer.nth b i done;
  data

(* What to do with each message: nothing, or make a book per stock and apply. *)
type 'b work = Skip | Follow of (unit -> 'b) * ('b -> Itch.t -> int -> unit)

let run data name work =
  let books = Array.make 65536 None and m = Itch.create data in
  let off = ref 0 and n = ref 0 and checksum = ref 0 in
  Gc.full_major ();
  let words = Gc.allocated_bytes () and start = Unix.gettimeofday () in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "invalid frame");
    let loc = Itch.locate m in
    checksum := !checksum lxor Itch.timestamp m lxor loc lxor Char.code (Itch.kind m);
    (match work with
     | Skip -> ()
     | Follow (create, apply) ->
         let b = match books.(loc) with Some b -> b | None -> let b = create () in books.(loc) <- Some b; b in
         apply b m !n);
    incr n;
    off := Itch.next m
  done;
  let elapsed = Unix.gettimeofday () -. start and allocated = Gc.allocated_bytes () -. words in
  Printf.printf "%-28s %d messages  %.2f ns/message  %.4f words/message  checksum %d\n%!"
    name !n (elapsed *. 1e9 /. float !n)
    (allocated /. 8. /. float !n) !checksum;
  let live = (Gc.stat ()).live_words in
  elapsed, allocated, live, books

let () =
  let data = match Replay.path () with
    | Some p when not (Array.mem "--generated" Sys.argv) -> print_endline p; Replay.map p
    | _ -> print_endline "generated A E D"; generated ()
  in
  for i = 0 to Bigarray.Array1.dim data / 4096 - 1 do ignore (Sys.opaque_identity data.{4096 * i}) done;
  let stock b m _ = ignore (Itch.Stock.apply b m : bool) in
  ignore (run data "decode + header" Skip);
  ignore (run data "decode + Orders" (Follow (Orders.create, Replay.apply)));
  let plain, bytes, live, _ = run data "decode + Stock" (Follow ((fun () -> Itch.Stock.create ()), stock)) in
  let create () = Itch.Stock.create ~hindsight:(Hindsight.create ()) () in
  let total, allocated, held, books = run data "decode + Stock + Hindsight" (Follow (create, stock)) in
  let events = Array.fold_left (fun n -> function None -> n | Some b -> n + Itch.Stock.events b) 0 books in
  let per_event x = x /. float events in
  Printf.printf "recording delta: %d events  %.2f ns/event  %.2f bytes allocated/event  %.2f bytes live/event\n%!"
    events (per_event ((total -. plain) *. 1e9)) (per_event (allocated -. bytes)) (per_event (float (8 * (held - live))))
