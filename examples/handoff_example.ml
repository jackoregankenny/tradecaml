(* A feed on one core. On another, a strategy that has to see every trade, and a screen
   that only wants to know what has changed. *)
open Handoff

let instruments = 500
let count = 100_000

let feed trades quotes stopped () =
  Fun.protect ~finally:(fun () -> Atomic.set stopped true) @@ fun () ->
  let t = Ring.writer trades and q = Latest.writer quotes in
  for i = 1 to count do
    let instrument = i mod instruments and price = 10_000 + (i mod 7) in
    Latest.set q 0 (price - 1); Latest.set q 1 (price + 1);
    Latest.publish q instrument;
    while Ring.full t do Domain.cpu_relax () done;
    Ring.set t 0 instrument; Ring.set t 1 price; Ring.set t 2 3;
    Ring.push t
  done

let () =
  let trades = Ring.create ~width:3 ~capacity:4096 in
  let quotes = Latest.create ~keys:instruments ~width:2 in
  let stopped = Atomic.make false in
  (match Multicore.spawn (feed trades quotes stopped) () with
   | Spawned -> ()
   | Failed ((), e, _) -> raise e);

  (* Every trade, in order, until the feed stops, whether it finished or failed. Ask
     about that before looking for a trade, not after, or the last could slip by. *)
  let t = Ring.reader trades and seen = ref 0 and lots = ref 0 in
  let rec trade () =
    let last = Atomic.get stopped in
    if Ring.next t then begin
      incr seen;
      assert (Ring.get t 0 = !seen mod instruments);
      lots := !lots + Ring.get t 2;
      trade ()
    end
    else if not last then (Domain.cpu_relax (); trade ())
  in
  trade ();
  assert (!seen = count && !lots = 3 * count);

  (* A hundred thousand quotes later, the first frame draws each instrument once. *)
  let q = Latest.reader quotes and drawn = ref 0 in
  let rec frame () =
    let instrument = Latest.next q in
    if instrument >= 0 then begin
      let bid = Latest.get q 0 and ask = Latest.get q 1 in
      assert (ask = bid + 2);
      incr drawn;
      frame ()
    end
  in
  frame ();
  assert (!drawn = instruments);

  (* Nothing has changed since, so there is nothing to draw. *)
  frame ();
  assert (!drawn = instruments)
