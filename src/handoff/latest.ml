open Mem
module Iarray = Stdlib_stable.Iarray

(* Each key has three rows. The writer has one to fill in, the reader one to read, and
   the third lies between them. To publish, the writer swaps its own for that one. To
   see the newest, so does the reader. Each always has a row to itself, so neither can
   hold the other up.

   [between] says which of the three it is, plus [news] if the reader hasn't had it.
   Whoever publishes a key without news puts it in [changed], so it is waiting there
   at most once. *)
type t = {
  rows : Words.t;
  keys : int;
  width : int;
  between : Shared.t iarray;
  changed : Ring.t;
}

let news = 4

type writer = {
  latest : t;
  row : Words.t;
  mine : int array;  (* Which of the three, by key. *)
  changed : Ring.writer;
}

type reader = {
  latest : t;
  mine : int array;
  changed : Ring.reader;
  mutable at : int;
  mutable fields : int;  (* As in [Ring]. *)
}

let create ~keys ~width =
  if keys < 1 || width < 1 then invalid_arg "Latest.create: not positive";
  if keys > Words.most / 3 / width then invalid_arg "Latest.create: too large";
  { rows = Words.create (keys * 3 * width); keys; width;
    between = Iarray.init keys (fun _ -> Shared.create 1);
    (* Every key may be waiting while the reader still has the last one it took, so
       with one more than that [publish] always finds room. *)
    changed = Ring.create ~width:1 ~capacity:(keys + 1) }

let writer (t : t) =
  { latest = t; changed = Ring.writer t.changed; row = Words.create t.width;
    mine = Array.make t.keys 0 }

let reader (t : t) =
  { latest = t; changed = Ring.reader t.changed; mine = Array.make t.keys 2;
    at = 0; fields = 0 }

let no_field () = invalid_arg "Latest: no such field"

let[@inline] set (w : writer) i n =
  if i < 0 || i >= w.latest.width then no_field ();
  Words.set_int w.row i n

let[@inline] set_float (w : writer) i x =
  if i < 0 || i >= w.latest.width then no_field ();
  Words.set_float w.row i x

let[@inline] start t key which = ((key * 3) + which) * t.width

let publish (w : writer) key =
  let t = w.latest in
  if key < 0 || key >= t.keys then invalid_arg "Latest.publish: no such key";
  let filled = w.mine.(key) in
  Words.move w.row t.rows (start t key filled) t.width;
  let was = Shared.exchange (Iarray.get t.between key) (filled + news) in
  w.mine.(key) <- was land 3;
  if was < news then begin
    Ring.set w.changed 0 key;
    Ring.push w.changed
  end

let next r =
  if not (Ring.next r.changed) then (r.fields <- 0; -1)
  else begin
    let t = r.latest and key = Ring.get r.changed 0 in
    let newest = Shared.exchange (Iarray.get t.between key) r.mine.(key) - news in
    r.mine.(key) <- newest;
    r.at <- start t key newest;
    r.fields <- t.width;
    key
  end

let[@inline] get r i =
  if i < 0 || i >= r.fields then no_field ();
  Words.int r.latest.rows (r.at + i)

let[@inline] get_float r i =
  if i < 0 || i >= r.fields then no_field ();
  Words.float r.latest.rows (r.at + i)
