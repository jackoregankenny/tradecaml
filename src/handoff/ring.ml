open Mem

(* Rows are numbered from 0, and row [i] is kept at [i land mask]. The writer owns the
   rows from [written] up to [read + mask], the reader those from [read] up to
   [written - 1]. Each gives rows to the other by moving its own count on, so nobody
   writes a row that another could be reading. *)
type t = {
  rows : Words.t;
  width : int;
  mask : int;
  written : Shared.t;  (* Rows pushed. *)
  read : Shared.t;  (* Rows the reader is done with. *)
  has_writer : Shared.t;
  has_reader : Shared.t;
}

type writer = {
  ring : t;
  row : Words.t;  (* The one being filled in. *)
  mutable pushed : int;
  mutable freed : int;  (* [read], when last looked at. *)
}

type reader = {
  ring : t;
  mutable taken : int;
  mutable ready : int;  (* [written], when last looked at. *)
  mutable at : int;  (* Where the row we are at starts, *)
  mutable fields : int;  (* and its width, or 0 if we aren't at one. *)
}

let create ~width ~capacity =
  if width < 1 || capacity < 1 then invalid_arg "Ring.create: not positive";
  let most = Words.most / width in
  let rec at_least n = if n >= capacity || n > most / 2 then n else at_least (2 * n) in
  let rows = at_least 1 in
  if rows < capacity || rows > most then invalid_arg "Ring.create: too large";
  { rows = Words.create (rows * width); width; mask = rows - 1;
    written = Shared.alone 0; read = Shared.alone 0;
    has_writer = Shared.create 0; has_reader = Shared.create 0 }

let writer t =
  if Shared.exchange t.has_writer 1 = 1 then invalid_arg "Ring.writer: it has one";
  { ring = t; row = Words.create t.width; pushed = 0; freed = 0 }

let reader t =
  if Shared.exchange t.has_reader 1 = 1 then invalid_arg "Ring.reader: it has one";
  { ring = t; taken = 0; ready = 0; at = 0; fields = 0 }

let no_field () = invalid_arg "Ring: no such field"

(* The row has [width] words. *)
let[@inline] set (w : writer) i n =
  if i < 0 || i >= w.ring.width then no_field ();
  Words.set_int w.row i n

let[@inline] set_float (w : writer) i x =
  if i < 0 || i >= w.ring.width then no_field ();
  Words.set_float w.row i x

(* Look at the other side's count only when the last look won't do. *)
let[@inline] full (w : writer) =
  w.pushed - w.freed > w.ring.mask
  && begin
    w.freed <- Shared.get w.ring.read;
    w.pushed - w.freed > w.ring.mask
  end

let push (w : writer) =
  if full w then invalid_arg "Ring.push: full";
  let t = w.ring in
  (* In range, as the mask is one less than the number of rows. *)
  Words.move w.row t.rows ((w.pushed land t.mask) * t.width) t.width;
  w.pushed <- w.pushed + 1;
  Shared.set t.written w.pushed

let next r =
  let t = r.ring in
  if r.fields > 0 then Shared.set t.read r.taken;
  if r.taken = r.ready then r.ready <- Shared.get t.written;
  if r.taken = r.ready then (r.fields <- 0; false)
  else begin
    r.at <- (r.taken land t.mask) * t.width;
    r.fields <- t.width;
    r.taken <- r.taken + 1;
    true
  end

let[@inline] get r i =
  if i < 0 || i >= r.fields then no_field ();
  Words.int r.ring.rows (r.at + i)

let[@inline] get_float r i =
  if i < 0 || i >= r.fields then no_field ();
  Words.float r.ring.rows (r.at + i)
