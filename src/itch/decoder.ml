(* A cursor borrows one fixed-length array. decode checks the prefix
   before reading it, then checks the entire declared body fits before
   reading its type. Only an exact match to the size table permits field
   reads (including overflow tests). kind is cached, so even overwriting
   the type byte cannot widen the set of offsets allowed by an accessor. *)

open Bigarray

type buffer = (char, int8_unsigned_elt, c_layout) Array1.t
type t = { data : buffer; mutable pos : int; mutable code : char; mutable next : int }
type result = Message | Incomplete | Unknown | Wrong_length | Overflow

let () = if Sys.int_size <> 63 then invalid_arg "Itch needs 63-bit ints"
let create data = { data; pos = 0; code = '\000'; next = 0 }
let[@zero_alloc] next t = t.next
let[@zero_alloc] kind t = t.code

let[@inline] byte (data : buffer) i = Char.code (Array1.unsafe_get data i)
let[@inline] u16 data i = (byte data i lsl 8) lor byte data (i + 1)
let[@inline] u32 data i = (u16 data i lsl 16) lor u16 data (i + 2)
let[@inline] u64 t i = (u32 t.data (t.pos + i) lsl 32) lor u32 t.data (t.pos + i + 4)
let[@inline] number t i = u32 t.data (t.pos + i)
let[@inline] alpha t i = Array1.unsafe_get t.data (t.pos + i)

(* Nasdaq TotalView-ITCH 5.0, sections 1.1–1.8. Sizes include the type. *)
let[@zero_alloc] length = function
  | 'S' | 'W' -> 12
  | 'R' -> 39 | 'H' -> 25 | 'Y' | 'N' -> 20 | 'L' -> 26
  | 'V' | 'J' | 'U' -> 35 | 'K' -> 28 | 'h' -> 21
  | 'A' | 'C' -> 36 | 'F' | 'Q' -> 40 | 'E' -> 31 | 'X' -> 23
  | 'D' | 'B' -> 19 | 'P' -> 44 | 'I' -> 50 | 'O' -> 48
  | _ -> 0

let[@inline] large data pos i = byte data (pos + i) >= 64

let[@zero_alloc] overflow data pos = function
  | 'A' | 'F' | 'X' | 'D' | 'B' -> large data pos 11
  | 'E' | 'C' -> large data pos 11 || large data pos 23
  | 'U' | 'I' -> large data pos 11 || large data pos 19
  | 'P' -> large data pos 11 || large data pos 36
  | 'Q' -> large data pos 11 || large data pos 31
  | _ -> false

let[@zero_alloc] decode t ~off =
  let n = Array1.dim t.data in
  if off < 0 || off > n - 2 then Incomplete
  else
    let len = u16 t.data off and pos = off + 2 in
    if len = 0 then Wrong_length
    else if len > n - pos then Incomplete
    else
      let code = Array1.unsafe_get t.data pos in
      let expected = length code in
      if expected = 0 then Unknown
      else if expected <> len then Wrong_length
      else if overflow t.data pos code then Overflow
      else (t.pos <- pos; t.code <- code; t.next <- pos + len; Message)

let[@zero_alloc] missing () = invalid_arg "Itch: field absent"
let[@inline] header t = if t.code = '\000' then missing ()
let[@zero_alloc] locate t = header t; u16 t.data (t.pos + 1)
let[@zero_alloc] tracking t = header t; u16 t.data (t.pos + 3)
let[@zero_alloc] timestamp t = header t; (u16 t.data (t.pos + 5) lsl 32) lor number t 7

let[@zero_alloc] order_id t =
  match t.code with
  | 'A' | 'F' | 'E' | 'C' | 'X' | 'D' | 'U' | 'P' -> u64 t 11
  | _ -> missing ()

let[@zero_alloc] new_id t = if t.code = 'U' then u64 t 19 else missing ()

let[@zero_alloc] side t =
  match t.code with 'A' | 'F' | 'P' -> alpha t 19 | _ -> missing ()

let[@zero_alloc] qty t =
  match t.code with
  | 'A' | 'F' | 'P' -> number t 20
  | 'E' | 'C' | 'X' -> number t 19
  | 'U' -> number t 27
  | 'Q' -> u64 t 11
  | _ -> missing ()

let[@zero_alloc] price t =
  match t.code with
  | 'A' | 'F' | 'C' | 'P' -> number t 32
  | 'U' -> number t 31
  | 'Q' -> number t 27
  | _ -> missing ()

let[@zero_alloc] match_number t =
  match t.code with
  | 'E' | 'C' -> u64 t 23
  | 'P' -> u64 t 36
  | 'Q' -> u64 t 31
  | 'B' -> u64 t 11
  | _ -> missing ()

let[@zero_alloc] cross_type t =
  match t.code with 'Q' -> alpha t 39 | 'I' -> alpha t 48 | _ -> missing ()

let[@inline] index i width = if i < 0 || i >= width then invalid_arg "Itch: index out of bounds"

let[@zero_alloc] stock t i =
  index i 8;
  match t.code with
  | 'R' | 'H' | 'h' -> alpha t (11 + i)
  | 'A' | 'F' | 'P' -> alpha t (24 + i)
  | 'Q' -> alpha t (19 + i)
  | 'I' -> alpha t (28 + i)
  | _ -> missing ()

let[@zero_alloc] attribution t i = index i 4; if t.code = 'F' then alpha t (36 + i) else missing ()
let[@zero_alloc] printable t = if t.code = 'C' then alpha t 31 else missing ()
let[@zero_alloc] event t = if t.code = 'S' then alpha t 11 else missing ()
let[@zero_alloc] trading_state t = if t.code = 'H' then alpha t 19 else missing ()
let[@zero_alloc] reserved t = if t.code = 'H' then alpha t 20 else missing ()
let[@zero_alloc] reason t i = index i 4; if t.code = 'H' then alpha t (21 + i) else missing ()

let[@zero_alloc] halt_market t = if t.code = 'h' then alpha t 19 else missing ()
let[@zero_alloc] halt_action t = if t.code = 'h' then alpha t 20 else missing ()

let[@inline] directory t = if t.code <> 'R' then missing ()
let[@zero_alloc] market_category t = directory t; alpha t 19
let[@zero_alloc] financial_status t = directory t; alpha t 20
let[@zero_alloc] round_lot_size t = directory t; number t 21
let[@zero_alloc] round_lots_only t = directory t; alpha t 25
let[@zero_alloc] issue_classification t = directory t; alpha t 26
let[@zero_alloc] issue_subtype t i = directory t; index i 2; alpha t (27 + i)
let[@zero_alloc] authenticity t = directory t; alpha t 29
let[@zero_alloc] short_sale_threshold t = directory t; alpha t 30
let[@zero_alloc] ipo t = directory t; alpha t 31
let[@zero_alloc] luld_tier t = directory t; alpha t 32
let[@zero_alloc] etp t = directory t; alpha t 33
let[@zero_alloc] leverage_factor t = directory t; number t 34
let[@zero_alloc] inverse t = directory t; alpha t 38

let[@inline] imbalance t = if t.code <> 'I' then missing ()
let[@zero_alloc] paired_shares t = imbalance t; u64 t 11
let[@zero_alloc] imbalance_shares t = imbalance t; u64 t 19
let[@zero_alloc] imbalance_direction t = imbalance t; alpha t 27
let[@zero_alloc] far_price t = imbalance t; number t 36
let[@zero_alloc] near_price t = imbalance t; number t 40
let[@zero_alloc] reference_price t = imbalance t; number t 44
let[@zero_alloc] price_variation t = imbalance t; alpha t 49
