type field = Own_bid | Bid | Price | Ask | Own_ask | Bought | Sold | Bid_cum | Ask_cum

(* Sellers trade against bids, buyers against asks, so traded lots sit
   beside the resting side they hit, as in a footprint. *)
let ladder ~traded ~cumulative =
  Array.concat
    [ (if cumulative then [| Bid_cum |] else [||]);
      (if traded then [| Sold |] else [||]);
      [| Own_bid; Bid; Price; Ask; Own_ask |];
      (if traded then [| Bought |] else [||]);
      (if cumulative then [| Ask_cum |] else [||]) ]

let side = function
  | Own_bid | Bid | Sold | Bid_cum -> Some Md.Depth.Bid
  | Own_ask | Ask | Bought | Ask_cum -> Some Md.Depth.Ask
  | Price -> None

let weight = function
  | Own_bid | Own_ask -> 6
  | Bid | Ask -> 11
  | Price -> 10
  | Bought | Sold | Bid_cum | Ask_cum -> 8

let boundaries scale width cols =
  let sum = ref 0. in
  Array.init (Array.length cols + 1) (fun i ->
      if i > 0 then sum := !sum +. float_of_int (width cols.(i - 1));
      Float.round (!sum *. scale))

let fit ~width cols =
  let total = Array.fold_left (fun n f -> n + weight f) 0 cols in
  boundaries (width /. float_of_int (Int.max 1 total)) weight cols

let edges ~scale ~width cols = boundaries scale (fun c -> Int.max 4 (width c)) cols

let column (edges : float array) x =
  let rec search lo hi =
    if lo + 1 >= hi then lo
    else
      let mid = lo + (hi - lo) / 2 in
      if x < edges.(mid) then search lo mid else search mid hi
  in
  let n = Array.length edges - 1 in
  if n > 0 && x >= edges.(0) && x < edges.(n) then search 0 n else -1

let rows ~height ~totals available =
  let lines = int_of_float (available /. height) in
  Int.max 0 (lines - 1 - Bool.to_int totals)

let slot ~height ~rows y =
  if y >= height && y < height *. (1. +. float_of_int rows) then int_of_float ((y -. height) /. height)
  else -1

type stamp = { mutable fresh : bool; mutable entry : int; mutable version : int; mutable flags : int }
let stamp () = { fresh = true; entry = 0; version = 0; flags = 0 }

let[@zero_alloc] update s ~entry ~version ~flags =
  let changed = s.fresh || s.entry <> entry || s.version <> version || s.flags <> flags in
  s.fresh <- false;
  s.entry <- entry;
  s.version <- version;
  s.flags <- flags;
  changed

let shorten ~measure ~(width : float) s =
  if measure s <= width then s
  else if measure "…" > width then ""
  else
    let rec start i =
      if i > 0 && Char.code s.[i] land 0xc0 = 0x80 then start (i - 1) else i
    in
    let rec fit lo hi best =
      if lo + 1 >= hi then best
      else
        let mid = lo + (hi - lo) / 2 in
        let n = start mid in
        let candidate = String.sub s 0 n ^ "…" in
        if measure candidate <= width then fit mid hi candidate else fit lo n best
    in
    fit 0 (String.length s) "…"
