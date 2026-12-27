(* A sequential encoder: append fields in wire order and remember each
   value for its reader. No offsets or size table from the decoder. *)
open Itch

let random = Random.State.make [| 912 |]
let byte () = Random.State.int random 256
let char () = Char.chr (byte ())

let encode ~maximal code =
  let body = Buffer.create 64 and checks = ref [] and wide = ref [] in
  let check f = checks := f :: !checks in
  let number width get =
    if width = 8 then wide := Buffer.length body :: !wide;
    let value = ref 0 in
    for i = 1 to width do
      let mask = if i = 1 && width = 8 then 63 else 255 in
      let b = if maximal then mask else byte () land mask in
      value := !value * 256 + b;
      Buffer.add_char body (Char.chr b)
    done;
    check (fun m -> assert (get m = !value))
  in
  let alpha get =
    let c = char () in
    Buffer.add_char body c;
    check (fun m -> assert (get m = c))
  in
  let chars n get = for i = 0 to n - 1 do alpha (fun m -> get m i) done in
  let symbol () = chars 8 stock in
  let skip n = Buffer.add_string body (String.init n (fun _ -> char ())) in
  Buffer.add_char body code;
  number 2 locate; number 2 tracking; number 6 timestamp;
  (match code with
  | 'A' | 'F' | 'P' ->
      number 8 order_id; alpha side; number 4 qty; symbol (); number 4 price;
      if code = 'F' then chars 4 attribution else if code = 'P' then number 8 match_number
  | 'E' | 'C' ->
      number 8 order_id; number 4 qty; number 8 match_number;
      if code = 'C' then (alpha printable; number 4 price)
  | 'X' -> number 8 order_id; number 4 qty
  | 'D' -> number 8 order_id
  | 'U' -> number 8 order_id; number 8 new_id; number 4 qty; number 4 price
  | 'Q' -> number 8 qty; symbol (); number 4 price; number 8 match_number; alpha cross_type
  | 'B' -> number 8 match_number
  | 'I' ->
      number 8 paired_shares; number 8 imbalance_shares; alpha imbalance_direction; symbol ();
      number 4 far_price; number 4 near_price; number 4 reference_price; alpha cross_type; alpha price_variation
  | 'S' -> alpha event
  | 'H' -> symbol (); alpha trading_state; alpha reserved; chars 4 reason
  | 'h' -> symbol (); alpha halt_market; alpha halt_action
  | 'R' ->
      symbol (); alpha market_category; alpha financial_status; number 4 round_lot_size;
      alpha round_lots_only; alpha issue_classification; chars 2 issue_subtype; alpha authenticity;
      alpha short_sale_threshold; alpha ipo; alpha luld_tier; alpha etp; number 4 leverage_factor; alpha inverse
  | 'Y' | 'N' -> skip 9 | 'L' -> skip 15 | 'V' | 'J' -> skip 24 | 'W' -> skip 1
  | 'K' -> skip 17 | 'O' -> skip 37
  | _ -> assert false);
  let frame = Buffer.create 64 in
  Buffer.add_uint16_be frame (Buffer.length body);
  Buffer.add_buffer frame body;
  Buffer.contents frame, !wide, (fun m -> List.iter (fun f -> f m) !checks)

let at_end s off n =
  let a = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (off + n) in
  for i = 0 to n - 1 do a.{off + i} <- s.[i] done;
  create a

let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let round_trip code =
  for trial = 0 to 199 do
    let s, wide, verify = encode ~maximal:(trial = 0) code in
    let n = String.length s and off = byte () in
    let m = at_end s off n in
    assert (decode m ~off = Message && kind m = code && next m = off + n);
    verify m;
    assert (decode m ~off:(next m) = Incomplete);
    verify m;
    if trial = 0 then begin
      for cut = 0 to n - 1 do
        assert (decode (at_end s off cut) ~off = Incomplete)
      done;
      let corrupt = Bytes.of_string (s ^ "x") in
      List.iter (fun len ->
          Bytes.set_uint16_be corrupt 0 len;
          assert (decode (at_end (Bytes.to_string corrupt) off (len + 2)) ~off = Wrong_length))
        [0; 1; n - 3; n - 1];
      List.iter (fun i ->
          let b = Bytes.of_string s in
          Bytes.set b (i + 2) '\064';
          assert (decode (at_end (Bytes.to_string b) off n) ~off = Overflow)) wide;
      invalid (fun () -> stock m (-1));
      invalid (fun () -> stock m 8);
      invalid (fun () -> reason m 4);
      invalid (fun () -> attribution m 4);
      invalid (fun () -> issue_subtype m 2);
      if code <> 'I' then invalid (fun () -> reference_price m);
      if code <> 'h' then invalid (fun () -> halt_action m)
    end
  done

let types = "AFECXDUPQBSRHIYLVWKJhNO"

let () =
  String.iter round_trip types;
  let sizes = Array.make 256 0 in
  String.iter (fun k ->
      let s, _, _ = encode ~maximal:false k in
      sizes.(Char.code k) <- String.length s - 2) types;
  let m = at_end "\000\001?" 7 3 in
  invalid (fun () -> timestamp m);
  assert (decode m ~off:7 = Unknown);
  List.iter (fun off -> assert (decode m ~off = Incomplete)) [min_int; -1; 9; max_int];
  for trial = 0 to 49_999 do
    let n = Random.State.int random 70 and off = byte () in
    let b = Bytes.init n (fun _ -> char ()) in
    if n >= 3 && trial mod 2 = 0 then begin
      Bytes.set_uint16_be b 0 (n - 2);
      if trial mod 4 = 0 then Bytes.set b 2 types.[Random.State.int random (String.length types)]
    end;
    let m = at_end (Bytes.to_string b) off n in
    let len = if n < 2 then -1 else Bytes.get_uint16_be b 0 in
    let result = decode m ~off in
    if n < 2 || len > n - 2 then assert (result = Incomplete)
    else if len = 0 then assert (result = Wrong_length)
    else
      let code = Bytes.get b 2 in
      let expected = sizes.(Char.code code) in
      if expected = 0 then assert (result = Unknown)
      else if expected <> len then assert (result = Wrong_length)
      else begin
        let _, wide, _ = encode ~maximal:false code in
        if List.exists (fun i -> Bytes.get_uint8 b (i + 2) >= 64) wide then assert (result = Overflow)
        else begin
          assert (result = Message && next m = off + 2 + len && kind m = code);
          ignore (timestamp m)
        end
      end
  done
