(* Number formatting without Printf. Printf drags ~40 KB of format
   interpreter into a js_of_ocaml bundle and is slow per call; charts only
   need fixed-point decimals, digit grouping and zero padding. *)

external get : ('a : value mod separable). 'a iarray -> int -> 'a @@ portable = "%array_safe_get"

let pow10 = [: 1.; 10.; 100.; 1e3; 1e4; 1e5; 1e6; 1e7; 1e8; 1e9 :]

let zero_pad width n =
  let s = string_of_int n in
  let k = width - String.length s in
  if k <= 0 then s else String.make k '0' ^ s

let pad2 n = zero_pad 2 n

(* Digits of a non-negative integral float. Native ints are 63-bit but
   js_of_ocaml ints are 32-bit, so split into 9-digit limbs. *)
let rec int_digits x =
  if x < 1e9 then string_of_int (int_of_float x)
  else
    let hi = Float.floor (x /. 1e9) in
    int_digits hi ^ zero_pad 9 (int_of_float (x -. (hi *. 1e9)))

(* Above 2^53 dividing by ten can lose low digits. Peel off 16 binary
   digits at a time, rebuilding in base 10000 so even the intermediate
   products fit in a browser int. Only needed for very large integers. *)
let large_digits x =
  let rec scale carry = function
    | [] when carry = 0 -> []
    | [] -> (carry mod 10000) :: scale (carry / 10000) []
    | h :: t ->
        let n = (h lsl 16) + carry in
        (n mod 10000) :: scale (n / 10000) t
  in
  let rec limbs x =
    if x < 10000. then [int_of_float x]
    else
      let q = Float.floor (x /. 65536.) in
      scale (int_of_float (x -. (q *. 65536.))) (limbs q)
  in
  match List.rev (limbs x) with
  | [] -> assert false
  | h :: t -> string_of_int h ^ String.concat "" (List.map (zero_pad 4) t)

let fixed decimals v =
  if Float.is_nan v then "NaN"
  else if Float.abs v = infinity then if v > 0. then "inf" else "-inf"
  else begin
    let d = Int.max 0 (Int.min 9 decimals) in
    let p = get pow10 d in
    let a = Float.abs v in
    let r = Float.round (a *. p) in
    let ip, frac =
      if r < 0x1p52 then
        let ip = Float.floor (r /. p) in
        ip, int_of_float (r -. (ip *. p))
      else
        (* Round just the fraction so a large integer part cannot swallow it. *)
        let ip = Float.floor a in
        let f = Float.round ((a -. ip) *. p) in
        if f = p then ip +. 1., 0 else ip, int_of_float f
    in
    let s = if ip >= 9e15 then large_digits ip else int_digits ip in
    let s = if d = 0 then s else s ^ "." ^ zero_pad d frac in
    if v < 0. && (ip > 0. || frac > 0) then "-" ^ s else s
  end

(* Insert ',' every three digits of the integer part of a decimal string. *)
let group s =
  let neg = String.length s > 0 && s.[0] = '-' in
  let start = if neg then 1 else 0 in
  let stop = match String.index_opt s '.' with Some i -> i | None -> String.length s in
  let n = stop - start in
  if n <= 4 then s
  else begin
    let b = Buffer.create (String.length s + (n / 3)) in
    if neg then Buffer.add_char b '-';
    for i = start to stop - 1 do
      if i > start && (stop - i) mod 3 = 0 then Buffer.add_char b ',';
      Buffer.add_char b s.[i]
    done;
    Buffer.add_string b (String.sub s stop (String.length s - stop));
    Buffer.contents b
  end

let number ~decimals v = group (fixed decimals v)

(* Short magnitudes for volumes: "950", "12.3K", "4.56M", "1.2B". Under a
   hundredth, two digits past the zeros: "0.00035". *)
let compact v =
  let a = Float.abs v in
  let scaled d suffix =
    let x = v /. d in
    fixed (if Float.abs x >= 100. then 0 else if Float.abs x >= 10. then 1 else 2) x ^ suffix
  in
  if a >= 1e9 then scaled 1e9 "B"
  else if a >= 1e6 then scaled 1e6 "M"
  else if a >= 1e3 then scaled 1e3 "K"
  else if a >= 100. || Float.round a = a then fixed 0 v
  else fixed (if a >= 0.01 then 2 else 1 + int_of_float (Float.ceil (-.log10 a))) v

(* ---- Text that reads back exactly ---- *)

(* Hex digits of a non-negative integral float. Floats, not ints, because
   js_of_ocaml ints are 32 bits and a mantissa is 53. *)
let rec hex_digits m =
  if m = 0. then ""
  else
    let d = Float.rem m 16. in
    hex_digits ((m -. d) /. 16.) ^ String.make 1 "0123456789abcdef".[Float.to_int d]

let hex_literal v =
  let m, e = Float.frexp (Float.abs v) in
  (if v < 0. then "-0x" else "0x") ^ hex_digits (Float.ldexp m 53) ^ "p" ^ string_of_int (e - 53)

let exact v =
  let rec shortest d =
    if d > 9 then hex_literal v
    else
      let s = fixed d v in
      if Float.equal (float_of_string s) v then s else shortest (d + 1)
  in
  if Float.is_nan v then "nan" else if v = 0. && Float.sign_bit v then "-0" else shortest 0
