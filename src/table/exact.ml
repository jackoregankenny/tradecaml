let hex = "0123456789abcdef"

(* Hex digits of a non-negative integral float. Floats, not ints, because
   js_of_ocaml ints are 32 bits and a mantissa is 53. *)
let rec hex_digits b m =
  if m > 0. then begin
    let d = Float.rem m 16. in
    hex_digits b ((m -. d) /. 16.);
    Buffer.add_char b hex.[Float.to_int d]
  end

let hex_literal v =
  let m, e = Float.frexp (Float.abs v) in
  let b = Buffer.create 24 in
  Buffer.add_string b (if v < 0. then "-0x" else "0x");
  hex_digits b (Float.ldexp m 53);
  Buffer.add_string b ("p" ^ string_of_int (e - 53));
  Buffer.contents b

let rec shortest v d =
  if d > 9 then hex_literal v
  else
    let s = Scale.Text.fixed d v in
    match float_of_string_opt s with Some x when Float.equal x v -> s | _ -> shortest v (d + 1)

let to_string v =
  if Float.is_nan v then "nan"
  else if v = Float.infinity then "inf"
  else if v = Float.neg_infinity then "-inf"
  else if v = 0. then if Float.sign_bit v then "-0" else "0"
  else shortest v 0
