open Pure
open Wire

type t = writer

let[@zero_alloc] int (w @ local) k n = check_tag k; integer w k n
let[@zero_alloc] time (w @ local) k ns = check_tag k; timestamp w k ns
let[@zero_alloc] string (w @ local) k s = check_tag k; check_text s; field w k s
let[@zero_alloc] char (w @ local) k c =
  check_tag k;
  if c = '\001' then invalid_arg "Fix: separator in a value";
  tag w k; add w c; separator w

let[@zero_alloc] bool (w @ local) k b = char w k (if b then 'Y' else 'N')
let[@zero_alloc] data (w @ local) ~length:len k s =
  check_tag k;
  if length s = 0 then invalid_arg "Fix: empty value";
  if data_after len <> k then invalid_arg "Fix: no such pair of length and data";
  int w len (length s); field w k s

let[@zero_alloc] scaled (w @ local) k n ~places:p =
  check_tag k; check_places p; tag w k;
  if n < 0 then add w '-';
  let scale = ref 1 in
  for _ = 1 to p do scale := !scale * 10 done;
  digits w (n / !scale) 1;
  let frac = n mod !scale in
  if frac <> 0 then begin
    add w '.'; digits w frac p;
    while get w.bytes (w.pos-1) = '0' do w.pos <- w.pos-1 done
  end;
  separator w
