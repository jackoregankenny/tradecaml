(* The simple version: any change marks every bar stale, and the next read
   goes through every row again. *)

type tally = { rows : int array; total : Float.Array.t; squares : Float.Array.t }
type group = #{ rows : int; total : float#; mean : float#; error : float# }

type chart = {
  bins : int;
  mutable column : Bytes.t;  (* each row's bar, [missing] if unknown *)
  mutable first : int;
  mutable last : int;
  shown : tally;
  whole : tally;
}

type t = {
  charts : chart array;
  mutable outcomes : Float.Array.t;
  mutable length : int;
  mutable stale : bool;
  kept : tally;
  all : tally;
}

let missing = 255

let tally bins =
  { rows = Array.make bins 0; total = Float.Array.make bins 0.; squares = Float.Array.make bins 0. }

let clear_tally (y : tally) =
  let n = Array.length y.rows in
  Array.fill y.rows 0 n 0;
  Float.Array.fill y.total 0 n 0.;
  Float.Array.fill y.squares 0 n 0.

let count (y : tally) i v =
  y.rows.(i) <- y.rows.(i) + 1;
  Float.Array.set y.total i (Float.Array.get y.total i +. v);
  Float.Array.set y.squares i (Float.Array.get y.squares i +. (v *. v))

let create ~bins =
  if bins = [||] then invalid_arg "Charts.create: no charts";
  let chart bins =
    if bins < 1 || bins > 255 then invalid_arg "Charts.create: need 1 to 255 bars";
    { bins; column = Bytes.create 0; first = -1; last = -1; shown = tally bins; whole = tally bins }
  in
  { charts = Array.map chart bins; outcomes = Float.Array.create 0; length = 0; stale = false;
    kept = tally 1; all = tally 1 }

let charts t = Array.length t.charts
let length t = t.length

let chart t c = if c < 0 || c >= Array.length t.charts then invalid_arg "Charts: no such chart" else t.charts.(c)
let bins t ~chart:c = (chart t c).bins

let grow t =
  let need = Int.max 256 (2 * t.length) in
  let outcomes = Float.Array.make need 0. in
  Float.Array.blit t.outcomes 0 outcomes 0 t.length;
  t.outcomes <- outcomes;
  Array.iter (fun c ->
      let column = Bytes.make need '\000' in
      Bytes.blit c.column 0 column 0 t.length;
      c.column <- column)
    t.charts

let add t ~outcome bars =
  if not (Float.is_finite outcome) then invalid_arg "Charts.add: outcome isn't finite";
  if Array.length bars <> Array.length t.charts then invalid_arg "Charts.add: one bar per chart";
  Array.iteri (fun c bar -> if bar < -1 || bar >= t.charts.(c).bins then invalid_arg "Charts.add: no such bar") bars;
  if t.length = Float.Array.length t.outcomes then grow t;
  Float.Array.set t.outcomes t.length outcome;
  Array.iteri (fun c bar ->
      let chart = t.charts.(c) in
      Bytes.set_uint8 chart.column t.length (if bar < 0 then missing else bar);
      if bar >= 0 then count chart.whole bar outcome)
    bars;
  count t.all 0 outcome;
  t.length <- t.length + 1;
  t.stale <- true

let narrowed c = c.first >= 0
let excludes c row =
  narrowed c && (let bar = Bytes.get_uint8 c.column row in bar < c.first || bar > c.last)

let refresh t =
  if t.stale then begin
    t.stale <- false;
    clear_tally t.kept;
    Array.iter (fun c -> clear_tally c.shown) t.charts;
    for row = 0 to t.length - 1 do
      let v = Float.Array.get t.outcomes row in
      let out = Array.fold_left (fun n c -> if excludes c row then n + 1 else n) 0 t.charts in
      if out = 0 then count t.kept 0 v;
      Array.iter (fun c ->
          (* Inside every other chart's selection. *)
          let bar = Bytes.get_uint8 c.column row in
          if bar <> missing && (out = 0 || (out = 1 && excludes c row)) then count c.shown bar v)
        t.charts
    done
  end

let focus t ~chart:c = ignore (chart t c : chart)

let select t ~chart:c ~first ~last =
  let c = chart t c in
  if first < 0 || last < first || last >= c.bins then invalid_arg "Charts.select: bad range";
  c.first <- first;
  c.last <- last;
  t.stale <- true

let clear t ~chart:c =
  let c = chart t c in
  c.first <- -1;
  c.last <- -1;
  t.stale <- true

let first t ~chart:c = (chart t c).first
let last t ~chart:c = (chart t c).last

let group (y : tally) i =
  let rows = y.rows.(i) in
  let total = Float.Array.get y.total i and squares = Float.Array.get y.squares i and n = Float.of_int rows in
  let mean = if rows = 0 then Float.nan else total /. n in
  let spread = Float.max 0. (squares -. (total *. mean)) in
  let error = if rows < 2 then Float.nan else Float.sqrt (spread /. (n -. 1.) /. n) in
  #{ rows; total = Float_u.of_float total; mean = Float_u.of_float mean; error = Float_u.of_float error }

let read (y : tally) i =
  if i < 0 || i >= Array.length y.rows then invalid_arg "Charts: no such bar";
  group y i

let bar t ~chart:c i = refresh t; read (chart t c).shown i
let whole t ~chart:c i = read (chart t c).whole i
let kept t = refresh t; group t.kept 0
let all t = group t.all 0

let outcome t row = Float.Array.get t.outcomes row
let place t ~chart row = Bytes.get_uint8 t.charts.(chart).column row
