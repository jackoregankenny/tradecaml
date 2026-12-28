(* The simple version: any change marks every bar stale, and the next read
   goes through every row again, once for the averages and once more for how
   far each row is from its average. *)

type tally = { rows : int array; total : float array; spread : float array }
type group = #{ rows : int; total : float#; mean : float#; error : float# }

type chart = {
  bins : int;
  mutable first : int;
  mutable last : int;
  mutable shown : tally;
  mutable whole : tally;
}

type row = { outcome : float; bars : int array }  (* [missing] for an unknown bar *)

type t = {
  charts : chart array;
  mutable table : row array;  (* the first [length] are real *)
  mutable length : int;
  mutable stale : bool;
  mutable kept : tally;
  mutable all : tally;
}

let missing = 255
let tally bins = { rows = Array.make bins 0; total = Array.make bins 0.; spread = Array.make bins 0. }

let create ~bins =
  if bins = [||] then invalid_arg "Charts.create: no charts";
  let chart bins =
    if bins < 1 || bins > 255 then invalid_arg "Charts.create: need 1 to 255 bars";
    { bins; first = -1; last = -1; shown = tally bins; whole = tally bins }
  in
  { charts = Array.map chart bins; table = [||]; length = 0; stale = false; kept = tally 1; all = tally 1 }

let charts t = Array.length t.charts
let length t = t.length
let chart t c = if c < 0 || c >= charts t then invalid_arg "Charts: no such chart" else t.charts.(c)
let bins t ~chart:c = (chart t c).bins

let add t ~outcome bars =
  if Float.is_nan outcome || Float.abs outcome > 1e100 then invalid_arg "Charts.add: outcome out of range";
  if Array.length bars <> charts t then invalid_arg "Charts.add: one bar per chart";
  Array.iteri (fun c bar -> if bar < -1 || bar >= t.charts.(c).bins then invalid_arg "Charts.add: no such bar") bars;
  let row = { outcome; bars = Array.map (fun bar -> if bar < 0 then missing else bar) bars } in
  if t.length = Array.length t.table then t.table <- Array.append t.table (Array.make (Int.max 256 t.length) row);
  t.table.(t.length) <- row;
  t.length <- t.length + 1;
  t.stale <- true

let excludes c bar = c.first >= 0 && (bar < c.first || bar > c.last)

(* Tell [count] every place where each row belongs. *)
let visit t count =
  for i = 0 to t.length - 1 do
    let { outcome; bars } = t.table.(i) in
    count t.all 0 outcome;
    let out = ref 0 in
    Array.iteri (fun j c -> if excludes c bars.(j) then incr out) t.charts;
    if !out = 0 then count t.kept 0 outcome;
    Array.iteri (fun j c ->
        let bar = bars.(j) in
        if bar <> missing then begin
          count c.whole bar outcome;
          (* Inside every other chart's selection. *)
          if !out = 0 || (!out = 1 && excludes c bar) then count c.shown bar outcome
        end)
      t.charts
  done

let refresh t =
  if t.stale then begin
    t.stale <- false;
    t.kept <- tally 1;
    t.all <- tally 1;
    Array.iter (fun c -> c.shown <- tally c.bins; c.whole <- tally c.bins) t.charts;
    visit t (fun y i v ->
        y.rows.(i) <- y.rows.(i) + 1;
        y.total.(i) <- y.total.(i) +. v);
    visit t (fun y i v ->
        let off = v -. (y.total.(i) /. float y.rows.(i)) in
        y.spread.(i) <- y.spread.(i) +. (off *. off))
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
  if i < 0 || i >= Array.length y.rows then invalid_arg "Charts: no such bar";
  let rows = y.rows.(i) and total = y.total.(i) in
  let n = float rows in
  let mean = if rows = 0 then nan else total /. n in
  let error = if rows < 2 then nan else sqrt (y.spread.(i) /. (n -. 1.) /. n) in
  #{ rows; total = Float_u.of_float total; mean = Float_u.of_float mean; error = Float_u.of_float error }

let bar t ~chart:c i = refresh t; group (chart t c).shown i
let whole t ~chart:c i = refresh t; group (chart t c).whole i
let kept t = refresh t; group t.kept 0
let all t = refresh t; group t.all 0

let outcome t row = t.table.(row).outcome
let place t ~chart row = t.table.(row).bars.(chart)
