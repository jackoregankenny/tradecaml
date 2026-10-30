(* Bar chart styles, as on TradingView, and the series some of them draw.

   Candles, hollow candles and OHLC bars draw the bars themselves (see
   Candles' layouts). Heikin-Ashi draws candles of derived bars; line, area
   and baseline draw the closes. Both derived series are kept in step with
   the source incrementally: like the indicators, they recompute from the
   first bar edited or appended since the last sync, so a live tick costs one
   step and a prepend a full pass. *)

type t = Candles | Hollow | Bars | Heikin_ashi | Line | Area | Baseline

let all = [ Candles; Hollow; Bars; Heikin_ashi; Line; Area; Baseline ]

let name = function
  | Candles -> "candles" | Hollow -> "hollow" | Bars -> "bars" | Heikin_ashi -> "heikin-ashi"
  | Line -> "line" | Area -> "area" | Baseline -> "baseline"

let label = function
  | Candles -> "Candles" | Hollow -> "Hollow candles" | Bars -> "Bars" | Heikin_ashi -> "Heikin Ashi"
  | Line -> "Line" | Area -> "Area" | Baseline -> "Baseline"

let of_name s = List.find_opt (fun t -> String.equal (name t) s) all

let layout = function
  | Candles | Heikin_ashi -> Candles.Body
  | Hollow -> Candles.Hollow
  | Bars -> Candles.Ohlc
  | Line | Area | Baseline -> Candles.Hidden

(* ---- Derived series ---- *)

let no_bars = Bars.create ~capacity:1 ()

type derived = {
  mutable c_owner : Bars.t;
  mutable c_ver : int;
  mutable closes : Series.t;
  mutable h_owner : Bars.t;
  mutable h_ver : int;
  mutable ha : Bars.t;
}

let derived () =
  { c_owner = no_bars; c_ver = -1; closes = Series.indexed (); h_owner = no_bars; h_ver = -1;
    ha = Bars.create () }

(* First bar to recompute: everything for new source bars or too many edits. *)
let from_index b ~owner ~ver ~len =
  if owner != b then 0 else Int.min (Bars.min_edit_since b ver) len

let closes d b =
  let n = Bars.length b in
  let from = from_index b ~owner:d.c_owner ~ver:d.c_ver ~len:(Series.length d.closes) in
  if from = 0 then d.closes <- Series.indexed ~capacity:(n + (n / 8) + 64) ();
  if from < n then begin
    Series.reserve d.closes n;
    let ys = Series.unsafe_ys d.closes and c = Bars.unsafe_close b in
    Float.Array.blit c from ys from (n - from);
    Series.commit d.closes ~from ~len:n
  end;
  d.c_owner <- b;
  d.c_ver <- Bars.version b;
  d.closes

(* Heikin-Ashi: close = average of OHLC; open = midpoint of the previous HA
   open and close (the first bar's (open + close) / 2); high and low widened
   to include them. *)
let heikin_ashi d b =
  let n = Bars.length b in
  let from = from_index b ~owner:d.h_owner ~ver:d.h_ver ~len:(Bars.length d.ha) in
  if from = 0 then d.ha <- Bars.create ~capacity:(n + (n / 8) + 64) ();
  let ha = d.ha in
  for i = from to n - 1 do
    let o = Bars.open_ b i and h = Bars.high b i and l = Bars.low b i and c = Bars.close b i in
    let close = (o +. h +. l +. c) /. 4. in
    let open_ =
      if i = 0 then (o +. c) /. 2. else (Bars.open_ ha (i - 1) +. Bars.close ha (i - 1)) /. 2.
    in
    let high = Float.max h (Float.max open_ close) and low = Float.min l (Float.min open_ close) in
    let volume = Bars.volume b i in
    if i < Bars.length ha then Bars.set ha i ~open_ ~high ~low ~close ~volume
    else Bars.append ha ~time:(Bars.time b i) ~open_ ~high ~low ~close ~volume
  done;
  d.h_owner <- b;
  d.h_ver <- Bars.version b;
  ha
