(* Bar chart styles, as on TradingView, and the series some of them draw.

   Candles, hollow candles and OHLC bars draw the bars themselves (see
   Candles' layouts). Session volume profile draws candles with a profile per
   session behind them, TPO a time-price profile per session instead of
   candles (see Sessions). Heikin-Ashi draws candles of derived bars; line, area
   and baseline draw the closes. Both derived series are kept in step with
   the source incrementally: like the indicators, they recompute from the
   first bar edited or appended since the last sync, so a live tick costs one
   step and a prepend a full pass. *)

type t =
  | Candles | Hollow | Volume_candles | Heikin_ashi | Bars | High_low | Columns | Line | Markers | Step
  | Area | Hlc_area | Baseline | Svp | Tpo | Footprint | Heatmap | Renko | Line_break | Kagi
  | Point_figure

let all =
  [ Candles; Hollow; Volume_candles; Heikin_ashi; Bars; High_low; Columns; Line; Markers; Step; Area;
    Hlc_area; Baseline; Svp; Tpo; Footprint; Heatmap; Renko; Line_break; Kagi; Point_figure ]

let name = function
  | Candles -> "candles" | Hollow -> "hollow" | Volume_candles -> "volume-candles"
  | Heikin_ashi -> "heikin-ashi" | Bars -> "bars" | High_low -> "high-low" | Columns -> "columns"
  | Line -> "line" | Markers -> "line-markers" | Step -> "step-line" | Area -> "area"
  | Hlc_area -> "hlc-area" | Baseline -> "baseline" | Svp -> "svp" | Tpo -> "tpo"
  | Footprint -> "footprint" | Heatmap -> "heatmap" | Renko -> "renko" | Line_break -> "line-break"
  | Kagi -> "kagi" | Point_figure -> "point-figure"

let label = function
  | Candles -> "Candles" | Hollow -> "Hollow candles" | Volume_candles -> "Volume candles"
  | Heikin_ashi -> "Heikin Ashi" | Bars -> "Bars" | High_low -> "High-low" | Columns -> "Columns"
  | Line -> "Line" | Markers -> "Line with markers" | Step -> "Step line" | Area -> "Area"
  | Hlc_area -> "HLC area" | Baseline -> "Baseline" | Svp -> "Session volume profile"
  | Tpo -> "TPO" | Footprint -> "Footprint" | Heatmap -> "Liquidity heatmap"
  | Renko -> "Renko" | Line_break -> "Line break" | Kagi -> "Kagi" | Point_figure -> "Point & figure"

let of_name s = List.find_opt (fun t -> String.equal (name t) s) all

let layout = function
  | Candles | Heikin_ashi | Svp | Footprint | Renko | Line_break -> Candles.Body
  | Hollow -> Candles.Hollow
  | Volume_candles -> Candles.Volume_width
  | Bars -> Candles.Ohlc
  | High_low -> Candles.High_low
  | Columns -> Candles.Columns
  | Hlc_area -> Candles.Band
  | Line | Markers | Step | Area | Baseline | Tpo | Heatmap | Kagi | Point_figure -> Candles.Hidden

let bricks = function
  | Renko -> Some Bricks.Renko
  | Line_break -> Some Bricks.Line_break
  | Kagi -> Some Bricks.Kagi
  | Point_figure -> Some Bricks.Point_figure
  | _ -> None

(* ---- Derived series ---- *)

let no_bars = Bars.create ()

type derived = {
  mutable c_owner : Bars.t;
  mutable c_ver : int;
  mutable c_org : int;
  mutable closes : Series.t;
  mutable h_owner : Bars.t;
  mutable h_ver : int;
  mutable h_org : int;
  mutable ha : Bars.t;
}

let derived () =
  { c_owner = no_bars; c_ver = -1; c_org = 0; closes = Series.indexed (); h_owner = no_bars;
    h_ver = -1; h_org = 0; ha = Bars.create () }

(* Lowest source bar edited (an index now), or 0 to start over. *)
let first_edit b ~owner ~ver = if owner != b then 0 else Bars.min_edit_since b ver

(* The source close column covers [0,n). reserve makes the suffix
   writable and front makes [0,k) writable, where k <= n. *)
let[@zero_alloc] copy_closes s c ~from ~n =
  Series.reserve s n;
  let ys = Series.unsafe_ys s in
  for i = from to n - 1 do
    Column.set ys i (Column.get c i)
  done;
  Series.commit s ~from ~len:n

let closes d b =
  let n = Bars.length b and c = Bars.unsafe_close b in
  let e = first_edit b ~owner:d.c_owner ~ver:d.c_ver in
  if e = 0 then begin
    d.closes <- Series.indexed ();
    d.c_org <- Bars.origin b
  end;
  let s = d.closes in
  (* History in front: only the new closes. *)
  let k = d.c_org - Bars.origin b in
  if k > 0 then begin
    Series.front s k;
    let ys = Series.unsafe_ys s in
    for i = 0 to k - 1 do
      Column.set ys i (Column.get c i)
    done;
    Series.touched s 0 k
  end;
  let from = Int.min e (Series.length s) in
  if from < n then copy_closes s c ~from ~n;
  d.c_owner <- b;
  d.c_org <- Bars.origin b;
  d.c_ver <- Bars.version b;
  s

(* Heikin-Ashi bar [i] of [ha] from source bar [i] and HA bar [i - 1]:
   close = average of OHLC; open = midpoint of the previous HA open and
   close (the first bar's (open + close) / 2); high and low widened to
   include them. Sets the bar, or appends it when [i] is [ha]'s length. *)
let[@zero_alloc] ha_bar ha b i =
  let o = Bars.open_ b i and h = Bars.high b i and l = Bars.low b i and c = Bars.close b i in
  let close = (o +. h +. l +. c) /. 4. in
  let open_ =
    if i = 0 then (o +. c) /. 2. else (Bars.open_ ha (i - 1) +. Bars.close ha (i - 1)) /. 2.
  in
  let high = Float.max h (Float.max open_ close) and low = Float.min l (Float.min open_ close) in
  if i < Bars.length ha then Bars.set ha i ~open_ ~high ~low ~close ~volume:(Bars.volume b i)
  else Bars.append ha ~time:(Bars.time b i) ~open_ ~high ~low ~close ~volume:(Bars.volume b i)

let heikin_ashi d b =
  let n = Bars.length b in
  let e = first_edit b ~owner:d.h_owner ~ver:d.h_ver in
  if e = 0 then begin
    d.ha <- Bars.create ();
    d.h_org <- Bars.origin b
  end;
  let ha = d.ha in
  let k = d.h_org - Bars.origin b in
  if k > 0 then begin
    let older = Bars.create () in
    for i = 0 to k - 1 do
      ha_bar older b i
    done;
    Bars.prepend ha older;
    (* The open is an average with weight 1/2 on the past: old bars agree
       with the new start within a few dozen steps. *)
    let i = ref k and go = ref true in
    while !go && !i < Bars.length ha do
      let was = Bars.open_ ha !i in
      ha_bar ha b !i;
      if Float.abs (Bars.open_ ha !i -. was) <= 1e-10 *. Float.abs was then go := false;
      incr i
    done
  end;
  for i = Int.min e (Bars.length ha) to n - 1 do
    ha_bar ha b i
  done;
  d.h_owner <- b;
  d.h_org <- Bars.origin b;
  d.h_ver <- Bars.version b;
  ha
