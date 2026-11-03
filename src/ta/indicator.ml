(* Technical indicators over bars, computed incrementally.

   Each output is an indexed Series (value at bar i has x = i), so it gets
   the line LOD, the min/max pyramid for autoscaling and the edit ring for
   free. Recursive state (EMA values, Wilder averages, session sums) lives
   in hidden columns. [update] recomputes only from the first bar edited or
   appended since the last call: a live tick costs one step per output.
   History added in front recomputes from the new first bar only as far as
   the values change: windows are soon past it, and recursive state forgets
   its start geometrically, so old values within 1e-10 of the new ones stay.

   Definitions follow TradingView's defaults: EMAs are seeded with the SMA
   of their first [p] inputs, RSI uses Wilder smoothing, Bollinger bands use
   the population standard deviation, VWAP restarts every UTC day. *)

type spec =
  | Sma of int
  | Ema of int
  | Bollinger of int * float
  | Rsi of int
  | Macd of int * int * int
  | Vwap

type style = Line | Histogram

type t = {
  spec : spec;
  mutable owner : Bars.t;
  mutable ver : int;
  mutable org : int;  (* the owner's origin *)
  mutable n : int;  (* bars computed *)
  mutable outs : Series.t array;
  mutable hidden : Column.t array;
}

let no_bars = Bars.create ()

let name t =
  let i = string_of_int in
  match t.spec with
  | Sma p -> "SMA " ^ i p
  | Ema p -> "EMA " ^ i p
  | Bollinger (p, k) -> "BB " ^ i p ^ " " ^ Text.fixed (if Float.round k = k then 0 else 1) k
  | Rsi p -> "RSI " ^ i p
  | Macd (f, s, g) -> "MACD " ^ i f ^ " " ^ i s ^ " " ^ i g
  | Vwap -> "VWAP"

let output_names t =
  match t.spec with
  | Bollinger _ -> [| "Basis"; "Upper"; "Lower" |]
  | Macd _ -> [| "MACD"; "Signal"; "Histogram" |]
  | _ -> [| name t |]

let styles t =
  match t.spec with Macd _ -> [| Line; Line; Histogram |] | _ -> Array.map (fun _ -> Line) (output_names t)

let hidden_count = function
  | Rsi _ -> 2 (* Wilder average gain, loss *)
  | Macd _ -> 2 (* fast, slow EMA *)
  | Vwap -> 2 (* session sum of price * volume, of volume *)
  | Sma _ | Ema _ | Bollinger _ -> 0

let overlay t = match t.spec with Sma _ | Ema _ | Bollinger _ | Vwap -> true | Rsi _ | Macd _ -> false
let fixed_range t = match t.spec with Rsi _ -> Some (0., 100.) | _ -> None

let levels t =
  match t.spec with Rsi _ -> [| 30.; 70. |] | Macd _ -> [| 0. |] | _ -> [||]

let valid spec =
  let pos p = p >= 1 && p <= 100_000 in
  match spec with
  | Sma p | Ema p | Rsi p -> pos p
  | Bollinger (p, k) -> pos p && k > 0.
  | Macd (f, s, g) -> pos f && pos s && pos g
  | Vwap -> true

let create spec =
  if not (valid spec) then invalid_arg "Indicator.create: bad parameters";
  let t = { spec; owner = no_bars; org = 0; ver = -1; n = 0; outs = [||]; hidden = [||] } in
  t.outs <- Array.init (Array.length (output_names t)) (fun _ -> Series.indexed ());
  t.hidden <- Array.init (hidden_count spec) (fun _ -> Column.create ());
  t

let spec t = t.spec
let outputs t = t.outs
let value t k i = Series.y t.outs.(k) i

(* ---- Building blocks: plain loops over float columns ----

   Outputs are written straight into their series' arrays (see
   Series.reserve / commit), so a full computation is a few tight passes. *)

let[@inline] get a i = Column.get a i
let[@inline] set a i v = Column.set a i v

(* Unboxed result: a plain float returned from a function that isn't
   inlined would be allocated. *)
let[@zero_alloc] window_sum src j p : float# =
  let s = ref 0. in
  for m = j - p + 1 to j do
    s := !s +. get src m
  done;
  Float_u.of_float !s

(* SMA of [src] (valid from [first]) into [dst] for bars [from, n). *)
let[@zero_alloc] sma ~src ~dst ~first ~p ~from ~n =
  let start = first + p - 1 and fp = float_of_int p in
  for i = from to Int.min n start - 1 do set dst i nan done;
  let i0 = Int.max from start in
  if i0 < n then begin
    let sum = ref (Float_u.to_float (window_sum src i0 p)) in
    set dst i0 (!sum /. fp);
    for i = i0 + 1 to n - 1 do
      sum := !sum +. get src i -. get src (i - p);
      set dst i (!sum /. fp)
    done
  end

(* EMA of [src] (valid from [first]) into [dst], seeded with the SMA of its
   first [p] values; reads dst.(from - 1). *)
let[@zero_alloc] ema ~src ~dst ~first ~p ~from ~n =
  let alpha = 2. /. float_of_int (p + 1) in
  let seed = first + p - 1 in
  for i = from to n - 1 do
    if i < seed then set dst i nan
    else if i = seed then set dst i (Float_u.to_float (window_sum src i p) /. float_of_int p)
    else set dst i ((alpha *. get src i) +. ((1. -. alpha) *. get dst (i - 1)))
  done

(* ---- Recompute bars [from, n) ---- *)

let[@zero_alloc] recompute t b ~from ~n =
  let close = Bars.unsafe_close b in
  let out k = Series.unsafe_ys t.outs.(k) and hid k = t.hidden.(k) in
  match t.spec with
  | Sma p -> sma ~src:close ~dst:(out 0) ~first:0 ~p ~from ~n
  | Ema p -> ema ~src:close ~dst:(out 0) ~first:0 ~p ~from ~n
  | Bollinger (p, k) ->
      let basis = out 0 and up = out 1 and lo = out 2 in
      sma ~src:close ~dst:basis ~first:0 ~p ~from ~n;
      for i = from to n - 1 do
        if i < p - 1 then (set up i nan; set lo i nan)
        else begin
          let m = get basis i in
          let v = ref 0. in
          for j = i - p + 1 to i do
            let d = get close j -. m in
            v := !v +. (d *. d)
          done;
          let sd = sqrt (!v /. float_of_int p) in
          set up i (m +. (k *. sd));
          set lo i (m -. (k *. sd))
        end
      done
  | Rsi p ->
      let fp = float_of_int p and ag = hid 0 and al = hid 1 and r = out 0 in
      for i = from to n - 1 do
        if i < p then (set ag i nan; set al i nan; set r i nan)
        else begin
          if i = p then begin
            let g = ref 0. and l = ref 0. in
            for j = 1 to p do
              let d = get close j -. get close (j - 1) in
              if d > 0. then g := !g +. d else l := !l -. d
            done;
            set ag i (!g /. fp);
            set al i (!l /. fp)
          end
          else begin
            let d = get close i -. get close (i - 1) in
            let g = if d > 0. then d else 0. and l = if d < 0. then -.d else 0. in
            set ag i (((get ag (i - 1) *. (fp -. 1.)) +. g) /. fp);
            set al i (((get al (i - 1) *. (fp -. 1.)) +. l) /. fp)
          end;
          let a = get ag i and l = get al i in
          set r i (if l = 0. then (if a = 0. then 50. else 100.) else 100. -. (100. /. (1. +. (a /. l))))
        end
      done
  | Macd (f, s, g) ->
      let fast = hid 0 and slow = hid 1 and macd = out 0 and signal = out 1 and hist = out 2 in
      ema ~src:close ~dst:fast ~first:0 ~p:f ~from ~n;
      ema ~src:close ~dst:slow ~first:0 ~p:s ~from ~n;
      let first = Int.max f s - 1 in
      for i = from to n - 1 do
        set macd i (if i < first then nan else get fast i -. get slow i)
      done;
      ema ~src:macd ~dst:signal ~first ~p:g ~from ~n;
      for i = from to n - 1 do
        set hist i (get macd i -. get signal i)
      done
  | Vwap ->
      let time = Bars.unsafe_time b and h = Bars.unsafe_high b and l = Bars.unsafe_low b in
      let vol = Bars.unsafe_volume b and spv = hid 0 and sv = hid 1 and r = out 0 in
      for i = from to n - 1 do
        let tp = (get h i +. get l i +. get close i) /. 3. in
        let v = get vol i in
        let v = if v = v && v > 0. then v else 0. in
        let new_day =
          i = 0 || Float.floor (get time i /. 86400.) <> Float.floor (get time (i - 1) /. 86400.)
        in
        let pv = (if new_day then 0. else get spv (i - 1)) +. (tp *. v) in
        let vs = (if new_day then 0. else get sv (i - 1)) +. v in
        set spv i pv;
        set sv i vs;
        set r i (if vs > 0. then pv /. vs else tp)
      done

(* Bars from the front before a recursive output can have reached its
   steady form, in the old numbering. *)
let warmup = function
  | Sma p | Ema p | Bollinger (p, _) | Rsi p -> p
  | Macd (f, s, g) -> Int.max f s + g
  | Vwap -> 1

let[@inline] close_enough (a : float) (b : float) =
  (a <> a && b <> b) || Float.abs (a -. b) <= (1e-10 *. (Float.abs a +. Float.abs b)) +. 1e-12

(* [k] bars arrived in front of the [t.n] computed. Recompute from bar 0 in
   growing batches, until the state after a batch matches what was there. *)
let extend_front t b k =
  Array.iter (fun s -> Series.front s k) t.outs;
  Array.iter (fun c -> Column.prepend c k) t.hidden;
  t.n <- t.n + k;
  let state =
    Array.append (Array.map Series.unsafe_ys t.outs) t.hidden
  in
  let rec go a e step =
    let was = Array.map (fun c -> Column.get c (e - 1)) state in
    recompute t b ~from:a ~n:e;
    let same = ref (e > k) in
    Array.iteri (fun i c -> if not (close_enough was.(i) (Column.get c (e - 1))) then same := false) state;
    if !same || e >= t.n then e else go e (Int.min t.n (e + step)) (2 * step)
  in
  let e = go 0 (Int.min t.n (k + warmup t.spec + 1)) 256 in
  Array.iter (fun s -> Series.touched s 0 e) t.outs

(* Bars [from, n) on the same bars as before: the per-tick path. *)
let[@zero_alloc] advance t b ~from ~n =
  for k = 0 to Array.length t.hidden - 1 do
    Column.reserve (Array.unsafe_get t.hidden k) n
  done;
  for k = 0 to Array.length t.outs - 1 do
    Series.reserve (Array.unsafe_get t.outs k) n
  done;
  recompute t b ~from ~n;
  for k = 0 to Array.length t.outs - 1 do
    Series.commit (Array.unsafe_get t.outs k) ~from ~len:n
  done

let update t b =
  let n = Bars.length b and org = Bars.origin b in
  let same = t.owner == b in
  let e = if same then Bars.min_edit_since b t.ver else 0 in
  if e = 0 then begin
    t.outs <- Array.map (fun _ -> Series.indexed ()) t.outs;
    t.hidden <- Array.map (fun _ -> Column.create ()) t.hidden;
    t.n <- 0
  end
  else if org < t.org then extend_front t b (t.org - org);
  (* [e] is an index now, so it needs no shifting. *)
  let from = if e = max_int then t.n else Int.min e t.n in
  if from < n then advance t b ~from ~n;
  t.owner <- b;
  t.org <- org;
  t.ver <- Bars.version b;
  t.n <- n
