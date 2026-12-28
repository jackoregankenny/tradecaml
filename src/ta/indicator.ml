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

type style = Line | Histogram

type custom = {
  name : string;
  outputs : (string * style) array;
  hidden : int;
  overlay : bool;
  range : (float * float) option;
  levels : float array;
  warmup : int;
  compute : Bars.t -> outs:Column.t array -> hidden:Column.t array -> from:int -> n:int -> unit;
}

type spec =
  | Sma of int
  | Ema of int
  | Bollinger of int * float
  | Rsi of int
  | Macd of int * int * int
  | Vwap
  | Custom of custom

type t = {
  spec : spec;
  mutable owner : Bars.t or_null;
  mutable ver : int;
  mutable org : int;  (* the owner's origin *)
  mutable n : int;  (* bars computed *)
  mutable outs : Series.t array;
  mutable ys : Column.t array;  (* the outputs' columns, for custom code *)
  mutable hidden : Column.t array;
}

let name t =
  let i = string_of_int in
  match t.spec with
  | Sma p -> "SMA " ^ i p
  | Ema p -> "EMA " ^ i p
  | Bollinger (p, k) -> "BB " ^ i p ^ " " ^ Text.fixed (if Float.round k = k then 0 else 1) k
  | Rsi p -> "RSI " ^ i p
  | Macd (f, s, g) -> "MACD " ^ i f ^ " " ^ i s ^ " " ^ i g
  | Vwap -> "VWAP"
  | Custom c -> c.name

let output_names t =
  match t.spec with
  | Bollinger _ -> [| "Basis"; "Upper"; "Lower" |]
  | Macd _ -> [| "MACD"; "Signal"; "Histogram" |]
  | Custom c -> Array.map fst c.outputs
  | _ -> [| name t |]

let styles t =
  match t.spec with
  | Macd _ -> [| Line; Line; Histogram |]
  | Custom c -> Array.map snd c.outputs
  | _ -> Array.map (fun _ -> Line) (output_names t)

let hidden_count = function
  | Rsi _ -> 2 (* Wilder average gain, loss *)
  | Macd _ -> 2 (* fast, slow EMA *)
  | Vwap -> 2 (* session sum of price * volume, of volume *)
  | Custom c -> c.hidden
  | Sma _ | Ema _ | Bollinger _ -> 0

let overlay t =
  match t.spec with
  | Sma _ | Ema _ | Bollinger _ | Vwap -> true
  | Rsi _ | Macd _ -> false
  | Custom c -> c.overlay

let fixed_range t = match t.spec with Rsi _ -> Some (0., 100.) | Custom c -> c.range | _ -> None

let levels t =
  match t.spec with Rsi _ -> [| 30.; 70. |] | Macd _ -> [| 0. |] | Custom c -> c.levels | _ -> [||]

let valid spec =
  let pos p = p >= 1 && p <= 100_000 in
  match spec with
  | Sma p | Ema p | Rsi p -> pos p
  | Bollinger (p, k) -> pos p && k > 0.
  | Macd (f, s, g) -> pos f && pos s && pos g
  | Vwap -> true
  | Custom c -> Array.length c.outputs >= 1 && c.hidden >= 0 && c.warmup >= 0

let create spec =
  if not (valid spec) then invalid_arg "Indicator.create: bad parameters";
  let t = { spec; owner = Null; org = 0; ver = -1; n = 0; outs = [||]; ys = [||]; hidden = [||] } in
  t.outs <- Array.init (Array.length (output_names t)) (fun _ -> Series.indexed ());
  t.ys <- Array.map Series.unsafe_ys t.outs;
  t.hidden <- Array.init (hidden_count spec) (fun _ -> Column.create ());
  t

let spec t = t.spec
let outputs t = t.outs
let value t k i = Series.y t.outs.(k) i

let[@inline] get a i = Column.get a i
let[@inline] set a i v = Column.set a i v

(* ---- Recompute bars [from, n) ---- *)

let[@zero_alloc] recompute t b ~from ~n =
  let close = Bars.unsafe_close b in
  let out k = Series.unsafe_ys t.outs.(k) and hid k = t.hidden.(k) in
  match t.spec with
  | Sma p -> Kernel.sma ~src:close ~dst:(out 0) ~first:0 ~p ~from ~n
  | Ema p -> Kernel.ema ~src:close ~dst:(out 0) ~first:0 ~p ~from ~n
  | Bollinger (p, k) ->
      (* The deviation goes into [up] first: stdev reads only its source,
         so overwriting it with the band is safe for later ticks. *)
      let basis = out 0 and up = out 1 and lo = out 2 in
      Kernel.sma ~src:close ~dst:basis ~first:0 ~p ~from ~n;
      Kernel.stdev ~src:close ~dst:up ~first:0 ~p ~from ~n;
      for i = from to n - 1 do
        let m = get basis i and sd = get up i in
        set up i (m +. (k *. sd));
        set lo i (m -. (k *. sd))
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
      Kernel.ema ~src:close ~dst:fast ~first:0 ~p:f ~from ~n;
      Kernel.ema ~src:close ~dst:slow ~first:0 ~p:s ~from ~n;
      let first = Int.max f s - 1 in
      for i = from to n - 1 do
        set macd i (if i < first then nan else get fast i -. get slow i)
      done;
      Kernel.ema ~src:macd ~dst:signal ~first ~p:g ~from ~n;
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
  | Custom _ -> () (* run by [custom_step], outside the checked path *)

(* User code can't be checked for allocation: this is the one call into
   it, kept out of line so the built-in path stays checked. *)
let[@zero_alloc assume] [@inline never] custom_step t b ~from ~n =
  match t.spec with
  | Custom c ->
      c.compute b ~outs:t.ys ~hidden:t.hidden ~from ~n
  | _ -> ()

(* Bars from the front before a recursive output can have reached its
   steady form, in the old numbering. *)
let warmup = function
  | Sma p | Ema p | Bollinger (p, _) | Rsi p -> p
  | Macd (f, s, g) -> Int.max f s + g
  | Vwap -> 1
  | Custom c -> c.warmup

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
    custom_step t b ~from:a ~n:e;
    let same = ref (e > k) in
    Array.iteri (fun i c -> if not (close_enough was.(i) (Column.get c (e - 1))) then same := false) state;
    if !same || e >= t.n then e
    else go e (e + Int.min (t.n - e) step) (step + Int.min step (max_int - step))
  in
  let warm = warmup t.spec in
  let e = go 0 (if warm >= t.n - k then t.n else k + warm + 1) 256 in
  Array.iter (fun s -> Series.touched s 0 e) t.outs

(* Front extension reserves k new rows and recomputes batches with
   0 < e <= t.n. Index each array within its own length in advance.
   Built-ins read bars [0,n) and earlier state only after its seed. *)
(* Bars [from, n) on the same bars as before: the per-tick path. *)
let[@zero_alloc] advance t b ~from ~n =
  for k = 0 to Array.length t.hidden - 1 do
    Column.reserve (Array.unsafe_get t.hidden k) n
  done;
  for k = 0 to Array.length t.outs - 1 do
    Series.reserve (Array.unsafe_get t.outs k) n
  done;
  recompute t b ~from ~n;
  custom_step t b ~from ~n;
  for k = 0 to Array.length t.outs - 1 do
    Series.commit (Array.unsafe_get t.outs k) ~from ~len:n
  done

let update t b =
  let n = Bars.length b and org = Bars.origin b in
  let same = t.owner == This b in
  let e = if same then Bars.min_edit_since b t.ver else 0 in
  (* A custom study may raise halfway. Owning no bars until the end makes the
     next update start afresh. *)
  t.owner <- Null;
  if e = 0 then begin
    t.outs <- Array.map (fun _ -> Series.indexed ()) t.outs;
    t.ys <- Array.map Series.unsafe_ys t.outs;
    t.hidden <- Array.map (fun _ -> Column.create ()) t.hidden;
    t.n <- 0
  end
  else if org < t.org then extend_front t b (t.org - org);
  (* [e] is an index now, so it needs no shifting. *)
  let from = if e = max_int then t.n else Int.min e t.n in
  if from < n then advance t b ~from ~n;
  t.owner <- This b;
  t.org <- org;
  t.ver <- Bars.version b;
  t.n <- n
