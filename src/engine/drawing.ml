(* Drawings on the price pane: trend lines, rays, horizontal and vertical
   lines, rectangles and Fibonacci retracements.

   Anchors are (time, price), as on TradingView, so drawings stay put when
   history is loaded on the left and can reach past the last bar. Screen
   geometry and hit-testing are computed here from the model, so they are
   independent of the renderer and testable headless. Positions are in the
   price pane's device pixels. *)

type kind = Trend | Ray | Hline | Vline | Rect | Fib

(* Float-only, so updating it never allocates. *)
type anchor = { mutable time : float; mutable price : float }

type t = { kind : kind; a : anchor; b : anchor; id : int }

let ids = Atomic.make 0

let create kind ~time ~price =
  let id = Atomic.fetch_and_add ids 1 + 1 in
  { kind; a = { time; price }; b = { time; price }; id }

let anchors = function Hline | Vline -> 1 | Trend | Ray | Rect | Fib -> 2

let name = function
  | Trend -> "trend" | Ray -> "ray" | Hline -> "hline" | Vline -> "vline" | Rect -> "rect"
  | Fib -> "fib"

let of_name = function
  | "trend" -> Some Trend | "ray" -> Some Ray | "hline" -> Some Hline | "vline" -> Some Vline
  | "rect" -> Some Rect | "fib" -> Some Fib | _ -> None

let fib_levels = [| 0.; 0.236; 0.382; 0.5; 0.618; 0.786; 1. |]

(* Level 1 at the first anchor, 0 at the second, as drawn swing to swing. *)
let fib_price d level = d.b.price +. ((d.a.price -. d.b.price) *. level)

(* ---- Screen geometry ---- *)

let pos m (an : anchor) =
  let v = Model.view m and r = Model.plot m in
  (View.px v r (Model.x_of_time m an.time), View.py v r (Model.to_y m an.price))

type shape =
  | Seg of float * float * float * float
  | Box of float * float * float * float  (* filled *)
  | Level of { x0 : float; x1 : float; y : float; level : float; price : float; index : int }
  | Band of { x0 : float; x1 : float; y0 : float; y1 : float; index : int }  (* between levels *)

(* From (ax, ay) through (bx, by) to where it leaves the plot. *)
let ray_end (r : View.rect) ax ay bx by =
  let dx = bx -. ax and dy = by -. ay in
  if dx = 0. && dy = 0. then (bx, by)
  else begin
    let exit d a lo hi =
      if d > 0. then (hi -. a) /. d else if d < 0. then (lo -. a) /. d else infinity
    in
    let t =
      Float.min (exit dx ax r.left (r.left +. r.width)) (exit dy ay r.top (r.top +. r.height))
    in
    let t = Float.max 1. t in
    (ax +. (t *. dx), ay +. (t *. dy))
  end

let shapes m d =
  let r = Model.plot m in
  let ax, ay = pos m d.a and bx, by = pos m d.b in
  match d.kind with
  | Trend -> [ Seg (ax, ay, bx, by) ]
  | Ray ->
      let ex, ey = ray_end r ax ay bx by in
      [ Seg (ax, ay, ex, ey) ]
  | Hline -> [ Seg (r.left, ay, r.left +. r.width, ay) ]
  | Vline -> [ Seg (ax, r.top, ax, r.top +. r.height) ]
  | Rect -> [ Box (Float.min ax bx, Float.min ay by, Float.max ax bx, Float.max ay by) ]
  | Fib ->
      let x0 = Float.min ax bx and x1 = Float.max ax bx in
      let v = Model.view m in
      let y l = View.py v r (Model.to_y m (fib_price d l)) in
      let n = Array.length fib_levels in
      List.init (n - 1) (fun i ->
          Band { x0; x1; y0 = y fib_levels.(i); y1 = y fib_levels.(i + 1); index = i })
      @ List.init n (fun i ->
            let level = fib_levels.(i) in
            Level { x0; x1; y = y level; level; price = fib_price d level; index = i })

(* Handles: where each anchor can be grabbed, kept inside the plot so
   horizontal and vertical lines stay grabbable. *)
let handles m d =
  let r = Model.plot m in
  let clamp lo hi v = Float.max lo (Float.min hi v) in
  let inside (x, y) =
    (clamp r.left (r.left +. r.width) x, clamp r.top (r.top +. r.height) y)
  in
  let a = inside (pos m d.a) in
  match anchors d.kind with
  | 1 -> [| a |]
  | _ -> [| a; inside (pos m d.b) |]

(* ---- Hit-testing ---- *)

type hit = Handle of t * int | Body of t

let seg_dist px py x0 y0 x1 y1 =
  let dx = x1 -. x0 and dy = y1 -. y0 in
  let len2 = (dx *. dx) +. (dy *. dy) in
  let t = if len2 = 0. then 0. else Float.max 0. (Float.min 1. ((((px -. x0) *. dx) +. ((py -. y0) *. dy)) /. len2)) in
  let ex = x0 +. (t *. dx) -. px and ey = y0 +. (t *. dy) -. py in
  sqrt ((ex *. ex) +. (ey *. ey))

let touches ~x ~y ~tol = function
  | Seg (x0, y0, x1, y1) -> seg_dist x y x0 y0 x1 y1 <= tol
  | Level l -> seg_dist x y l.x0 l.y l.x1 l.y <= tol
  | Box (x0, y0, x1, y1) -> x >= x0 -. tol && x <= x1 +. tol && y >= y0 -. tol && y <= y1 +. tol
  | Band _ -> false

(* Topmost first (the last drawn), handles before bodies. *)
let hit m ds ~x ~y ~tol =
  let rec handle = function
    | [] -> None
    | d :: rest ->
        let hs = handles m d in
        let found = ref None in
        Array.iteri
          (fun k (hx, hy) ->
            if Option.is_none !found && Float.hypot (hx -. x) (hy -. y) <= tol *. 1.5 then found := Some k)
          hs;
        (match !found with Some k -> Some (Handle (d, k)) | None -> handle rest)
  in
  let rec body = function
    | [] -> None
    | d :: rest -> if List.exists (touches ~x ~y ~tol) (shapes m d) then Some (Body d) else body rest
  in
  let top_first = List.rev ds in
  match handle top_first with Some h -> Some h | None -> body top_first

(* ---- Editing ---- *)

(* The anchor under device pixel (x, y): time snapped to the bar, price
   snapped to the nearest open/high/low/close (or line value) with [magnet]. *)
let point m ~x ~y ~magnet =
  let v = Model.view m and r = Model.plot m in
  let xd = View.x_of_px v r x in
  let time = Model.snap_time m xd in
  let price = Model.of_y m (View.y_of_px v r y) in
  let price =
    let i = Model.nearest m xd in
    if (not magnet) || i < 0 then price
    else begin
      let screen p = Float.abs (View.py v r (Model.to_y m p) -. y) in
      let nearer best p = if screen p < screen best then p else best in
      match Model.data m with
      | Model.Bars b ->
          List.fold_left nearer (Bars.open_ b i) [ Bars.high b i; Bars.low b i; Bars.close b i ]
      | Model.Line s -> Series.y s i
    end
  in
  { time; price }

let set (dst : anchor) (src : anchor) =
  dst.time <- src.time;
  dst.price <- src.price

let copy (an : anchor) = { time = an.time; price = an.price }

(* Move [d] from where it was ([a0], [b0]) by dx bars or seconds (whole
   bars on a bar axis) and dy in the view's y units (log units on a log
   scale, so moves keep proportions there). *)
let translate m d ~a0 ~b0 ~dx ~dy =
  let dx = match Model.data m with Model.Bars _ -> Float.round dx | Model.Line _ -> dx in
  let shift (dst : anchor) (src : anchor) =
    dst.time <- Model.time_of_x m (Model.x_of_time m src.time +. dx);
    dst.price <- Model.of_y m (Model.to_y m src.price +. dy)
  in
  shift d.a a0;
  shift d.b b0

(* ---- Saving ---- *)

(* One drawing per line: "kind time price time price". Numbers read back exactly. *)
let to_string ds =
  String.concat "\n"
    (List.map
       (fun d ->
         String.concat " "
           [ name d.kind; Text.exact d.a.time; Text.exact d.a.price; Text.exact d.b.time; Text.exact d.b.price ])
       ds)

let of_string s =
  List.filter_map
    (fun line ->
      match List.filter (fun w -> w <> "") (String.split_on_char ' ' (String.trim line)) with
      | [ k; t1; p1; t2; p2 ] -> (
          match (of_name k, float_of_string_opt t1, float_of_string_opt p1, float_of_string_opt t2,
                 float_of_string_opt p2)
          with
          | Some kind, Some t1, Some p1, Some t2, Some p2 ->
              let d = create kind ~time:t1 ~price:p1 in
              d.b.time <- t2;
              d.b.price <- p2;
              Some d
          | _ -> None)
      | _ -> None)
    (String.split_on_char '\n' s)
