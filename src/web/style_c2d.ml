(* Canvas 2D drawing for the bar styles both renderers share: the
   footprint and Kagi / point & figure on the background layer, and the
   heatmap's Canvas 2D path. *)

open Tradecaml

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

let heat ctx ~canvas ~theme m bk ~k ~log:lg =
  let v = Model.view m and pr = Model.plot m in
  let org = Book.origin bk in
  let n = Book.length bk in
  let i0 = Int.max (Book.first bk) (int_of_float (Float.floor v.x0)) in
  let i1 = Int.min (n - 1) (int_of_float (Float.ceil v.x1)) in
  Book.prepare bk k;
  let a, b = Book.entries bk k in
  let j0 = Int.max a ((i0 + org) asr k) and j1 = Int.min (b - 1) ((i1 + org) asr k) in
  let lo = if lg then exp v.y0 else v.y0 and hi = if lg then exp v.y1 else v.y1 in
  let rows = Book.rows bk and tick = Book.tick bk and r0 = Book.row0 bk in
  let ra = Int.max 0 (int_of_float (Float.floor (lo /. tick)) - r0)
  and rb = Int.min (rows - 1) (int_of_float (Float.floor (hi /. tick)) - r0) in
  if j0 <= j1 && ra <= rb then begin
    let w = j1 - j0 + 1 and h = rb - ra + 1 in
    let cv = canvas in
    if Jsx.to_int (Jsx.get cv "width") <> w then Jsx.set cv "width" (Jsx.int w);
    if Jsx.to_int (Jsx.get cv "height") <> h then Jsx.set cv "height" (Jsx.int h);
    let c2 = Jsx.call cv "getContext" [| Jsx.str "2d" |] in
    let img = Jsx.call c2 "createImageData" [| Jsx.int w; Jsx.int h |] in
    let px = Jsx.new_ (Jsx.get Jsx.global "Uint32Array") [| Jsx.get (Jsx.get img "data") "buffer" |] in
    let l = Paint.heat_lut theme in
    for x = 0 to w - 1 do
      let bytes, off = Book.column bk ~k ~j:(j0 + x) in
      for y = 0 to h - 1 do
        let byte = Char.code (Bytes.unsafe_get bytes (off + rb - y)) in
        if byte > 0 then fset px ((y * w) + x) l.(byte)
      done
    done;
    ignore (Jsx.call c2 "putImageData" [| img; Jsx.int 0; Jsx.int 0 |]);
    let sx = pr.width /. (v.x1 -. v.x0) and sy = pr.height /. (v.y1 -. v.y0) in
    let g = float_of_int (1 lsl k) in
    let bar_x i = pr.left +. ((i -. 0.5 -. v.x0) *. sx) in
    let dx = bar_x ((float_of_int j0 *. g) -. float_of_int org) in
    let dw = float_of_int w *. g *. sx in
    let py p = pr.top +. ((v.y1 -. (if lg then View.log_y p else p)) *. sy) in
    let top = py (float_of_int (r0 + rb + 1) *. tick) and bottom = py (float_of_int (r0 + ra) *. tick) in
    C2d.clipped ctx pr (fun () ->
        Jsx.set ctx "imageSmoothingEnabled" (Jsx.bool false);
        ignore
          (Jsx.call ctx "drawImage"
             [| cv; Jsx.num dx; Jsx.num top; Jsx.num dw; Jsx.num (bottom -. top) |]))
  end

(* Footprint, in Canvas 2D on the background so it's the same for both
   backends. Per bar: a thin candle on the left, then a cell per row tinted
   by its delta (ask - bid), bid volume left of the middle and ask volume
   right of it, the busiest row (the bar's POC) outlined, diagonal
   imbalances in bold (ask at least 3x the bid a row below, or bid 3x the
   ask a row above), and the bar's delta underneath. Rows merge 1, 2, 5,
   10... ticks to stay at least 15 px tall. *)
let footprint c (s : Paint.t) ~dpr:d m b fp ~i0 ~i1 =
  let v = Model.view m and pr = Model.plot m in
  let py p = View.py v pr (Model.to_y m p) in
  let sx = pr.width /. (v.x1 -. v.x0) and tick = Footprint.tick fp in
  let tick_px = Float.abs (py (Bars.last_close b) -. py (Bars.last_close b +. tick)) in
  let merge = ref 1 and e = ref 0 in
  while float_of_int !merge *. tick_px < 15. *. d && !merge < 100_000_000 do
    incr e;
    merge := [| 1; 2; 5 |].(!e mod 3) * int_of_float (10. ** float_of_int (!e / 3))
  done;
  let step = float_of_int !merge *. tick in
  let half = Float.round (sx *. 0.45) and cw = Float.max (2. *. d) (Float.round (sx *. 0.06)) in
  let text_on = (2. *. half) -. cw >= 64. *. d in
  let gap = Float.max 1. (Float.floor d) in
  C2d.clipped c pr (fun () ->
      C2d.text_baseline c s.middle;
      C2d.line_width c gap;
      for i = i0 to i1 - 1 do
        Footprint.fill fp b i ~merge:!merge;
        let n = Footprint.rows fp and r0 = Footprint.row0 fp in
        let x0 = View.px v pr (float_of_int i) -. half and x1 = View.px v pr (float_of_int i) +. half in
        let o = Bars.open_ b i and cl = Bars.close b i in
        (* Candle *)
        C2d.fill_style c (if cl >= o then s.s_up else s.s_down);
        let yh = py (Bars.high b i) and yl = py (Bars.low b i) in
        C2d.fill_rect c (Float.round (x0 +. (cw /. 2.) -. (gap /. 2.))) yh gap (yl -. yh);
        let yo = py (Float.max o cl) in
        C2d.fill_rect c x0 yo cw (Float.max gap (py (Float.min o cl) -. yo));
        (* Cells *)
        let left = x0 +. cw +. Float.round (3. *. d) in
        let mid = Float.round ((left +. x1) /. 2.) in
        let dmax = ref 0. and poc = ref 0 and delta = ref 0. in
        for k = 0 to n - 1 do
          let bd = Footprint.bid fp k and ak = Footprint.ask fp k in
          dmax := Float.max !dmax (Float.abs (ak -. bd));
          delta := !delta +. ak -. bd;
          if bd +. ak > Footprint.bid fp !poc +. Footprint.ask fp !poc then poc := k
        done;
        let y_of k = (Float.round (py (float_of_int (r0 + k + 1) *. step)), Float.round (py (float_of_int (r0 + k) *. step))) in
        for k = 0 to n - 1 do
          let bd = Footprint.bid fp k and ak = Footprint.ask fp k in
          if bd +. ak > 0. then begin
            let yt, yb = y_of k in
            let lvl = if !dmax > 0. then Int.min 7 (int_of_float (8. *. Float.abs (ak -. bd) /. !dmax)) else 0 in
            C2d.fill_style c (if ak >= bd then s.fp_up.(lvl) else s.fp_down.(lvl));
            C2d.fill_rect c left (yt +. gap) (x1 -. left) (yb -. yt -. gap);
            if k = !poc then begin
              C2d.stroke_style c s.s_text_strong;
              C2d.begin_path c;
              C2d.rect c (left +. (gap /. 2.)) (yt +. (gap *. 1.5)) (x1 -. left -. gap) (yb -. yt -. (2. *. gap));
              C2d.stroke c
            end
          end
        done;
        if text_on then begin
          let imb_bid k = k + 1 < n && Footprint.bid fp k >= 3. *. Float.max 1. (Footprint.ask fp (k + 1)) in
          let imb_ask k = k > 0 && Footprint.ask fp k >= 3. *. Float.max 1. (Footprint.bid fp (k - 1)) in
          let texts bold =
            C2d.font c s.fonts.(if bold then Paint.f_axis_bold else Paint.f_axis);
            for k = 0 to n - 1 do
              let yt, yb = y_of k in
              let y = (yt +. yb) /. 2. in
              if imb_bid k = bold then begin
                C2d.fill_style c (if bold then s.s_down else s.s_text_strong);
                C2d.text_align c s.right;
                C2d.fill_text c (Text.compact (Footprint.bid fp k)) (mid -. (5. *. d)) y
              end;
              if imb_ask k = bold then begin
                C2d.fill_style c (if bold then s.s_up else s.s_text_strong);
                C2d.text_align c s.left;
                C2d.fill_text c (Text.compact (Footprint.ask fp k)) (mid +. (5. *. d)) y
              end
            done
          in
          texts false;
          texts true;
          C2d.text_align c s.center;
          C2d.fill_style c (if !delta >= 0. then s.s_up else s.s_down);
          C2d.fill_text c
            ((if !delta > 0. then "+" else "") ^ Text.compact !delta)
            mid (Float.round (snd (y_of 0)) +. (11. *. d))
        end
      done)


(* Kagi and point & figure, on the background like the footprint. Kagi:
   each segment a vertical line from its turn to its end, thick in the up
   colour where yang and thin in the down colour where yin, joined by
   horizontals. P&F: an X per box of a rising column, an O per box of a
   falling one; a solid bar per column when boxes are too small to draw. *)
let bricks c (s : Paint.t) ~dpr:d m b bk style ~i0 ~i1 =
  let v = Model.view m and pr = Model.plot m in
  let py p = View.py v pr (Model.to_y m p) and px i = Float.round (View.px v pr (float_of_int i)) in
  let i0 = Int.max 0 (i0 - 1) and i1 = Int.min (Bars.length b) (i1 + 1) in
  C2d.clipped c pr (fun () ->
      match style with
      | Style.Kagi ->
          let thick = Float.max 2. (Float.round (2.5 *. d)) and thin = Float.max 1. (Float.floor d) in
          let piece x y0 y1 yang =
            let w = if yang then thick else thin in
            C2d.fill_style c (if yang then s.s_up else s.s_down);
            C2d.fill_rect c (x -. Float.floor (w /. 2.)) (Float.min y0 y1) w (Float.abs (y1 -. y0) +. w)
          in
          for i = i0 to i1 - 1 do
            let x = px i and yo = py (Bars.open_ b i) and yc = py (Bars.close b i) in
            let yang0 = Bricks.thick bk i and sw = Bricks.switch bk i in
            let yang1 = if Float.is_nan sw then yang0 else not yang0 in
            if Float.is_nan sw then piece x yo yc yang0
            else begin
              piece x yo (py sw) yang0;
              piece x (py sw) yc yang1
            end;
            if i + 1 < Bars.length b then begin
              let w = if yang1 then thick else thin in
              C2d.fill_style c (if yang1 then s.s_up else s.s_down);
              C2d.fill_rect c x (yc -. Float.floor (w /. 2.)) (px (i + 1) -. x) w
            end
          done
      | _ ->
          let box = Bricks.box bk in
          let box_px = Float.abs (py 0. -. py box) and sx = pr.width /. (v.x1 -. v.x0) in
          let r = Float.floor (Float.min (sx *. 0.4) (box_px *. 0.42)) in
          C2d.line_width c (Float.max 1. (Float.round (1.5 *. d)));
          for i = i0 to i1 - 1 do
            let x = px i and o = Bars.open_ b i and cl = Bars.close b i in
            let up = cl > o in
            if r < 2.5 *. d then begin
              C2d.fill_style c (if up then s.s_up else s.s_down);
              let y0 = py (Float.max o cl +. (box /. 2.)) and y1 = py (Float.min o cl -. (box /. 2.)) in
              C2d.fill_rect c (x -. r) y0 (Float.max 1. (2. *. r)) (y1 -. y0)
            end
            else begin
              C2d.stroke_style c (if up then s.s_up else s.s_down);
              C2d.begin_path c;
              let k = int_of_float (Float.round (Float.abs (cl -. o) /. box)) in
              for j = 0 to k do
                let y = Float.round (py (Float.min o cl +. (float_of_int j *. box))) in
                if up then begin
                  C2d.move_to c (x -. r) (y -. r);
                  C2d.line_to c (x +. r) (y +. r);
                  C2d.move_to c (x +. r) (y -. r);
                  C2d.line_to c (x -. r) (y +. r)
                end
                else begin
                  C2d.move_to c (x +. r) y;
                  ignore (Jsx.meth c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.2832 |])
                end
              done;
              C2d.stroke c
            end
          done)
