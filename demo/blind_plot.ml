open Tradecaml_web

(* [Compare] overlays two makers on one day. [Test] starts flat at noon,
   carrying forward the morning profit. [Days] adds up the mornings and the
   afternoons of many. *)
type chart =
  | Compare of int array * int array
  | Test of int array * int array option
  | Days of int array * int array

let last a = a.(Array.length a - 1)
let days n = if n = 1 then "1 day" else string_of_int n ^ " days"

let draw surface ctx theme chart =
  let dpr = Surface.dpr surface in
  let p = Paint.make theme dpr in
  let px n = n *. dpr in
  let w = Surface.px_width surface and h = Surface.px_height surface in
  let left = px 44. and right = w -. px 10. and bottom = h -. px 26. in
  let noon = (left +. right) /. 2. in
  let series = match chart with
    | Compare (honest, ahead) -> [left, right, 0, p.line, honest; left, right, 0, p.down, ahead]
    | Test (am, None) -> [left, noon, 0, p.line, am]
    | Test (am, Some pm) -> [left, noon, 0, p.line, am; noon, right, last am, p.text_strong, pm]
    | Days (am, pm) -> [left, right, 0, p.line, am; left, right, 0, p.text_strong, pm]
  in
  let low = ref 0 and high = ref 0 in
  List.iter (fun (_, _, base, _, values) ->
      Array.iter (fun n -> low := min !low (base + n); high := max !high (base + n)) values) series;
  if !high = !low then (low := -1; high := 1);
  let y n = bottom -. (bottom -. px 12.) *. float (n - !low) /. float (!high - !low) in
  let open Canvas in
  clear ctx w h;
  font ctx p.fonts.(Paint.f_axis);
  text_baseline ctx p.middle;
  line_width ctx dpr;
  let stroke_path colour = stroke_style ctx colour; stroke ctx in
  let level n =
    begin_path ctx;
    hline ctx left right (y n);
    stroke_path (if n = 0 then p.crosshair else p.grid_strong);
    if n = 0 || abs_float (y n -. y 0) > px 14. then
      fill_text ctx (string_of_int n) (left -. px 7.) (y n)
  in
  fill_style ctx p.text;
  text_align ctx p.right;
  if !high > 0 then level !high;
  if !low < 0 then level !low;
  level 0;
  let label align x s = text_align ctx align; fill_text ctx s x (h -. px 9.) in
  (match chart with
   | Days (am, _) ->
       let n = Array.length am - 1 in
       if n > 0 then label p.right right (days n)
   | Compare _ | Test _ ->
       label p.left left "09:00";
       label p.right right "15:00";
       label p.center noon "12:00";
       begin_path ctx;
       vline ctx noon (px 4.) bottom;
       stroke_path p.crosshair);
  (match chart with
   | Test (_, None) ->
       begin_path ctx;
       for i = 0 to int_of_float ((right -. noon +. bottom) /. px 10.) do
         let x = noon +. float i *. px 10. in
         move_to ctx (max noon (x -. bottom)) (min bottom (x -. noon));
         line_to ctx (min right x) (max 0. (x -. right))
       done;
       stroke_path p.grid_strong;
       fill_style ctx p.text_strong;
       fill_text ctx "Sealed" ((noon +. right) /. 2.) (bottom /. 2.)
   | _ -> ());
  line_width ctx (px 1.65);
  List.iter (fun (start, stop, base, colour, values) ->
      begin_path ctx;
      move_to ctx start (y base);
      let step = (stop -. start) /. float (Array.length values) in
      let previous = ref 0 in
      Array.iteri (fun i value ->
          if value <> !previous then begin
            let x = start +. float (i + 1) *. step in
            line_to ctx x (y (base + !previous));
            line_to ctx x (y (base + value));
            previous := value
          end) values;
      let finish = y (base + last values) in
      line_to ctx stop finish;
      stroke_path colour;
      circle ctx stop finish (px 3.);
      fill_style ctx colour;
      fill ctx) series

let create ~theme parent =
  let surface = Surface.create ~focusable:false ~parent 1 and frame = Frame.create () in
  let ctx = Canvas.get (Surface.layer surface 0) and current = ref None in
  let resize () = ignore (Surface.layout surface); Frame.request frame in
  Surface.on_resize surface resize;
  Frame.set_draw frame (fun _ _ -> Option.iter (draw surface ctx theme) !current; false);
  resize ();
  fun chart -> current := Some chart; Frame.request frame
