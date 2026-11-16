type t = {
  mutable x : float;
  mutable y : float;
  mutable hover : bool;
  samples_t : float array;  (* the last 8 positions, a ring *)
  samples_x : float array;
  mutable sample_i : int;
  mutable vel : float;  (* CSS px / ms *)
  mutable last_ts : float;
}

let create () =
  { x = 0.; y = 0.; hover = false; samples_t = Array.make 8 0.; samples_x = Array.make 8 0.;
    sample_i = 0; vel = 0.; last_ts = 0. }

let pos el e =
  let r = Jsx.call el "getBoundingClientRect" [||] in
  (Jsx.fl e "clientX" -. Jsx.fl r "left", Jsx.fl e "clientY" -. Jsx.fl r "top")

let x p = p.x
let y p = p.y

let move p x y =
  p.x <- x;
  p.y <- y

let hover p = p.hover
let set_hover p h = p.hover <- h

let record p x =
  let k = p.sample_i land 7 in
  p.samples_t.(k) <- Jsx.now ();
  p.samples_x.(k) <- x;
  p.sample_i <- p.sample_i + 1

let stop p = p.vel <- 0.

let press p x y =
  stop p;
  move p x y;
  p.sample_i <- 0;
  record p x

(* The oldest sample within 80 ms of the last. *)
let window_start p last n =
  let best = ref last in
  for j = 1 to n - 1 do
    let k = (p.sample_i - 1 - j) land 7 in
    if p.samples_t.(last) -. p.samples_t.(k) <= 80. then best := k
  done;
  !best

(* 0 unless the pointer was still moving in the last 60 ms. *)
let release_velocity p now =
  let n = Int.min 8 p.sample_i and last = (p.sample_i - 1) land 7 in
  if n < 2 || now -. p.samples_t.(last) > 60. then 0.
  else begin
    let first = window_start p last n in
    let dt = p.samples_t.(last) -. p.samples_t.(first) in
    if dt < 8. then 0. else (p.samples_x.(last) -. p.samples_x.(first)) /. dt
  end

let release p =
  let v = release_velocity p (Jsx.now ()) in
  if Float.abs v > 0.15 then begin
    p.vel <- v;
    p.last_ts <- Jsx.now ()
  end

let coasting p = p.vel <> 0.

(* [release] stamps performance.now(), which can be later than the next
   frame's timestamp: never step backwards. *)
let coast p ts =
  let dt = Float.max 0. (Float.min 50. (ts -. p.last_ts)) in
  let d = p.vel *. dt in
  p.vel <- p.vel *. exp (-.dt /. 325.);
  if Float.abs p.vel < 0.01 then stop p;
  p.last_ts <- ts;
  d

let wheel_delta e ~page =
  let scale = match Jsx.to_int (Jsx.get e "deltaMode") with 1 -> 16. | 2 -> page | _ -> 1. in
  (Jsx.fl e "deltaX" *. scale, Jsx.fl e "deltaY" *. scale)

let on_key el f =
  Jsx.listen ~passive:false el "keydown" (fun e ->
      if f (Jsx.to_string (Jsx.get e "key")) then ignore (Jsx.call e "preventDefault" [||]))
