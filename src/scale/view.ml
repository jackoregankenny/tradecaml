(* The visible data window and the pixel rectangle it maps onto. *)

type t = {
  mutable x0 : float;
  mutable x1 : float;
  mutable y0 : float;  (* bottom *)
  mutable y1 : float;  (* top *)
}

type rect = {
  mutable left : float;
  mutable top : float;
  mutable width : float;
  mutable height : float;
}

let create () = { x0 = 0.; x1 = 1.; y0 = 0.; y1 = 1. }
let rect () = { left = 0.; top = 0.; width = 0.; height = 0. }
let span_x v = v.x1 -. v.x0
let span_y v = v.y1 -. v.y0
let px v r x = r.left +. ((x -. v.x0) *. r.width /. (v.x1 -. v.x0))
let py v r y = r.top +. ((v.y1 -. y) *. r.height /. (v.y1 -. v.y0))
let x_of_px v r p = v.x0 +. ((p -. r.left) *. (v.x1 -. v.x0) /. r.width)
let y_of_px v r p = v.y1 -. ((p -. r.top) *. (v.y1 -. v.y0) /. r.height)

(* Log price scale: positive values only. *)
let[@inline] log_y y = if y > 0. then log y else nan

let pan_x v dx =
  v.x0 <- v.x0 +. dx;
  v.x1 <- v.x1 +. dx

let pan_y v dy =
  v.y0 <- v.y0 +. dy;
  v.y1 <- v.y1 +. dy

(* [factor] > 1 zooms out. The anchor stays fixed on screen. *)
let zoom_x v ~anchor ~factor =
  v.x0 <- anchor +. ((v.x0 -. anchor) *. factor);
  v.x1 <- anchor +. ((v.x1 -. anchor) *. factor)

let zoom_y v ~anchor ~factor =
  v.y0 <- anchor +. ((v.y0 -. anchor) *. factor);
  v.y1 <- anchor +. ((v.y1 -. anchor) *. factor)
