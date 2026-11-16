(** What a widget paints with: the theme's colours, fonts and dashes as
    ready JS values, built once per theme and device pixel ratio, so a
    frame converts no strings. Rebuild with {!make} when either changes.

    Fonts and dashes are scaled by the ratio, for canvases sized in device
    pixels (see {!Surface}). *)

open Tradecaml

type t = {
  bg : Jsx.t;
  grid : Jsx.t;
  grid_strong : Jsx.t;
  border : Jsx.t;
  text : Jsx.t;
  text_strong : Jsx.t;
  crosshair : Jsx.t;
  label_bg : Jsx.t;  (** value tags *)
  label_text : Jsx.t;
  line : Jsx.t;  (** the main series *)
  up : Jsx.t;
  down : Jsx.t;
  white : Jsx.t;
  palette : Jsx.t array;  (** series colours, in order *)
  fonts : Jsx.t array;  (** by font slot, below *)
  no_dash : Jsx.t;
  left : Jsx.t;  (** text alignments and baseline *)
  right : Jsx.t;
  center : Jsx.t;
  middle : Jsx.t;
}

val make : Theme.t -> float -> t
(** [make theme dpr]. *)

(** {2 Font slots}

    Indexes into {!t.fonts}; they also key {!C2d}'s text measure cache. *)

val f_axis : int
(** Axis labels, 11.5 px. *)

val f_axis_bold : int
(** Emphasised axis labels, such as day boundaries. *)

val f_tag : int
(** Value tags on an axis. *)

val f_name : int
(** A title, 13 px. *)

val f_value : int
(** Values next to a title. *)

(** {2 For a widget's own additions} *)

val css : Theme.rgba -> Jsx.t

val dash : dpr:float -> float -> float -> Jsx.t
(** [dash ~dpr on off], in CSS px. *)
