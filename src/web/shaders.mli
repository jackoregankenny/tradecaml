(** WGSL for {!Gpu}'s pipelines, one module per kind of draw. Each starts
    from a shared prelude: device px to clip space, the unit quad by
    vertex index, and premultiplied output. Ramp constants come from
    {!Ramp}. *)

val lines : string
(** [vs_line]/[fs_line]: anti-aliased capsule per segment. [vs_fill]/
    [fs_fill]: the gradient strip from the line to a baseline. *)

val rects : string
(** [vs_rect]/[fs_rect]: a quad per rectangle, coloured by kind. *)

val bubbles : string
(** [vs_bubble]/[fs_bubble]: a soft disc with a rim per trade. *)

val heat : string
(** [vs_heat]/[fs_heat]: the liquidity heatmap over a texture ring. *)
