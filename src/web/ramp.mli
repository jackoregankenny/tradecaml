(** Colour-ramp constants both renderers use: WebGPU's shaders are
    generated from these (see {!Shaders}), so they can't drift from the
    Canvas 2D side. *)

val heat_at : float array
(** Where each of the theme's six heat stops sits on [0, 1]. *)

val kind_alpha : float array
(** The opacity of each family of gradient kinds ({!Tradecaml.Profile}:
    kind = 100 * family + level, families from 1). *)
