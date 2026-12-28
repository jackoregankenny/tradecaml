@@ portable

(** Small, allocation-light number formatting (no Printf). *)

val fixed : int -> float -> string
(** [fixed d v]: [v] rounded to [d] decimals (clamped to 0–9), e.g.
    [fixed 2 1.125 = "1.13"]. Halfway values round away from zero after
    floating-point scaling. Non-finite results are ["NaN"], ["inf"] or ["-inf"]. *)

val number : decimals:int -> float -> string
(** {!fixed} with thousands separators. *)

val group : string -> string
val pad2 : int -> string
val zero_pad : int -> int -> string

val exact : float -> string
(** The shortest {!fixed} text that [float_of_string] reads back as the same float.
    If nine decimals aren't enough, a hex literal ([0x…p…]), which always is.
    [nan], [inf] and [-inf] as such. *)

val compact : float -> string
(** Short magnitude for volumes: ["950"], ["12.3K"], ["4.56M"], ["1.20B"]. *)
