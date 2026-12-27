@@ portable

(** Float text that reads back exactly, without Printf. *)

val to_string : float -> string
(** The shortest fixed-point text (0–9 decimals) that [float_of_string]
    reads back as the same float, else a hex literal ([0x…p…]), which
    always does. [nan], [inf], [-inf] as such. *)
