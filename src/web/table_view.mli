(** A virtual Canvas table and its clipped text primitive. *)

type align = Left | Centre | Right

val cell :
  Canvas.measure -> Canvas.t -> Paint.t -> font:int -> colour:Jsx.t -> align -> pad:float ->
  float -> float -> float -> float -> string -> unit
(** [cell cache c p ~font ~colour align ~pad x y w h s] clips to the
    cell and ellipsises to fit, with [pad] device pixels on each side.
    Set the font and middle baseline first. [font] keys the width cache.
    Clear the cache when fonts change. One width lookup when the text
    fits, O(log bytes) measurements on overflow. *)

(** {2 Virtual table}

    {[
      let tape = Table_view.create ~parent ~follow:true trades in
      Table.Datatable.appended trades;
      Table_view.changed tape
    ]} *)
type t

val create :
  ?theme:Tradecaml.Theme.t -> ?layout:Table.Layout.t -> ?totals:bool -> ?follow:bool ->
  ?flash:bool -> ?align:(int -> align) ->
  ?cell_colour:(Paint.t -> int -> int -> Jsx.t) ->
  parent:Jsx.t -> Table.Datatable.t -> t
(** Mount in a sized container. Widths are units of 8 CSS px (minimum 4
    units), rows 21 CSS px. Layout must match the schema. Options default
    to false. Numeric columns align right, text left. [align] takes a
    schema index. [cell_colour paint entry column] returns a JS fill
    colour for the text. Entries include group headers and totals (-1).
    [flash] tints changed visible values for 300 ms.

    The widget owns the model viewport. A frame reads one window, checks
    O(screen rows + columns) state and formats changed rows. Storage is
    O(screen rows × schema columns). Sorting and grouping have the
    costs of the model. Mount costs O(columns) before the first frame.
    @raise Invalid_argument for a layout with the wrong column count. *)

val layout : t -> Table.Layout.t
val selection : t -> Table.Selection.t
(** Owned column layout and whole-row selection. O(1). *)

val changed : t -> unit
(** Queue a frame after model, layout or selection edits. O(1). *)

val set_follow : t -> bool -> unit
(** Track the newest entry until manual scrolling. O(1). *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** O(1) with a fixed theme. *)
