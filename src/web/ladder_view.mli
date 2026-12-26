(** Canvas depth ladder. The view owns the row count, fitting whole
    21 CSS px rows below the header. Prices are low ticks, sizes lots.
    {[
      let v = Ladder_view.create ~parent ~on_click:inspect ladder in
      Md.Depth.set book ~side:Bid ~price:100 ~size:3;
      Ladder_view.changed v
    ]} *)
type t

val create :
  ?theme:Tradecaml.Theme.t -> ?traded:bool -> ?cumulative:bool ->
  ?on_click:(Md.Depth.side -> int -> unit) -> parent:Jsx.t -> Ui.Ladder.t -> t
(** Optional pairs of columns are off by default. Clicking a wing reports
    its side and the displayed price. Double-click price or press Home
    to recentre. Arrows select a row and side, Enter reports them.
    No order entry. Mount costs O(1) plus the first frame. *)

val changed : t -> unit
(** Queue a sync after model edits. O(1). A frame costs [Ladder.sync]
    plus O(rows) checks and drawing the changed rows. *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** Detach and cancel. O(1) for a fixed theme. *)
