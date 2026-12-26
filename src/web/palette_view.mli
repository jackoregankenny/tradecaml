(** DOM command palette. Cmd-K or Ctrl-K opens it. Arrows select,
    Tab accepts a completion, Enter runs, Escape restores focus.
    {[
      let palette = Palette_view.create ~parent registry in
      Palette_view.show palette
    ]} *)
type t

val create :
  ?theme:Tradecaml.Theme.t -> ?scope:string list -> ?label:string ->
  parent:Jsx.t -> Keys.Command.registry -> t
(** Mount one palette per document. [scope] is the active keymap stack
    for displaying shortcuts. [label] names the combobox.
    O(1) for a fixed theme. Input costs [Command.complete] and, for
    multi-word title search, [Command.search], plus the displayed text. *)

val show : t -> unit
val close : t -> unit
val changed : t -> unit
(** Refresh suggestions after registry changes. *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** Requests are O(1). Destroy removes the document shortcut and DOM. *)
