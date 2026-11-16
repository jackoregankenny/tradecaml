(** Key bindings: chords, sequences, scopes, and the user's overrides.

    Headless. The caller turns its own key events (a DOM [KeyboardEvent], a
    terminal's input) into {!chord}s and feeds them in with a timestamp;
    there are no timers inside. One table drives the browser and the TTY,
    and {!unreachable} says which chords a terminal can't deliver.

    {[
      let km = Keymap.create ~platform:Mac ~name:Fun.id () in
      Keymap.bind km (Option.get (Keymap.parse "g c")) "goto.chart";
      match Keymap.feed km ~scope:[ "ladder" ] ~now (Option.get (Keymap.key "g")) with
      | Pending -> (* show "g …" *) ()
      | Fired action -> run action
      | Unbound -> ()
    ]} *)

type platform = Mac | Other
(** [Mod] is Cmd on [Mac] and Ctrl on [Other]. *)

(** {2 Chords} *)

type chord
(** One key press: modifiers and a key. A key is a character, [F1] to
    [F35], or one of [Enter Escape Tab Backspace Delete Insert Home End
    PageUp PageDown ArrowUp ArrowDown ArrowLeft ArrowRight Space]. Letters
    take Shift as a modifier; any other character already includes it
    ([?] is not [Shift-/]). *)

type seq = chord list
(** Chords pressed one after another: ["g c"]. *)

val key : ?ctrl:bool -> ?alt:bool -> ?shift:bool -> ?meta:bool -> string -> chord option
(** A key event. DOM [KeyboardEvent.key] names work as they are (["a"],
    ["ArrowUp"], [" "], ["F8"]). A letter's case is ignored, since Caps Lock
    shouldn't change a binding: Shift is the flag, so a terminal passes
    [~shift:true] for an upper-case letter. Returns [None] for a key alone
    such as ["Shift"]. *)

val parse : string -> seq option
(** Chords separated by spaces, each [Modifier-...-Key], with modifiers
    [Mod Ctrl Alt Shift Meta] (also [Cmd], [Option], [Control], [Super]) in
    any case: ["Mod-k"], ["g c"], ["F8"], ["Shift-ArrowUp"], ["Ctrl--"].
    An upper-case letter alone means Shift (["G"]), but with another
    modifier its case is ignored (["Ctrl-K"] is [Ctrl-k]), as people write
    it. *)

val to_string : ?platform:platform -> seq -> string
(** The canonical spelling, which {!parse} reads back: modifiers in the
    order Mod, Ctrl, Alt, Shift, Meta, and a shifted letter alone in upper
    case. With [platform], for display: Cmd on a Mac. *)

val equal : seq -> seq -> bool

(** {2 Bindings} *)

type 'a t
(** Bindings to actions of type ['a]. Each action has a name that is stable
    across runs, which is what overrides refer to. *)

type 'a binding = { keys : seq; action : 'a; scope : string }
(** [scope] is [""] for global. [keys] are as the platform delivers them,
    with [Mod] resolved. *)

val create : ?platform:platform -> ?timeout:float -> name:('a -> string) -> unit -> 'a t
(** [platform] defaults to [Other]. [timeout] (default [1.0], in the units
    of [~now]) is how long a half-typed sequence waits for its next key. *)

val bind : 'a t -> ?scope:string -> seq -> 'a -> unit
(** A default binding.
    @raise Invalid_argument for no keys, or a scope that is ["*"] or has
    whitespace. *)

val unbind : 'a t -> string -> unit
(** Remove the default bindings of the named action, as when a tool
    unmounts. *)

type 'a outcome = Fired of 'a | Pending | Unbound

val feed : 'a t -> scope:string list -> now:float -> chord -> 'a outcome
(** Add a key to the keys typed so far (dropped first if older than the
    timeout). [scope] is the active scope stack, innermost first; the
    global scope is always searched last. The innermost scope with a
    binding that equals or extends the typed keys decides: an exact match
    fires, a longer one waits. If no scope has one, the sequence ends as
    {!Unbound}, as in VS Code. *)

val pending : 'a t -> seq
(** The keys typed so far, to show while {!Pending}. *)

val cancel : 'a t -> unit
(** Drop them, on Escape or loss of focus. *)

val bindings : 'a t -> scope:string list -> 'a binding list
(** What is reachable with this scope stack active, inner scopes first: a
    cheat sheet, or the keys to show beside a command. *)

type conflict =
  | Same of { scope : string; keys : seq; actions : string * string }
  | Prefix of { scope : string; short : seq * string; long : seq * string }
      (** the shorter sequence always fires first *)

val conflicts : 'a t -> conflict list
(** Within each scope. An inner scope overriding an outer one is what
    scopes are for, so that isn't reported. *)

(** {2 Terminals} *)

type tty = {
  super : bool;  (** Cmd/Super reaches the application *)
  disambiguate : bool;  (** the kitty keyboard protocol: Ctrl-i is not Tab, and so on *)
  alt : bool;  (** Alt arrives, as an Escape prefix *)
  modified_special : bool;  (** modifiers on arrows, Home, F-keys are reported *)
  fkeys : int;  (** the highest F-key sent *)
}

val xterm : tty
val kitty : tty

val unreachable : tty -> platform -> seq -> string option
(** Why a terminal can't deliver a sequence, or [None] if it can. For
    example, ["Mod-k"] on a Mac is Cmd-k, which a terminal never sees. *)

(** {2 Overrides}

    The user's changes are kept apart from the defaults, so new defaults
    still arrive. They are saved as plain text, one line per sequence, with
    [*] for the global scope and nothing after [=] to unbind:
{v
*       palette        = Mod-p
ladder  ladder.center  = c c
*       chart.close    =
v}
    An override replaces an action's bindings in one scope. One for an
    action that isn't bound yet waits for it. *)

val override : 'a t -> ?scope:string -> string -> seq list -> unit
(** @raise Invalid_argument for a name or scope with whitespace. *)

val save : 'a t -> string

val load : 'a t -> string -> string list
(** Replace the overrides with the text's. Returns an error for each line
    that doesn't parse; the other lines still apply. *)
