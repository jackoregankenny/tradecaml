(** Key bindings: chords, sequences, scopes, and the user's overrides.

    Headless: the caller turns its own key events (a DOM [KeyboardEvent], a
    terminal's input bytes) into {!chord}s and feeds them in with a
    timestamp; there are no timers inside. One table drives the browser and
    the TTY, and {!unreachable} says which of its chords a given terminal
    can't deliver.

    {[
      let km = Keymap.create ~platform:Mac ~name:Fun.id () in
      Keymap.bind km (Keymap.parse_exn "Mod-k") "palette";
      Keymap.bind km ~scope:"ladder" (Keymap.parse_exn "g c") "ladder.center";
      match Keymap.feed km ~scope:[ "ladder" ] ~now (Option.get (Keymap.key "g")) with
      | Pending -> (* show "g …" *) ()
      | Fired action -> run action
      | Unbound -> ()
    ]} *)

type platform = Mac | Other
(** [Mod] is Cmd on [Mac] and Ctrl on [Other]. *)

(** {2 Chords} *)

type chord = private { mods : int; key : string }
(** One key press: a set of {!Mods} and a key name. Key names are a single
    character (letters stored lower case, with Shift as a modifier; for any
    other character Shift is already in the character and dropped), [F1] to
    [F35], or one of [Enter Escape Tab Backspace Delete Insert Home End
    PageUp PageDown ArrowUp ArrowDown ArrowLeft ArrowRight Space]. *)

module Mods : sig
  val ctrl : int
  val alt : int
  val shift : int
  val meta : int  (** Cmd on macOS, Super/Win elsewhere *)

  val mod_ : int  (** Cmd on macOS, Ctrl elsewhere; resolved by the platform *)
end

val key : ?ctrl:bool -> ?alt:bool -> ?shift:bool -> ?meta:bool -> string -> chord option
(** A key event, normalised: DOM [KeyboardEvent.key] names work as they
    are (["a"], ["A"], ["ArrowUp"], [" "], ["F8"]), as do the aliases [Up],
    [Esc], [Return], [Del], [PgUp] and so on. The letter's case is ignored
    (Caps Lock); Shift is the flag, so a terminal passes [~shift:true] for
    an upper-case letter. [None] for something that isn't a key, such as
    ["Shift"] pressed alone or ["Unidentified"]. *)

type seq = chord list
(** Chords pressed one after another: ["g c"]. *)

val parse : string -> seq option
(** Chords separated by spaces, each [Modifier-...-Key] with modifiers
    [Mod], [Ctrl] (or [Control]), [Alt] ([Option]), [Shift], and [Meta]
    ([Cmd], [Command], [Super]), any case: ["Mod-k"], ["g c"], ["F8"],
    ["Shift-ArrowUp"], ["Ctrl--"]. An upper-case letter alone means Shift
    (["G"] is [Shift-g]); with another modifier its case is ignored
    (["Ctrl-K"] is [Ctrl-k]). *)

val parse_exn : string -> seq
(** @raise Invalid_argument *)

val to_string : ?platform:platform -> seq -> string
(** The canonical spelling, which {!parse} reads back to the same [seq]:
    modifiers in the order Mod, Ctrl, Alt, Shift, Meta, a shifted letter
    alone as upper case. With [platform], for display: [Mod] becomes [Cmd]
    or [Ctrl], and [Meta] on [Mac] becomes [Cmd]. *)

val resolve : platform -> chord -> chord
(** Replace [Mod] by what it means on a platform. *)

val equal : seq -> seq -> bool

(** {2 Bindings} *)

type 'a t
(** Bindings to actions of type ['a]. Each action has a name (stable across
    runs), which is what overrides refer to. *)

type 'a binding = { keys : seq; action : 'a; scope : string }
(** [scope] is [""] for global. *)

val create : ?platform:platform -> ?timeout:float -> name:('a -> string) -> unit -> 'a t
(** [platform] defaults to [Other]; [timeout] (default [1.0], in the units
    of [~now]) is how long a half-typed sequence waits for its next key. *)

val bind : 'a t -> ?scope:string -> seq -> 'a -> unit
(** A default binding. Scope names have no whitespace.
    @raise Invalid_argument for an empty [seq] or a scope with whitespace. *)

val unbind : 'a t -> string -> unit
(** Remove every default binding of the action with this name (a tool
    being unmounted). The user's overrides for it are kept. *)

type 'a outcome = Fired of 'a | Pending | Unbound

val feed : 'a t -> scope:string list -> now:float -> chord -> 'a outcome
(** Feed one key. [scope] is the active scope stack, innermost first; the
    global scope is always searched last. The innermost scope with a
    binding that equals or extends the keys typed so far decides: an exact
    match fires at once (a longer sequence starting with the same keys in
    that scope is shadowed, which {!conflicts} reports), a longer one
    leaves the sequence {!Pending}. A key that completes nothing ends the
    sequence and is {!Unbound} (it isn't retried on its own). A pending
    sequence older than the timeout is dropped before this key is read. *)

val pending : 'a t -> seq
(** The keys typed so far of an unfinished sequence. *)

val cancel : 'a t -> unit
(** Drop an unfinished sequence (on Escape, or focus loss). *)

val bindings : 'a t -> scope:string list -> 'a binding list
(** What is bound with this scope stack active, for a cheat sheet: inner
    scopes first, without the outer bindings they shadow. *)

val keys_for : 'a t -> scope:string list -> string -> seq list
(** The sequences that reach a named action with this scope stack active,
    to show beside it in a palette. *)

type conflict =
  | Same of { scope : string; keys : seq; actions : string * string }
      (** two actions on the same keys in one scope *)
  | Prefix of { scope : string; short : seq * string; long : seq * string }
      (** the shorter sequence fires first, so the longer is unreachable *)

val conflicts : 'a t -> conflict list
(** Within a scope; an inner scope overriding an outer one is the point of
    scopes, not a conflict. *)

(** {2 Terminals} *)

type tty = {
  super : bool;  (** Cmd/Super/Meta reaches the application *)
  disambiguate : bool;
      (** Ctrl-i is not Tab, Ctrl-Shift-k is not Ctrl-k, and so on (the
          kitty keyboard protocol) *)
  alt : bool;  (** Alt arrives (as an Escape prefix) *)
  modified_special : bool;
      (** modifiers on arrows, Home, F-keys and the like are reported
          (xterm's [CSI 1;m X]) *)
  fkeys : int;  (** the highest function key sent *)
}

val xterm : tty
(** A typical modern terminal without a keyboard protocol: no Super,
    ambiguous control codes, modified arrows, F1 to F12. *)

val vt100 : tty
(** No modifiers on special keys, F1 to F4. *)

val kitty : tty
(** The kitty keyboard protocol: everything except F-keys past F35. *)

val unreachable : tty -> platform -> seq -> string option
(** Why a terminal can't deliver a sequence, or [None] if it can.
    ["Mod-k"] on [Mac] is Cmd-k, which a terminal never sees. *)

val unreachable_bindings : 'a t -> tty -> ('a binding * string) list
(** Every effective binding a terminal can't deliver, and why. *)

(** {2 Overrides}

    The user's changes, kept apart from the defaults so that new defaults
    still arrive, and saved as plain text:
{v
# scope action = keys
*       palette        = Mod-p
ladder  ladder.center  = c c
ladder  ladder.center  = Home
*       chart.close    =
v}
    One line per sequence; [*] is the global scope; nothing after [=]
    unbinds. An override replaces an action's bindings in its scope. *)

val override : 'a t -> ?scope:string -> string -> seq list -> unit
(** @raise Invalid_argument for a name or scope with whitespace. *)

val reset : 'a t -> ?scope:string -> string -> unit
(** Back to the default for an action in a scope. *)

val save : 'a t -> string

val load : 'a t -> string -> string list
(** Replace the overrides with those in the text. Lines that don't parse
    are skipped and returned as error messages; the rest apply. *)
