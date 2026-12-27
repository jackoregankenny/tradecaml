@@ portable

(** Key bindings: chords, sequences, scopes, and the user's overrides.

    Headless. The caller turns its own key events (a DOM [KeyboardEvent], a
    terminal's input) into {!chord}s and feeds them in with a timestamp;
    there are no timers inside. One table drives the browser and the TTY,
    and {!unreachable} says which chords a terminal can't deliver.

    {[
      let km = Keymap.create ~platform:Mac ~timeout:1000. () in  (* ms, as DOM timestamps *)
      Keymap.bind km (Keymap.parse_exn "g c") "goto.chart";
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

val key : ?ctrl:bool -> ?alt:bool -> ?shift:bool -> ?meta:bool -> ?code:string -> string -> chord option
(** A key event. DOM [KeyboardEvent.key] names work as they are (["a"],
    ["ArrowUp"], [" "], ["F8"]). A letter's case is ignored, since Caps Lock
    shouldn't change a binding: Shift is the flag, so a terminal passes
    [~shift:true] for an upper-case letter. Returns [None] for a key alone
    such as ["Shift"].

    [code] is the physical key ([KeyboardEvent.code]: ["KeyK"],
    ["Digit1"]). With Ctrl, Alt or Meta held, it stands in for a key the
    layout turned into something else: a non-ASCII character (Option-k is
    ["˚"] on a Mac, Ctrl-с on a Russian layout) or a dead key. ASCII keys
    are taken as typed, so Dvorak and AZERTY users get their own letters.
    AltGr arrives from a browser as Ctrl+Alt: when
    [getModifierState "AltGraph"] holds, pass neither, and the character
    it typed is the key. *)

val parse : string -> seq option
(** Chords separated by spaces, each [Modifier-...-Key], with modifiers
    [Mod Ctrl Alt Shift Meta] (also [Cmd], [Option], [Control], [Super]) in
    any case: ["Mod-k"], ["g c"], ["F8"], ["Shift-ArrowUp"], ["Ctrl--"].
    An upper-case letter alone means Shift (["G"]), but with another
    modifier its case is ignored (["Ctrl-K"] is [Ctrl-k]), as people write
    it. Shift with any other character is [None]: write the character it
    types (["?"], not ["Shift-/"]), since that depends on the layout. *)

val parse_exn : string -> seq
(** {!parse} for keys written in code.
    @raise Invalid_argument when they don't parse. *)

val to_string : ?platform:platform -> seq -> string
(** The canonical spelling, which {!parse} reads back: modifiers in the
    order Mod, Ctrl, Alt, Shift, Meta, and a shifted letter alone in upper
    case. With [platform], for display: Cmd on a Mac. *)

val equal : seq -> seq -> bool

type modifier = Mod | Ctrl | Alt | Shift | Meta

val modifiers : chord -> modifier list
(** In canonical order, for drawing keycaps. *)

val key_name : chord -> string
(** The key without modifiers: ["k"], ["?"], ["ArrowUp"], ["F8"]. *)

val printable : chord -> bool
(** It would type a character (no Ctrl, Alt or Meta). Skip feeding these
    while a text field has focus, so typing there fires nothing. *)

(** {2 Bindings} *)

type t
(** Bindings from keys to actions. An action is a name that is stable
    across runs, such as a command's, which is what overrides refer to. *)

type origin =
  | Default
  | Override  (** the user's *)
  | Replaced  (** a default that an override replaced: listed, not active *)

type binding = { keys : seq; action : string; scope : string; origin : origin }
(** [scope] is [""] for global. [keys] are as the platform delivers them,
    with [Mod] resolved. *)

val create : ?platform:platform -> timeout:float -> unit -> t
(** [platform] defaults to [Other]. [timeout] is how long a half-typed
    sequence waits for its next key, in the units of [~now]: [1000.] for
    DOM timestamps in milliseconds, [1.] for seconds. *)

val bind : t -> ?scope:string -> seq -> string -> unit
(** A default binding.
    @raise Invalid_argument for no keys, or a scope that is ["*"] or has
    whitespace. *)

val unbind : t -> string -> unit
(** Remove the default bindings of the named action, as when a tool
    unmounts. *)

type outcome = Fired of string | Pending | Unbound

val feed : t -> scope:string list -> now:float -> chord -> outcome
(** Add a key to the keys typed so far (dropped first if older than the
    timeout). [scope] is the active scope stack, innermost first; the
    global scope is always searched last. The stack and modifiers are
    taken anew for every chord. Repeated events count as separate presses.
    A gap exactly equal to the timeout keeps the prefix. The innermost scope with a
    binding that equals or extends the typed keys decides: an exact match
    fires, a longer one waits. If no scope has one, the sequence ends as
    {!Unbound}, as in VS Code. Allocates the typed keys, a few words. *)

val pending : t -> now:float -> seq
(** The keys typed so far, to show while {!Pending}: empty once the
    timeout has passed. *)

val cancel : t -> unit
(** Drop them, on Escape or loss of focus. *)

val bindings : t -> scope:string list -> binding list
(** What is reachable with this scope stack active, inner scopes first: a
    cheat sheet, or the keys to show beside a command. Within a scope
    the first exact binding wins and hides its extensions. *)

val all : t -> binding list
(** Every binding in every scope, with its {!origin}: for a settings
    screen. Defaults first, in the order bound, then overrides. *)

type conflict =
  | Same of { scope : string; keys : seq; actions : string * string }
  | Prefix of { scope : string; short : seq * string; long : seq * string }
      (** the shorter sequence always fires first *)

val conflicts : t -> conflict list
(** Within each scope. An inner scope overriding an outer one is what
    scopes are for, so that isn't reported. *)

(** {2 Terminals} *)

type tty = {
  super : bool;  (** Cmd/Super reaches the application *)
  disambiguate : bool;  (** the kitty keyboard protocol: Ctrl-i is not Tab, and so on *)
  alt : bool;
      (** Alt arrives, as an Escape prefix; not by default in macOS
          Terminal and iTerm2, where Option types characters *)
  modified_special : bool;
      (** modifiers on arrows, Home, F-keys are reported; not on the Linux
          console *)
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
    An override replaces an action's bindings in one scope, and can give
    keys to an action that has no default ones. *)

val override : t -> ?scope:string -> string -> seq list -> unit
(** Pass an empty list to unbind.
    @raise Invalid_argument for an empty name or sequence, whitespace
    or [*] as a name or scope, or a scope beginning with [#] (a comment). *)

val save : t -> string

val load : t -> string -> string list
(** Replace the overrides with the text's. Returns an error for each line
    that doesn't parse; the other lines still apply. *)
