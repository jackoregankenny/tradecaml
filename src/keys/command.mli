(** Commands: a registry behind both a palette (Cmd-K) and a typed,
    Bloomberg-style command line ([BTCUSDT chart 5m], [split right]).

    Tools register their commands when they mount and unregister them when
    they go, so completion always reflects what is on screen. With a
    {!Keymap}, registering also binds each command's default keys. Symbols
    complete through a function the caller supplies, typically a
    {!Fuzzy.top} over its own symbol table.

    {[
      let r = Command.create ~keymap ~symbols () in
      Command.register r
        (Command.make "chart" ~title:"Open chart"
           ~args:[ Command.arg "symbol" Symbol; Command.arg "interval" Interval ]
           ~chords:[ Keymap.parse_exn "Mod-Shift-c" ]
           (fun _ -> ()));
      Command.exec r "BTCUSDT chart 5m"     (* Ok (): run with both values *)
    ]} *)

type span = Ms | S | Min | H | D | W | Mo

type interval = { count : int; span : span }
(** [5m] is [{ count = 5; span = Min }]; [1M] is a month. *)

val interval_of_string : string -> interval option
(** [250ms 30s 5m 1h 4h 1d 1w 1M] ([H D W] also accepted in upper case). *)

val interval_to_string : interval -> string

type kind =
  | Symbol
  | Interval
  | Int
  | Float
  | Choice of string array
  | Text  (** the rest of the line, spaces and all, when it's the last argument *)

module Value : sig
  type t =
    | Symbol of string
    | Interval of interval
    | Int of int
    | Float of float
    | Choice of string  (** as spelt in the choices *)
    | Text of string
end

type arg = { name : string; kind : kind; default : Value.t option }
(** An argument without a default is required. *)

val arg : ?default:Value.t -> string -> kind -> arg

type t = {
  name : string;  (** what is typed: one word, no spaces *)
  title : string;  (** what the palette shows *)
  args : arg list;
  chords : Keymap.seq list;  (** default keys *)
  scope : string;  (** keymap scope of [chords]; [""] is global *)
  run : Value.t list -> unit;  (** one value per argument, in order *)
}

val make :
  ?title:string -> ?args:arg list -> ?chords:Keymap.seq list -> ?scope:string -> string -> (Value.t list -> unit) -> t

type registry

val create : ?keymap:string Keymap.t -> ?symbols:(string -> limit:int -> string array) -> unit -> registry
(** [keymap] has command names as actions. [symbols prefix ~limit]: up to
    [limit] symbols for what has been typed, best first. *)

val register : registry -> t -> unit
(** Replaces a command of the same name.
    @raise Invalid_argument for an empty name or one with whitespace. *)

val unregister : registry -> string -> unit
val find : registry -> string -> t option
val commands : registry -> t list  (** in registration order *)

(** {2 The command line} *)

type completing =
  | Name of string option
      (** a command name; [Some subject] when a symbol was typed first, so
          only commands whose first argument is a [Symbol] fit *)
  | Arg of int * arg  (** an argument, by position *)
  | Extra  (** past the last argument *)
  | Unknown  (** no command recognised before this word *)

type parsed = {
  command : t option;
  raw : string list;  (** argument words so far, in argument order *)
  completing : completing;
  start : int;  (** byte offset of the word being typed *)
  prefix : string;  (** that word so far, [""] after a space *)
}

val parse : registry -> string -> parsed
(** Words are separated by spaces. The command name comes first, or second
    after a symbol when the command's first argument is a [Symbol]
    ([BTCUSDT chart 5m] is [chart BTCUSDT 5m]). *)

type candidate = {
  text : string;  (** replaces the input from [start] *)
  label : string;  (** what to show *)
  hits : int array;  (** byte offsets in [label] that matched, for highlighting *)
  keys : Keymap.seq list;  (** a command's keys in the active scopes *)
  command : t option;
}

val complete : ?limit:int -> ?scope:string list -> registry -> string -> parsed * candidate array
(** Candidates for the word being typed, best first (default [limit] 20).
    Command names rank by {!Fuzzy} score against name and title, then by
    how recently they ran, then alphabetically; with nothing typed that is
    most recent first. A first word also completes as a symbol. Intervals
    and choices complete from their values; symbols through [symbols]. *)

val exec : registry -> string -> (unit, string) result
(** Parse a whole line, check and convert every argument (missing ones take
    their default), and run. Choices match ignoring case, or by a unique
    prefix ([split r] for [right]). *)

val invoke : registry -> string -> (unit, string) result
(** Run a command by name with its defaults: for keys that fired it. *)
