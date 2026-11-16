(** Commands: one registry behind a palette (Cmd-K) and a typed,
    Bloomberg-style command line ([BTCUSDT chart 5m], [split right]).

    Tools register their commands when they mount and unregister them when
    they go, so completion always reflects what is on screen. Given a
    {!Keymap}, registering also binds each command's keys. Symbols
    complete through a function the caller supplies, typically a
    {!Fuzzy.top} over its own table.

    {[
      let r = Command.create ~keymap ~symbols () in
      Command.register r
        (Command.make "chart" ~title:"Open chart"
           ~args:[ { name = "symbol"; kind = Symbol; default = None };
                   { name = "interval"; kind = Interval; default = None } ]
           open_chart);
      Command.exec r "BTCUSDT chart 5m"     (* Ok (): run with both values *)
    ]} *)

type span = Ms | S | Min | H | D | W | Mo

type interval = { count : int; span : span }
(** Written [250ms 30s 5m 1h 1d 1w 1M] ([M] is a month). *)

type kind =
  | Symbol
  | Interval
  | Int
  | Float
  | Choice of string array  (** matched ignoring case *)
  | Text  (** the rest of the line, when it is the last argument *)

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
(** An argument with no default is required. *)

type t = {
  name : string;  (** what is typed: one word *)
  title : string;  (** what the palette shows *)
  args : arg list;
  chords : Keymap.seq list;  (** default keys *)
  scope : string;  (** the keymap scope of [chords]; [""] is global *)
  run : Value.t list -> unit;  (** one value per argument, in order *)
}

val make :
  ?title:string -> ?args:arg list -> ?chords:Keymap.seq list -> ?scope:string -> string -> (Value.t list -> unit) -> t
(** The title defaults to the name; the rest to nothing. *)

type registry

val create : ?keymap:string Keymap.t -> ?symbols:(string -> limit:int -> string array) -> unit -> registry
(** [keymap]'s actions are command names. [symbols typed ~limit] gives up
    to [limit] symbols for what has been typed, best first. *)

val register : registry -> t -> unit
(** Replaces a command of the same name.
    @raise Invalid_argument for a name that is empty or has whitespace. *)

val unregister : registry -> string -> unit

(** {2 The command line} *)

type completing =
  | Name of string option
      (** a command; [Some subject] after a leading symbol, so only commands
          whose first argument is a [Symbol] fit *)
  | Arg of int * arg  (** an argument, by position *)
  | Nothing  (** past the last argument, or after an unknown word *)

type parsed = {
  command : t option;
  completing : completing;
  start : int;  (** byte offset of the word being typed *)
  prefix : string;  (** that word so far; [""] after a space *)
}

val parse : registry -> string -> parsed
(** The command's name comes first, or second after a symbol when the
    command's first argument is a [Symbol]: [BTCUSDT chart 5m] is
    [chart BTCUSDT 5m]. *)

type candidate = {
  text : string;  (** replaces the input from [start] *)
  label : string;  (** what to show *)
  hits : int array;  (** byte offsets in [label] that matched *)
  keys : Keymap.seq list;  (** a command's keys in the active scopes *)
}

val complete : ?limit:int -> ?scope:string list -> registry -> string -> parsed * candidate array
(** Candidates for the word being typed, best first ([limit] defaults to
    20). Commands rank by {!Fuzzy} score against name or title, then by how
    recently they ran, then alphabetically, so with nothing typed the most
    recent comes first. A first word also completes as a symbol, intervals
    and choices complete from their values, and symbols complete through
    [symbols]. *)

val exec : registry -> string -> (unit, string) result
(** Parse a whole line, convert every argument (a missing one takes its
    default), and run. *)

val invoke : registry -> string -> (unit, string) result
(** Run a command by name with its defaults, for keys that fired it. *)
