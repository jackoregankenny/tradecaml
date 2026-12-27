@@ portable

(** Commands: one registry behind a palette (Cmd-K) and a typed,
    Bloomberg-style command line ([BTCUSDT chart 5m], [split right]).

    Tools register their commands when they mount and unregister them when
    they go, so completion always reflects what is on screen. Given a
    {!Keymap}, registering also binds each command's keys. Symbols
    complete through a function the caller supplies, typically a
    {!Fuzzy.top} over its own table.

    {[
      let fz = Fuzzy.create () in
      let symbols typed ~limit =                 (* the caller's own table *)
        Fuzzy.set_query fz typed;
        Array.map (fun i -> table.(i)) (Fuzzy.top fz ~k:limit table)
      in
      let r = Command.create ~keymap ~symbols () in
      Command.register r
        (Command.make "chart" ~title:"Open chart"
           ~args:[ { name = "symbol"; kind = Symbol; default = None };
                   { name = "interval"; kind = interval; default = None } ]
           open_chart);
      Command.exec r "BTCUSDT chart 5m"          (* Ok (): run with both values *)
    ]} *)

type kind =
  | Symbol
  | Int  (** decimal digits, with an optional sign *)
  | Float  (** decimal, finite: no [nan], [inf] or hex *)
  | Choice of string array  (** exact spelling first, then the first ASCII case-insensitive match *)
  | Text  (** the rest of the line, when it is the last argument *)
  | Word of { what : string; values : string list; valid : string -> bool }
      (** one word the caller defines, such as an interval from
          tradecaml.market:
          [Word { what = "an interval"; values = List.map Interval.label Interval.all;
                  valid = (fun s -> Option.is_some (Interval.of_label s)) }].
          [values] are offered while typing, [valid] decides what runs,
          and [what] names it in errors. *)

module Value : sig
  type t =
    | Symbol of string
    | Int of int
    | Float of float
    | Choice of string  (** as spelt in the choices *)
    | Text of string
    | Word of string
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

val create : ?keymap:Keymap.t -> ?symbols:(string -> limit:int -> string array) -> unit -> registry
(** [keymap]'s actions are command names. [symbols typed ~limit] gives up
    to [limit] symbols for what has been typed, best first. *)

val register : registry -> t -> unit
(** Replaces a command of the same name.
    @raise Invalid_argument for an empty name, whitespace in the name, an
    empty key sequence or an invalid binding scope. On failure the
    previous registration and its keys are unchanged. *)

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
    [chart BTCUSDT 5m]. A command in the first position wins if both
    words name commands. Spaces and tabs separate words, quotes are
    literal. A final [Text] takes the remaining words and internal spacing. *)

type command_hit = {
  command : t;  (** its [name] replaces the input from [start] *)
  name_hits : int array;  (** byte offsets in the name that matched, for highlighting *)
  title_hits : int array;  (** and in the title *)
  keys : Keymap.seq list;  (** its keys in the active scopes *)
}

type value_hit = { text : string; hits : int array }
(** A symbol or an argument's value: [text] replaces the input from [start]. *)

type completion = { line : parsed; commands : command_hit array; values : value_hit array }
(** Commands and values apart, each up to the limit, so neither crowds
    out the other. *)

val search : ?limit:int -> ?scope:string list -> registry -> string -> command_hit array
(** The palette (Cmd-K): the whole input, spaces and all, matched against
    every command's name and title. Ranked by the better {!Fuzzy} score of
    the two, then by how recently the command ran, then by name, so with
    nothing typed the most recent comes first. [limit] defaults to 20 and
    [scope] (the active scope stack) chooses the [keys] shown. *)

val complete : ?limit:int -> ?scope:string list -> registry -> string -> completion
(** The command line: candidates for the word being typed, best first,
    ranked as in {!search}. A first word completes as a command or a
    symbol, choices and [Word]s complete from their values (ties go to
    the one matching the case typed, so ["1M"] offers [1M] before [1m]),
    and symbols complete through [symbols]. A nonpositive limit returns
    no suggestions. The parsed command reflects the registry at entry,
    even if the symbol callback unregisters it. *)

val exec : registry -> string -> (unit, string) result
(** Parse a whole line, convert every argument (a missing one takes its
    default), and run. *)

val invoke : registry -> string -> (unit, string) result
(** Run a command by name with its defaults, for keys that fired it. *)
