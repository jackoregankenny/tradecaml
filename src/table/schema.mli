@@ portable

(** The vocabulary of a table: its columns, and the terms its view is
    stated in (filters, sort directions, aggregates, pins). *)

(** {2 Columns} *)

type field =
  | Num of int  (** a numeric field of the source *)
  | Str of int  (** a text field of the source *)

type kind =
  | Text
  | Number of { decimals : int }  (** thousands separators on screen *)
  | Price of { tick : float }  (** rounded to the tick, with its decimals, nine at most *)
  | Change of { decimals : int }  (** signed: [+1.25], [-0.50] *)
  | Bar  (** an inline magnitude bar, drawn by the renderer *)
  | Spark  (** a sparkline, drawn by the renderer; the field is its sort value *)
  | Custom of string  (** the renderer dispatches on the tag *)

type column = { name : string; kind : kind; field : field; width : int }

val column : ?width:int -> string -> kind -> field -> column
(** [width] in the renderer's units (default 10). *)

val check : nums:int -> texts:int -> column -> unit
(** @raise Invalid_argument if the field isn't one of the source's, or the
    kind doesn't fit it ([Text] needs [Str], the numeric kinds [Num];
    [Custom] takes either). *)

val is_num : column -> bool

val format : plain:bool -> kind -> float -> string
(** A number as its kind shows it, through {!Scale.Text}; [""] for [nan].
    [plain] (for export) drops thousands separators. [Bar], [Spark] and
    [Custom] give the exact value. *)

(** {2 The view} *)

type pred =
  | Eq of float
  | Lt of float
  | Gt of float
  | Between of float * float  (** inclusive *)
  | One_of of float array
  | Is of string
  | Any_of of string array
  | Contains of string  (** case-insensitive (ASCII) *)

type dir = Asc | Desc

type agg =
  | Sum
  | Mean
  | Wmean of int  (** weighted by another numeric column *)
  | Min
  | Max
  | Count
  | Last  (** the value in the most recently appended row *)

type pin = Unpinned | Left | Right

val pred_fits : column -> pred -> bool
(** Numeric tests on numeric columns, text tests on text ones. *)

val agg_fits : column array -> int -> agg -> bool
(** [agg_fits cols c a]: [Count] and [Last] fit any column, the rest a
    numeric one ([Wmean]'s weight too). *)
