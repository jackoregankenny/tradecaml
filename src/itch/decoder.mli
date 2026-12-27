@@ portable

(** Nasdaq TotalView-ITCH 5.0 daily files. Native only, requires 63-bit
    ints. All operations are O(1). Only [create] allocates.

    {[
      let m = Itch.create data in
      match Itch.decode m ~off:0 with
      | Message -> Some (Itch.kind m, Itch.locate m, Itch.next m)
      | _ -> None
    ]} *)

type buffer = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
type t
type result = Message | Incomplete | Unknown | Wrong_length | Overflow

val create : buffer -> t
(** Borrow the array. Keep bytes unchanged while reading the view. *)

val decode : t -> off:int -> result [@@zero_alloc]
(** [off] indexes the two-byte big-endian length. Missing bytes or an
    offset outside the buffer give [Incomplete]. Zero length or a complete
    frame of incorrect known size gives [Wrong_length], an unrecognised
    type [Unknown]. [Overflow] rejects any decoded unsigned 64-bit field
    above [max_int], including either order reference. Only [Message]
    moves the view. No validation of business rules or alpha codes. *)

val kind : t -> char [@@zero_alloc]
val next : t -> int [@@zero_alloc]
(** Type byte and offset just past the last successful frame. Initially
    NUL and zero. Y L V W K J N O expose only the common header. *)

(** Other accessors raise Invalid_argument before a successful decode,
    on the wrong type or for a bad zero-based character index. ASCII fields
    retain space padding. Prices are unsigned 32-bit units of $0.0001.
    Shares and other numbers are unsigned 32-bit unless specified. *)

val locate : t -> int [@@zero_alloc]
val tracking : t -> int [@@zero_alloc]
(** Unsigned 16-bit. Use the daily locate as the symbol table index. *)

val timestamp : t -> int [@@zero_alloc]
(** Unsigned 48-bit nanoseconds since midnight Eastern. *)

val stock : t -> int -> char [@@zero_alloc]
(** R H h A F P Q I, eight characters. *)

(** {2 Orders and trades} *)

val order_id : t -> int [@@zero_alloc]
(** A F E C X D U P, up to max_int. Original id on U. *)

val new_id : t -> int [@@zero_alloc]
(** U, up to max_int. *)

val side : t -> char [@@zero_alloc]
(** A F P, B or S. *)

val qty : t -> int [@@zero_alloc]
(** A F E C X U P Q, shares (up to max_int on Q). *)

val price : t -> int [@@zero_alloc]
(** A F C U P Q. Execution price on C. *)

val match_number : t -> int [@@zero_alloc]
(** E C P Q B, up to max_int. *)

val cross_type : t -> char [@@zero_alloc]
(** Q I. *)

val attribution : t -> int -> char [@@zero_alloc]
(** F, four characters. *)

val printable : t -> char [@@zero_alloc]
(** C. *)

(** {2 System event S} *)
val event : t -> char [@@zero_alloc]

(** {2 Trading action H} *)
val trading_state : t -> char [@@zero_alloc]
val reserved : t -> char [@@zero_alloc]
val reason : t -> int -> char [@@zero_alloc]
(** Four characters. *)

(** {2 Operational halt h}

    One market's own stoppage, on top of the trading action. *)
val halt_market : t -> char [@@zero_alloc]
(** [Q] Nasdaq, [B] BX, [X] PSX. *)

val halt_action : t -> char [@@zero_alloc]
(** [H] halted, [T] resumed. *)

(** {2 Stock directory R} *)
val market_category : t -> char [@@zero_alloc]
val financial_status : t -> char [@@zero_alloc]
val round_lot_size : t -> int [@@zero_alloc]
(** Shares. *)

val round_lots_only : t -> char [@@zero_alloc]
val issue_classification : t -> char [@@zero_alloc]
val issue_subtype : t -> int -> char [@@zero_alloc]
(** Two characters. *)

val authenticity : t -> char [@@zero_alloc]
val short_sale_threshold : t -> char [@@zero_alloc]
val ipo : t -> char [@@zero_alloc]
val luld_tier : t -> char [@@zero_alloc]
val etp : t -> char [@@zero_alloc]
val leverage_factor : t -> int [@@zero_alloc]
(** Raw integer factor. *)

val inverse : t -> char [@@zero_alloc]

(** {2 Net order imbalance indicator I} *)
val paired_shares : t -> int [@@zero_alloc]
val imbalance_shares : t -> int [@@zero_alloc]
(** Share counts up to max_int each. *)

val imbalance_direction : t -> char [@@zero_alloc]
val far_price : t -> int [@@zero_alloc]
val near_price : t -> int [@@zero_alloc]
val reference_price : t -> int [@@zero_alloc]
val price_variation : t -> char [@@zero_alloc]
