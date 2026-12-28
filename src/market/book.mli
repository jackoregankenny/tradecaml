@@ portable

(** Resting orders over time. One byte per price per bar. For example:
    {[
      let book = Book.create ~tick:0.25 ~row0:19800 ~rows:400 bars in
      Book.record book depth
    ]} *)
type t : mutable_data
val cap : int
val create : tick:float -> row0:int -> rows:int -> Bars.t -> t
(** Follow these bars, keeping the last 50,000. Row [r] is the Depth
    price [row0 + r] in ticks. Prices outside this fixed window are
    ignored. O(rows). Raises Invalid_argument unless [tick] is positive
    and finite, [rows] is 1..8192 and all prices fit ±(max_int lsr 2). *)

val record : t -> Md.Depth.t -> unit [@@zero_alloc]
val record_at : t -> i:int -> Md.Depth.t -> unit [@@zero_alloc]
(** Take a snapshot for the forming bar, or for bar [i] when loading
    history. Keep the largest size seen at each price, including across
    sides. O(rows) with dense depth, O(rows log levels) with sparse depth.
    Raises Invalid_argument without a bar in [\[first,length)]. *)

val record_rows : t -> int array -> unit [@@zero_alloc]
(** As [record], from signed lots in row order as returned by [latest].
    O(rows). Invalid_argument for wrong length, [min_int] or no bars. *)

val latest : t -> int -> int
(** Lots at row [r] in the last snapshot for the forming bar. Positive
    for bids, negative for asks. Larger side wins, bid on ties. Zero if
    missing. Invalid_argument outside the grid. O(1). *)

val has_depth : t -> int -> bool
val depth : t -> int -> int -> int
(** Has bar [i] had a snapshot? Its byte at row [r] is zero for no
    orders, otherwise [1 + floor(4 * log2 lots)]. O(1). *)

val bars : t -> Bars.t
val origin : t -> int
val first : t -> int
val length : t -> int
val rows : t -> int
val tick : t -> float
val row0 : t -> int
(** The bars and their current origin, retained range, and grid. O(1). *)

val entries : t -> int -> int * int
(** Group numbers [\[a,b)] at level [k], O(1). Bar [i] belongs to group
    [(i + origin) asr k]. Invalid_argument unless [0 <= k < Sys.int_size - 1]. *)

val visible : t -> k:int -> x0:float -> x1:float -> int * int
(** The first and last groups with a retained bar strictly inside [x0..x1],
    where bar [i] covers [i ± 0.5]. [(0, -1)] if there are none. O(1). *)

val prepare : t -> int -> unit
(** Build every missing group at a level, each in O(rows) after the two
    under it. Reads also build what they need. A group takes [rows] bytes
    once any of its bars has had orders. *)

val column : t -> k:int -> j:int -> Bytes.t
val version : t -> k:int -> j:int -> int
(** Each row of group [j] holds the largest byte its bars had there.
    Borrow the [rows] bytes, for reading only, until the next mutation, or
    read its change counter (may wrap). Invalid_argument outside [entries].
    O(1) cached, plus O(rows) per missing group down to the bars. *)

val brightest : t -> k:int -> j0:int -> j1:int -> int
(** The byte to draw in the brightest colour, and anything above it too, across
    groups [j0..j1] clipped to [entries]. In each group 99% of the prices with
    orders are at or under it, so one huge order can't darken the rest. It is
    also at least 8 times the middle size, so a lone big order still stands
    out, and never more than the largest. O(1) per cached group. *)
