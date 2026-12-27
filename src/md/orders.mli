@@ stateless

(** Displayed orders for one instrument. Ids and caller-supplied [born]
    tags are arbitrary ints (32 bits in the browser). Prices are ticks
    within ±(max_int lsr 2). Quantities are positive lots, up to max_int
    per level. No matching or time ordering is inferred.

    {[
      let b = Md.Orders.create () in
      Md.Orders.add b ~id:7 ~side:Bid ~price:100 ~qty:8 ~born:42;
      Md.Orders.reduce b ~id:7 ~qty:3;
      assert (Md.Orders.born b 7 = 42 && Md.Orders.qty b 7 = 5)
    ]}

    Creation, count and depth are O(1). Id operations take expected
    amortised O(1), plus O(log n) per changed side with n levels, O(n)
    when a level appears or disappears. Growth through Grow only. Peak
    live count is limited to the largest power of two at most
    [Sys.max_array_length / 8]. Invalid updates raise Invalid_argument
    before changing the book, including unknown ids, duplicate live ids,
    invalid prices or quantities, overfills and capacity overflow. *)

type t : mutable_data

val create : unit -> t
val count : t -> int [@@zero_alloc]
val depth : t -> Depth.t [@@zero_alloc]
(** Live sparse depth. Treat as read-only. *)

val mem : t -> int -> bool [@@zero_alloc]

(** These four lookups raise Invalid_argument for an absent id. *)
val side : t -> int -> Depth.side [@@zero_alloc]
val price : t -> int -> int [@@zero_alloc]
val qty : t -> int -> int [@@zero_alloc]
val born : t -> int -> int [@@zero_alloc]

val add : t -> id:int -> side:Depth.side -> price:int -> qty:int -> born:int -> unit [@@zero_alloc]

(** Both subtract lots, preserving [born] and deleting on full depletion. *)
val execute : t -> id:int -> qty:int -> unit [@@zero_alloc]
val reduce : t -> id:int -> qty:int -> unit [@@zero_alloc]
val remove : t -> id:int -> unit [@@zero_alloc]

val replace : t -> id:int -> new_id:int -> price:int -> qty:int -> born:int -> unit [@@zero_alloc]
(** Keep the side, reset priority to the new [born]. [new_id] may reuse [id]. *)
