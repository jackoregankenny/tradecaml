@@ portable

(** Independent jobs on several cores. *)

val count : unit -> int
(** Number of domains available to [Multicore], including the caller. *)

val map :
  ('a : value mod portable contended) ('b : value mod portable contended).
  cores:int -> ('a -> 'b) @ portable -> 'a array -> 'b array
(** [map ~cores f xs] applies [f] to each element of [xs], returning results
    in input order. Up to [cores] domains take jobs as they become free,
    including the caller. There are at most [count ()] domains and at most
    one per job. With [cores:1] or inside another job, this runs on the
    calling domain alone. If a helper cannot start, the remaining domains
    share the work.

    A job starts when a worker claims its index. The first failure stops
    further claims. After all workers finish, the caller raises the exception
    of the lowest failed index with its original backtrace if recording is
    enabled on the caller.

    @raise Invalid_argument if [cores] is less than one. *)
