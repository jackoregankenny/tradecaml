module Checked = struct
  type t = { owned : bool; ncols : Column.t array; tcols : string array array; mutable length : int }

  (* The field directories are ours. Each column covers [0,length), and
     only add_row can grow a log, so its text capacities stay equal. *)
  let set_length s n =
    if s.owned || n < s.length || n > Sys.max_array_length then invalid_arg "Source.set_length";
    Array.iter (fun a -> if Array.length a < n then invalid_arg "Source.set_length: short text field") s.tcols;
    Array.iter (fun c -> Column.reserve c n) s.ncols;
    s.length <- n

  let of_columns ~nums ~texts ~length =
    let s = { owned = false; ncols = Array.copy nums; tcols = Array.copy texts; length = 0 } in
    set_length s length;
    s

  let log ~nums ~texts () =
    { owned = true; ncols = Array.init nums (fun _ -> Column.create ()); tcols = Array.make texts [||]; length = 0 }

  let length s = s.length
  let nums s = Array.length s.ncols
  let texts s = Array.length s.tcols
  let set_texts s f a =
    if s.owned || Array.length a < s.length then invalid_arg "Source.set_texts";
    s.tcols.(f) <- a

  let[@inline always] check_row s r =
    if r < 0 || r >= s.length then invalid_arg "Source: row out of range"

  let[@inline always] num s f r = check_row s r; Column.get s.ncols.(f) r
  let[@inline always] text s f r = check_row s r; s.tcols.(f).(r)
  let[@zero_alloc] [@inline] set_num s ~row ~field v = check_row s row; Column.set s.ncols.(field) row v
  let[@zero_alloc] set_text s ~row ~field v = check_row s row; s.tcols.(field).(row) <- v

  (* Field loops use the corresponding directory length. Slot zero is
     read only for nonempty text directories, and growth precedes writes. *)
  let[@zero_alloc] [@inline never] grow_texts s n =
    for f = 0 to texts s - 1 do
      let a = Array.unsafe_get s.tcols f in
      Array.unsafe_set s.tcols f (Grow.strings_keep a (Grow.next ~have:(Array.length a) ~need:n))
    done

  let[@zero_alloc] add_row s =
    if not s.owned then invalid_arg "Source.add_row: not a log";
    let r = s.length in
    if texts s > 0 && r >= Array.length (Array.unsafe_get s.tcols 0) then grow_texts s (r + 1);
    for f = 0 to nums s - 1 do
      let c = Array.unsafe_get s.ncols f in
      Column.reserve c (r + 1);
      Column.set c r Float.nan
    done;
    for f = 0 to texts s - 1 do
      s.tcols.(f).(r) <- ""
    done;
    s.length <- r + 1;
    r
end

type t = Checked.t

(* Only Datatable's scans and placement use these. Schema.check validates
   field indices against fixed directories. Row ids come from [0,known),
   bounded by Source.length at append and valid thereafter since it never
   shrinks. Every column covers that prefix, including after set_texts. *)
let[@inline always] unsafe_num (s : t) f r = Column.get (Array.unsafe_get s.ncols f) r
let[@inline always] unsafe_text (s : t) f r = Array.unsafe_get (Array.unsafe_get s.tcols f) r
