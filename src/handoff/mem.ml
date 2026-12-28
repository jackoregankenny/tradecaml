module Shared = struct
  type t = int Atomic.t

  let create n = Atomic.make n
  let alone n = Atomic.make_contended n
  let[@inline] get t = Atomic.get t

  (* Saying [int] here is what lets the compiler use one instruction on x86. *)
  let[@inline] set t (n : int) = Atomic.set t n
  let[@inline] exchange t (n : int) = Atomic.exchange t n
end

module Words = struct
  (* Domains take turns with these bytes, as the interface says. *)
  type t : sync_data = { bytes : Bytes.t }
  [@@unsafe_allow_any_mode_crossing]

  external load : Bytes.t -> int -> int64 @@ portable = "%caml_bytes_get64u"
  external store : Bytes.t -> int -> int64 -> unit @@ portable = "%caml_bytes_set64u"

  let most = Sys.max_string_length / 8
  let create n = { bytes = Bytes.make (n * 8) '\000' }
  let[@inline] int t i = Int64.to_int (load t.bytes (i * 8))
  let[@inline] set_int t i n = store t.bytes (i * 8) (Int64.of_int n)
  let[@inline] float t i = Float_u.of_float (Int64.float_of_bits (load t.bytes (i * 8)))

  let[@inline] set_float t i x =
    store t.bytes (i * 8) (Int64.bits_of_float (Float_u.to_float x))

  let[@inline] move row into at n =
    for i = 0 to n - 1 do
      store into.bytes ((at + i) * 8) (load row.bytes (i * 8));
      store row.bytes (i * 8) 0L
    done
end
