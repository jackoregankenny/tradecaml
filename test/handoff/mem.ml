(* A step names exactly one location. Marks let the model observe the
   start and finish of a call, without synchronising the two clocks. *)
type op = New of int * int64 | Get | Set of int | Exchange of int
        | Read | Write of int64 | Mark
type _ Effect.t += Step : int * op -> int64 Effect.t

external perform : int64 Effect.t -> int64 @@ portable = "%perform"
let step address op = perform (Step (address, op))
let mark () = ignore (step (-1) Mark)

module Shared = struct
  type t = int
  let create n = Int64.to_int (step (-1) (New (1, Int64.of_int n)))
  let alone = create
  let get t = Int64.to_int (step t Get)
  let set t n = ignore (step t (Set n))
  let exchange t n = Int64.to_int (step t (Exchange n))
end

module Words = struct
  type t = { base : int; size : int }
  let most = 64
  let create size =
    assert (size >= 0 && size <= most);
    { base = Int64.to_int (step (-1) (New (size, 0L))); size }
  let at t i = assert (0 <= i && i < t.size); t.base + i
  let read t i = step (at t i) Read
  let write t i n = ignore (step (at t i) (Write n))
  let int t i = Int64.to_int (read t i)
  let set_int t i n = write t i (Int64.of_int n)
  let float t i = Float_u.of_float (Int64.float_of_bits (read t i))
  let set_float t i f = write t i (Int64.bits_of_float (Float_u.to_float f))
  let move src dst at n =
    for i = 0 to n - 1 do
      write dst (at + i) (read src i);
      write src i 0L
    done
end

(* For a plain word, remember each domain's last read and last write.
   For an atomic, remember the clock of the store a load will see. *)
type cell = {
  mutable value : int64;
  reads : int array;
  writes : int array;
  release : int array;
}

let memory () =
  let cells = Hashtbl.create 32 and clocks = Array.make_matrix 2 2 0 in
  fun domain address op ->
    let clock = clocks.(domain) and other = 1 - domain in
    clock.(domain) <- clock.(domain) + 1;
    match op with
    | Mark -> 0L
    | New (size, value) ->
        let base = Hashtbl.length cells in
        let zeros () = Array.make 2 0 in
        for i = base to base + size - 1 do
          Hashtbl.add cells i { value; reads = zeros (); writes = zeros (); release = zeros () }
        done;
        Int64.of_int base
    | Get | Set _ | Exchange _ | Read | Write _ ->
        let c = Hashtbl.find cells address in
        let old = c.value in
        let acquire () = clock.(other) <- max clock.(other) c.release.(other) in
        let store n =
          Array.blit clock 0 c.release 0 2;
          c.value <- Int64.of_int n
        in
        let check access =
          if access.(other) > clock.(other) then
            Printf.ksprintf failwith "race on word %d, D%d step %d vs D%d step %d"
              address other access.(other) domain clock.(domain)
        in
        (match op with
         | Get -> acquire ()
         | Set n -> store n
         | Exchange n -> acquire (); store n
         | Read -> check c.writes; c.reads.(domain) <- clock.(domain)
         | Write n ->
             check c.writes; check c.reads;
             c.writes.(domain) <- clock.(domain);
             c.value <- n
         | _ -> assert false);
        old
