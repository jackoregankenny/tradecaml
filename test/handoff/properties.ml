open Handoff
open Colstore

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let sizes create =
  List.iter (fun bad ->
    invalid (fun () -> create bad 1);
    invalid (fun () -> create 1 bad)) [0; -1; min_int; max_int];
  List.iter (fun (n, width) -> invalid (fun () -> create n width))
    [max_int, max_int; 2, max_int / 2; 1 lsl 32, 1 lsl 32]

let bad_indices n f = List.iter f [-1; min_int; n; max_int]

type field = Int of int | Float of float

let values = [|Int min_int; Int max_int; Float nan; Float (-0.); Float infinity;
               Float neg_infinity; Float (Int64.float_of_bits 1L)|]

(* Use both views of unset fields, and compare floats bit for bit. *)
let rows width set set_float get get_float =
  let pending = Array.make width None in
  let put i v =
    pending.(i) <- Some v;
    match v with Int n -> set i n | Float f -> set_float i f
  in
  let change () =
    let i = Random.int width in
    match Random.int 3 with
    | 0 -> put i (Int (Random.bits ()))
    | 1 -> put i (Float (Random.float 1.))
    | _ -> put i values.(Random.int (Array.length values))
  in
  let send () =
    let row = Array.copy pending in
    Array.fill pending 0 width None;
    row
  in
  let bounds () =
    bad_indices width (fun i ->
      invalid (fun () -> set i 7);
      invalid (fun () -> set_float i 1.);
      invalid (fun () -> get i);
      invalid (fun () -> get_float i))
  in
  let check = function
    | None ->
        invalid (fun () -> get 0);
        invalid (fun () -> get_float 0)
    | Some row ->
        Array.iteri (fun i -> function
          | None -> assert (get i = 0 && Int64.bits_of_float (get_float i) = 0L)
          | Some (Int n) -> assert (get i = n)
          | Some (Float x) -> assert (Int64.bits_of_float (get_float i) = Int64.bits_of_float x)) row
  in
  put, change, send, bounds, check

let ring (capacity, room) width =
  let open Ring in
  let t = create ~capacity ~width in
  let w = writer t and r = reader t in
  invalid (fun () -> writer t);
  invalid (fun () -> reader t);
  let put, change, send, bounds, check =
    rows width (set w) (fun i x -> set_float w i (Float_u.of_float x))
      (get r) (fun i -> Float_u.to_float (get_float r i))
  in
  let queue = ref [] and current = ref None in
  let packed () = List.length !queue + Bool.to_int (Option.is_some !current) = room in
  let write () =
    if packed () then invalid (fun () -> push w)
    else (push w; queue := !queue @ [send ()])
  in
  let read () =
    assert (next r = (!queue <> []));
    match !queue with
    | [] -> current := None
    | x :: xs -> current := Some x; queue := xs
  in
  let verify () = assert (full w = packed ()); check !current in
  verify ();
  Array.iter (fun v ->
    put 0 v; write (); read (); verify (); bounds ();
    read (); verify ()) values;
  for _ = 1 to room do write () done;
  put 0 (Int 19); write (); read (); verify (); write (); read (); write ();
  for _ = 1 to 5000 do
    (match Random.int 10 with
     | 0 -> bounds ()
     | 1 | 2 -> read ()
     | 3 | 4 -> write ()
     | _ -> change ());
    verify ()
  done;
  while !queue <> [] do read (); verify () done;
  read (); verify ()

let latest keys width =
  let open Latest in
  let t = create ~keys ~width in
  let w = writer t and r = reader t in
  invalid (fun () -> writer t);
  invalid (fun () -> reader t);
  let put, change, send, bounds, check =
    rows width (set w) (fun i x -> set_float w i (Float_u.of_float x))
      (get r) (fun i -> Float_u.to_float (get_float r i))
  in
  let changed = ref [] and history = Array.make keys [] and current = ref None in
  let write k =
    publish w k;
    history.(k) <- send () :: history.(k);
    if not (List.mem k !changed) then changed := !changed @ [k]
  in
  let read () =
    match !changed with
    | [] -> assert (next r = -1); current := None
    | k :: ks ->
        assert (next r = k);
        changed := ks;
        current := Some (List.hd history.(k))
  in
  let bad_key () = bad_indices keys (fun k -> invalid (fun () -> publish w k)) in
  check None;
  Array.iter (fun v ->
    put 0 v; bad_key (); write 0; read (); check !current; bounds ();
    read (); check !current) values;
  for _ = 1 to 5000 do
    (match Random.int 12 with
     | 0 -> bounds ()
     | 1 -> bad_key ()
     | 2 | 3 -> read ()
     | 4 | 5 | 6 -> write (Random.int keys)
     | _ -> change ());
    check !current
  done;
  while !changed <> [] do read (); check !current done;
  read (); check !current

let () =
  Random.init 1729;
  sizes (fun capacity width -> Ring.create ~width ~capacity);
  sizes (fun keys width -> Latest.create ~keys ~width);
  List.iter (fun width ->
    List.iter (fun size -> ring size width) [1,1; 2,2; 3,4; 4,4; 5,8; 31,32];
    List.iter (fun keys -> latest keys width) [1; 2; 3; 7; 16]) [1; 2; 9]
