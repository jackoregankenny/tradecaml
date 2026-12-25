(* Compare every prefix of deterministic random streams to full rescans. *)
open Colstore
open Micro

let random = Random.State.make [| 2026; 12; 25 |]
let draw n = Random.State.int random n
let pick a = a.(draw (Array.length a))
let step () = pick [| 0.; 0.; 0.25; 0.5; 1.; 5.; 20. |]
let invalid f = match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let push c i x =
  Column.reserve c (i + 1);
  Column.set c i x

(* ---- As-of joins ---- *)

let linear times n q =
  let result = ref (-1) in
  for i = 0 to n - 1 do
    if Column.get times i <= q then result := i
  done;
  !result

let joins () =
  let times = Column.create ~bits:3 () and queries = Column.create ~bits:3 () in
  let cursor = Asof.create () and dst = Array.make 41 (-2) in
  let find n q = Asof.find cursor times ~n (Float_u.of_float q) in
  let check n q = assert (find n q = linear times n q) in
  let join n m = Asof.join times ~n ~queries ~m ~dst in
  join 0 0;
  invalid (fun () -> find min_int 0.);
  invalid (fun () -> join 0 max_int);
  invalid (fun () -> join (-1) 0);
  invalid (fun () -> join 0 min_int);
  let first = ref 0. and last = ref 0. in
  for n = 0 to 600 do
    if n > 0 then begin
      if n > 1 && draw 4 = 0 then begin
        first := !first -. step ();
        Column.prepend times 1;
        Column.set times 0 !first
      end else begin
        if n > 1 then last := !last +. step ();
        push times (n - 1) !last
      end
    end;
    check n !last;
    check n !first;
    check n infinity;
    check (draw (n + 1)) neg_infinity;
    let q = ref (float_of_int (draw 200 - 100)) in
    for j = 0 to 39 do
      q := !q +. step ();
      let x = if draw 7 = 0 then nan else !q in
      push queries j x;
      check n x
    done;
    join n 40;
    for j = 0 to 39 do assert (dst.(j) = linear times n (Column.get queries j)) done;
    assert (dst.(40) = -2)
  done;
  let ties = Column.create () in
  for i = 0 to 5000 do
    push ties i 1.;
    assert (Asof.find cursor ties ~n:(i + 1) (Float_u.of_float 1.) = i)
  done

let () = joins ()
