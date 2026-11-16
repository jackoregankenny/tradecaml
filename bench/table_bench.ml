(* Datatable on 100,000 rows: placing them, applying a filter and a search,
   sorting, and the cost of one cell update with a sort active (the
   roadmap's case: 1,000 updates a second). Run:
     dune exec --root . --profile release bench/table_bench.exe -- [rows] *)
open Colstore
open Table
module D = Datatable

let now () = Unix.gettimeofday ()

(* Checked: an update allocates nothing, the call included. *)
let[@zero_alloc] update t row (vals : float array) i = D.set_num t ~row ~col:1 (Float_u.of_float (Array.unsafe_get vals i)) ~now:#1.

let time name f =
  let w0 = Gc.minor_words () and t0 = now () in
  let r = f () in
  let t1 = now () and w1 = Gc.minor_words () in
  Printf.printf "  %-34s %8.2f ms  (%.0f words)\n%!" name ((t1 -. t0) *. 1e3) (w1 -. w0);
  r

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 100_000 in
  let seed = ref 42 in
  let rnd k =
    seed := (!seed * 1103515245 + 12345) land 0x3fffffff;
    !seed mod k
  in
  let px = Column.create () and qty = Column.create () and chg = Column.create () in
  List.iter (fun c -> Column.reserve c n) [ px; qty; chg ];
  let syms = Array.init 5000 (fun i -> "S" ^ string_of_int i) in
  let books = [| "rates"; "credit"; "fx"; "equity"; "commod" |] in
  let sym = Array.init n (fun _ -> syms.(rnd 5000)) and book = Array.init n (fun _ -> books.(rnd 5)) in
  for i = 0 to n - 1 do
    Column.set px i (Float.of_int (rnd 100_000) /. 100.);
    Column.set qty i (Float.of_int (1 + rnd 1000));
    Column.set chg i (Float.of_int (rnd 2001 - 1000) /. 100.)
  done;
  let src = Source.of_columns ~nums:[| px; qty; chg |] ~texts:[| sym; book |] ~length:n in
  let cols =
    D.[| column "sym" Text (Str 0); column "px" (Price { tick = 0.01 }) (Num 0);
         column "qty" (Number { decimals = 0 }) (Num 1); column "chg" (Change { decimals = 2 }) (Num 2);
         column "book" Text (Str 1) |]
  in
  Printf.printf "datatable benchmark, %d rows\n%!" n;
  let t = time "create (place every row)" (fun () -> D.create cols src) in
  time "filter px > 500" (fun () -> D.set_filter t ~col:1 (Some (D.Gt 500.)));
  Printf.printf "    %d rows pass\n" (D.rows t);
  time "clear the filter" (fun () -> D.set_filter t ~col:1 None);
  time "search \"s12\"" (fun () -> D.set_search t "s12");
  Printf.printf "    %d rows pass\n" (D.rows t);
  time "clear the search" (fun () -> D.set_search t "");
  time "sort by px desc" (fun () -> D.set_sort t [ (1, D.Desc) ]);
  time "sort by book, chg, px" (fun () -> D.set_sort t [ (4, D.Asc); (3, D.Desc); (1, D.Asc) ]);
  time "sort by px desc again" (fun () -> D.set_sort t [ (1, D.Desc) ]);
  time "filter px > 500 (sorted)" (fun () -> D.set_filter t ~col:1 (Some (D.Gt 500.)));
  time "clear it" (fun () -> D.set_filter t ~col:1 None);
  (* Updates: random rows get a new px (the sort key) through the table. *)
  let updates name k =
    let rows = Array.init k (fun _ -> rnd n) and vals = Array.init k (fun _ -> Float.of_int (rnd 100_000) /. 100.) in
    (* Allocation, untimed: the clock boxes a float per call. *)
    let w0 = Gc.minor_words () in
    for i = 0 to k - 1 do
      update t rows.(i) vals i
    done;
    let words = (Gc.minor_words () -. w0) /. Float.of_int k in
    (* Latency, in batches of 100 (the clock resolves 1 us). *)
    let batch = 100 in
    let nb = k / batch in
    let lat = Array.make nb 0. in
    let t0 = now () in
    for j = 0 to nb - 1 do
      let s = now () in
      for i = j * batch to ((j + 1) * batch) - 1 do
        D.set_num t ~row:rows.(i) ~col:1 (Float_u.of_float vals.(k - 1 - i)) ~now:(Float_u.of_float s)
      done;
      lat.(j) <- (now () -. s) /. Float.of_int batch
    done;
    let mean = (now () -. t0) /. Float.of_int (nb * batch) in
    Array.sort Float.compare lat;
    Printf.printf "  %-34s mean %.2f us (100-update batches: p50 %.2f, p99 %.2f, max %.2f us); %.3f words/update; %.3f%% of a core at 1,000/s\n%!"
      name (mean *. 1e6) (lat.(nb / 2) *. 1e6) (lat.(nb * 99 / 100) *. 1e6) (lat.(nb - 1) *. 1e6) words
      (mean *. 1000. *. 100.)
  in
  updates "update px, sorted by px" 100_000;
  D.set_filter t ~col:1 (Some (D.Gt 200.));
  updates "  ... and filtered px > 200" 100_000;
  D.set_filter t ~col:1 None;
  time "group by book, then sym" (fun () -> D.set_group t [ 4; 0 ]);
  time "aggregates: sum qty, wmean px" (fun () ->
      D.set_agg t ~col:2 (Some D.Sum);
      D.set_agg t ~col:1 (Some (D.Wmean 2)));
  Printf.printf "    %d visible (headers)\n" (D.rows t);
  time "expand all" (fun () -> D.collapse_all t false);
  Printf.printf "    %d visible\n" (D.rows t);
  updates "update px, grouped + aggregated" 100_000;
  D.set_agg t ~col:1 (Some D.Max);
  updates "  ... with a max on px" 20_000;
  (* Reading a 50-row screen. *)
  let k = 2000 in
  let t0 = now () and acc = ref 0 in
  for i = 0 to k - 1 do
    let top = (i * 37) mod (D.rows t - 50) in
    for j = 0 to 49 do
      acc := !acc + D.row t (top + j) + D.version t (top + j)
    done
  done;
  Printf.printf "  %-34s %.1f us per screen (%d)\n" "row + version, 50 rows" ((now () -. t0) /. Float.of_int k *. 1e6) (!acc land 1)
