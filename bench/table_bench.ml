(* Datatable on 100,000 rows: placing them, a filter and a search, sorting,
   grouping, and the live workload: single cell updates (timed one by one
   on a monotonic clock, so the worst case shows) and frames of updates
   followed by a screen read (window, cell text, totals). Run:
     scripts/bench.sh table_bench [rows] [--scans-only] *)
open Colstore
open Table
module D = Datatable

external ns : unit -> int = "table_bench_ns" [@@noalloc]

let ms t0 = Float.of_int (ns () - t0) /. 1e6

(* [updates] indexes rows and vals together over their common length k.
   Checked: an update allocates nothing, the call included. *)
let[@zero_alloc] update t row (vals : float array) i = D.set_num t ~row ~col:1 (Float_u.of_float (Array.unsafe_get vals i))

let time name f =
  let w0 = Gc.minor_words () and t0 = ns () in
  let r = f () in
  let t = ms t0 and w1 = Gc.minor_words () in
  Printf.printf "  %-34s %8.2f ms  (%.0f words)\n%!" name t (w1 -. w0);
  r

(* View changes are deterministic: the best of [reps] shows the cost
   without the noise of whatever else the machine is doing. *)
let best ?(reps = 10) name f =
  let one () = let t0 = ns () in f (); ms t0 in
  let b = List.fold_left Float.min Float.infinity (List.init reps (fun _ -> one ())) in
  Printf.printf "  %-34s %8.2f ms  (best of %d)\n%!" name b reps

let pct a p = a.(Int.min (Array.length a - 1) (Array.length a * p / 1000))

let dist name unit a =
  Array.sort Int.compare a;
  let f x = Float.of_int x /. unit in
  let mean = Float.of_int (Array.fold_left ( + ) 0 a) /. Float.of_int (Array.length a) /. unit in
  Printf.printf "  %-34s mean %.2f, p50 %.2f, p99 %.2f, p99.9 %.2f, worst %.2f\n%!" name mean (f (pct a 500))
    (f (pct a 990)) (f (pct a 999)) (f a.(Array.length a - 1))

let rnd =
  let seed = ref 42 in
  fun k ->
    seed := (!seed * 1103515245 + 12345) land 0x3fffffff;
    !seed mod k

let price () = Float.of_int (rnd 100_000) /. 100.

(* [k] random rows get a new px (the sort key), timed one by one, in us. *)
let updates t n name k =
  let rows = Array.init k (fun _ -> rnd n) and vals = Array.init k (fun _ -> price ()) in
  let w0 = Gc.minor_words () in
  let lat = Array.init k (fun i -> let s = ns () in update t rows.(i) vals i; ns () - s) in
  let words = (Gc.minor_words () -. w0) /. Float.of_int k in
  dist (Printf.sprintf "%s (us, %.0f words)" name words) 1e3 lat

(* 60 frames a second at 1,000 updates a second: 17 updates, then what a
   renderer reads for a 50-row screen of 5 columns and the totals. *)
let frames t n k =
  let buf = Array.make 50 0 and chars = ref 0 in
  let frame () =
    for _ = 1 to 17 do
      D.set_num t ~row:(rnd n) ~col:1 (Float_u.of_float (price ()))
    done;
    let got = D.window t ~top:(rnd (Int.max 1 (D.rows t - 50))) buf in
    for i = 0 to got - 1 do
      for c = 0 to 4 do
        chars := !chars + String.length (D.cell_text t buf.(i) c) + D.version_of t buf.(i)
      done
    done;
    for c = 0 to 4 do
      chars := !chars + String.length (D.cell_text t (-1) c)
    done
  in
  let lat = Array.init k (fun _ -> let s = ns () in frame (); ns () - s) in
  dist (Printf.sprintf "frame: 17 updates + screen (us, %d)" (!chars land 1)) 1e3 lat

let source n =
  let px = Column.create () and qty = Column.create () and chg = Column.create () in
  List.iter (fun c -> Column.reserve c n) [ px; qty; chg ];
  let syms = Array.init 5000 (fun i -> "S" ^ string_of_int i) in
  let books = [| "rates"; "credit"; "fx"; "equity"; "commod" |] in
  let sym = Array.init n (fun _ -> syms.(rnd 5000)) and book = Array.init n (fun _ -> books.(rnd 5)) in
  for i = 0 to n - 1 do
    Column.set px i (price ());
    Column.set qty i (Float.of_int (1 + rnd 1000));
    Column.set chg i (Float.of_int (rnd 2001 - 1000) /. 100.)
  done;
  Source.of_columns ~nums:[| px; qty; chg |] ~texts:[| sym; book |] ~length:n

let cols =
  Schema.[| column "sym" Text (Str 0); column "px" (Price { tick = 0.01 }) (Num 0);
            column "qty" (Number { decimals = 0 }) (Num 1); column "chg" (Change { decimals = 2 }) (Num 2);
            column "book" Text (Str 1) |]

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 100_000 in
  Printf.printf "datatable benchmark, %d rows\n%!" n;
  let w0 = Gc.minor_words () and start = ns () in
  let src = source n in
  let ready = ns () in
  let t = D.create cols src in
  let stop = ns () in
  let elapsed a b = Float.of_int (b - a) /. 1e6 in
  Printf.printf "  create (source + placement)          %8.2f ms  (source %.2f, placement %.2f, %.0f words)\n%!"
    (elapsed start stop) (elapsed start ready) (elapsed ready stop) (Gc.minor_words () -. w0);
  best "filter px > 500" (fun () -> D.set_filter t ~col:1 (Some (Schema.Gt 500.)));
  Printf.printf "    %d rows pass\n" (D.rows t);
  best "clear the filter" (fun () -> D.set_filter t ~col:1 None);
  best "search \"s12\"" (fun () -> D.set_search t "s12");
  best "clear the search" (fun () -> D.set_search t "");
  if Array.length Sys.argv > 2 && Sys.argv.(2) = "--scans-only" then exit 0;
  time "sort by px desc" (fun () -> D.set_sort t [ (1, Schema.Desc) ]);
  time "sort by book, chg, px" (fun () -> D.set_sort t [ (4, Schema.Asc); (3, Schema.Desc); (1, Schema.Asc) ]);
  time "sort by px desc again" (fun () -> D.set_sort t [ (1, Schema.Desc) ]);
  updates t n "update px, sorted by px" 100_000;
  D.set_filter t ~col:1 (Some (Schema.Gt 200.));
  updates t n "  ... and filtered px > 200" 100_000;
  D.set_filter t ~col:1 None;
  time "group by book, then sym" (fun () -> D.set_group t [ 4; 0 ]);
  time "aggregates: sum qty, wmean px" (fun () ->
      D.set_agg t ~col:2 (Some Schema.Sum);
      D.set_agg t ~col:1 (Some (Schema.Wmean 2)));
  Printf.printf "    %d visible (headers)\n" (D.rows t);
  updates t n "update px, grouped + aggregated" 100_000;
  frames t n 5_000;
  D.set_agg t ~col:1 (Some Schema.Max);
  updates t n "  ... with a max on px" 100_000;
  frames t n 5_000;
  let buf = Array.make 50 0 in
  let k = 20_000 in
  let lat = Array.init k (fun i ->
      let s = ns () in
      let got = D.window t ~top:((i * 37) mod (D.rows t - 50)) buf in
      let acc = ref 0 in
      for j = 0 to got - 1 do acc := !acc + D.version_of t buf.(j) done;
      ignore (Sys.opaque_identity !acc);
      ns () - s)
  in
  dist "window + version_of, 50 rows (us)" 1e3 lat;
  D.set_viewport t ~top:(D.rows t / 2) ~height:50;
  updates t n "  ... with a max, scrolled" 100_000
