(* Fuzzy top-20 over 100k synthetic symbols, per query length: what the
   palette does on every keystroke. Symbols look like exchange tickers
   (BTCUSDT, ETH-PERP, SOLUSD_240329, AAPL.O); queries are half prefixes,
   half scattered picks from a random symbol, so most of them match
   something. Run:
     dune exec --root . --profile release bench/keys_bench.exe -- [symbols] *)
open Keys

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 100_000 in
  let st = Random.State.make [| 7 |] in
  let rnd k = Random.State.int st k in
  let letter () = Char.chr (65 + rnd 26) in
  let quotes = [| "USDT"; "USD"; "USDC"; "BTC"; "ETH"; "EUR"; "" |] in
  let suffix () =
    match rnd 6 with
    | 0 -> "-PERP"
    | 1 -> "_" ^ string_of_int (240000 + rnd 1300)
    | 2 -> ".O"
    | _ -> ""
  in
  let table =
    Array.init n (fun _ ->
        let base = String.init (2 + rnd 4) (fun _ -> letter ()) in
        base ^ quotes.(rnd (Array.length quotes)) ^ suffix ())
  in
  let f = Fuzzy.create () in
  let queries len =
    Array.init 200 (fun i ->
        let s = table.(rnd n) in
        let s = if String.length s < len then s ^ String.make (len - String.length s) 'X' else s in
        if i mod 2 = 0 then String.sub s 0 len
        else begin
          (* [len] characters of [s] in order, picked at random. *)
          let picks = Array.make (String.length s) false in
          let c = ref 0 in
          while !c < len do
            let j = rnd (String.length s) in
            if not picks.(j) then (picks.(j) <- true; incr c)
          done;
          let b = Buffer.create len in
          Array.iteri (fun j p -> if p then Buffer.add_char b (Char.lowercase_ascii s.[j])) picks;
          Buffer.contents b
        end)
  in
  Printf.printf "fuzzy top-20 over %d symbols (200 queries per length)\n%!" n;
  Printf.printf "  len   mean ms   p50 ms   p99 ms   max ms   ns/symbol   matches*  words/query\n%!";
  for len = 1 to 8 do
    let qs = queries len in
    (* Warm up the scratch. *)
    Fuzzy.set_query f qs.(0);
    ignore (Fuzzy.top f ~k:20 table : int array);
    let times = Array.make (Array.length qs) 0. and matched = ref 0 in
    let w0 = Gc.minor_words () in
    Array.iteri
      (fun i q ->
        let t0 = Unix.gettimeofday () in
        Fuzzy.set_query f q;
        let r = Fuzzy.top f ~k:20 table in
        times.(i) <- (Unix.gettimeofday () -. t0) *. 1e3;
        matched := !matched + Array.length r)
      qs;
    let words = (Gc.minor_words () -. w0) /. float_of_int (Array.length qs) in
    (* How many symbols a typical query matches at all. *)
    Fuzzy.set_query f qs.(1);
    let hits = Array.fold_left (fun a s -> if Fuzzy.score f s > 0 then a + 1 else a) 0 table in
    let sorted = Array.copy times in
    Array.sort Float.compare sorted;
    let m = Array.length sorted in
    let mean = Array.fold_left ( +. ) 0. times /. float_of_int m in
    Printf.printf "  %3d  %8.2f %8.2f %8.2f %8.2f   %9.1f   %7d   %11.1f\n%!" len mean sorted.(m / 2)
      sorted.(m * 99 / 100) sorted.(m - 1) (mean *. 1e6 /. float_of_int n) hits words
  done;
  print_endline "  * symbols matching the second query of the length, a scattered one"

(* The palette: ~3k titled commands, ~300 with keys, typed one key at a
   time. *)
let () =
  let st = Random.State.make [| 11 |] in
  let pick a = a.(Random.State.int st (Array.length a)) in
  let verbs = [| "open"; "close"; "toggle"; "show"; "hide"; "reset"; "save"; "load"; "split"; "focus"; "move"; "clear" |] in
  let nouns = [| "chart"; "ladder"; "layout"; "grid"; "crosshair"; "volume"; "orders"; "positions"; "alerts"; "watchlist"; "depth"; "tape"; "footprint"; "drawing"; "indicator" |] in
  let quals = [| "left"; "right"; "all"; "panel"; "window"; "settings"; "overlay"; "legend"; "scale"; "theme" |] in
  let km = Keymap.create ~timeout:1.0 () in
  let r = Command.create ~keymap:km () in
  let keys = [| "a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j" |] in
  for i = 0 to 2999 do
    let v = pick verbs and n = pick nouns and q = pick quals in
    let name = n ^ "." ^ v ^ "." ^ q ^ "." ^ string_of_int i in
    let chords = if i mod 10 = 0 then [ Option.get (Keymap.parse (pick keys ^ " " ^ pick keys ^ " " ^ string_of_int (i / 10 mod 10))) ] else [] in
    Command.register r (Command.make name ~title:(String.capitalize_ascii v ^ " " ^ n ^ " " ^ q) ~chords (fun _ -> ()))
  done;
  let time f =
    let t0 = Unix.gettimeofday () in
    for _ = 1 to 20 do f () done;
    (Unix.gettimeofday () -. t0) *. 1e3 /. 20.
  in
  let typing label run line =
    let worst = ref 0. and total = ref 0. in
    for len = 1 to String.length line do
      let t = time (fun () -> run (String.sub line 0 len)) in
      total := !total +. t;
      if t > !worst then worst := t
    done;
    Printf.printf "  %-8s %-22S  mean %6.2f ms/key   worst %6.2f ms\n%!" label line (!total /. float_of_int (String.length line)) !worst
  in
  print_endline "palette over 3000 commands (300 with keys), per keystroke";
  List.iter (typing "complete" (fun s -> ignore (Command.complete r s))) [ "chart.open"; "layout.save.12"; "tape" ];
  List.iter (typing "search" (fun s -> ignore (Command.search r s))) [ "open chart"; "toggle grid overlay"; "tape" ]
