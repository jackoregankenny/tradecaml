(* Keys in the browser's runtime: a few behaviours that depend on the int
   width or the JS runtime, and the palette's timings. No Printf, no
   floats printed: either would link the runtime the bundle guard bans. *)
open Keys

let fails = ref 0
let check name ok = if not ok then (incr fails; print_endline ("FAIL " ^ name))
let ms t0 = string_of_int (int_of_float ((Sys.time () -. t0) *. 1e3))

let () =
  let f = Fuzzy.create () in
  Fuzzy.set_query f "oc";
  check "oc ranking" (Fuzzy.score f "overview chart" = 42 && Fuzzy.score f "focus" = 40);
  Fuzzy.set_query f "xabc";
  let long = String.make 5000 'x' ^ "abc" in
  check "long candidate" (Fuzzy.score f long > 0 && (Fuzzy.positions f).(3) = 5002);
  let km = Keymap.create ~platform:Mac ~timeout:1000. () in
  Keymap.bind km (Keymap.parse_exn "Mod-k") "palette";
  let fired = match Keymap.feed km ~scope:[] ~now:1.7e12 (Option.get (Keymap.key ~meta:true "k")) with Fired a -> a | _ -> "" in
  check "feed with DOM timestamps" (String.equal fired "palette");
  (* 100k symbols, as in bench/keys_bench.ml but smaller and simpler. *)
  (* An LCG, not Random: Random's seeding links polymorphic compare and Printf. *)
  let seed = ref 7 in
  let rnd k = seed := (!seed * 1103515245 + 12345) land 0x3fffffff; !seed mod k in
  let table = Array.init 100_000 (fun _ -> String.init (3 + rnd 6) (fun _ -> Char.chr (65 + rnd 26))) in
  Fuzzy.set_query f "btc";
  ignore (Fuzzy.top f ~k:20 table);
  let t0 = Sys.time () in
  for _ = 1 to 10 do ignore (Fuzzy.top f ~k:20 table) done;
  print_endline ("fuzzy top 20 of 100k: " ^ ms t0 ^ " ms for 10 queries");
  let r = Command.create ~keymap:km () in
  for i = 0 to 2999 do
    Command.register r (Command.make ("cmd." ^ string_of_int i) ~title:("Open chart " ^ string_of_int i) (fun _ -> ()))
  done;
  let titles = Array.init 3000 (fun i -> "Open chart " ^ string_of_int i) in
  let t0 = Sys.time () in
  String.iteri (fun i _ -> Fuzzy.set_query f (String.sub "open chart 12" 0 (i + 1)); Array.iter (fun t -> ignore (Fuzzy.score f t)) titles) "open chart 12";
  print_endline ("  scores alone: " ^ ms t0 ^ " ms");
  let t0 = Sys.time () in
  String.iteri (fun i _ -> ignore (Command.search r (String.sub "open chart 12" 0 (i + 1)))) "open chart 12";
  print_endline ("search 3k commands, 13 keystrokes: " ^ ms t0 ^ " ms");
  if !fails > 0 then exit 1 else print_endline "keys in js: all checks passed"

let () =
  let f = Fuzzy.create () in
  let same = String.make 65536 'a' in
  Fuzzy.set_query f same;
  (* The full matrix would have 2^32 cells. A prefix needs none. *)
  assert (Fuzzy.score f same = 24 * String.length same + 32);
  assert ((Fuzzy.positions f).(65535) = 65535);
  assert (match Fuzzy.score f ("b" ^ same) with
    | exception Invalid_argument reason -> String.equal reason "Fuzzy.score: matrix too large"
    | _ -> false);
  Fuzzy.set_query f "ab";
  let top = Fuzzy.top f ~k:max_int [| "a-b"; "ab"; "AB"; "x" |] in
  assert (match top with [| 1; 2; 0 |] -> true | _ -> false)
