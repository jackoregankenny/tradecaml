open Ui.Grid

let check_edges a =
  let w = int_of_float a.(Array.length a - 1) in
  for x = -1 to w do
    let p = float_of_int x and expected = ref (-1) in
    for j = 0 to Array.length a - 2 do
      if a.(j) <= p && p < a.(j + 1) then expected := j
    done;
    assert (column a p = !expected)
  done

let geometry () =
  let cols = ladder ~traded:(Random.bool ()) ~cumulative:(Random.bool ()) in
  let width = float_of_int (Random.int 800) in
  let a = fit ~width cols in
  let n = Array.length cols in
  assert (a.(0) = 0. && a.(n) = width);
  assert (match cols.(n / 2) with Price -> true | _ -> false);
  Array.iteri (fun i field ->
      assert (match side field with
        | Some Md.Depth.Bid -> i < n / 2
        | Some Md.Depth.Ask -> i > n / 2
        | None -> i = n / 2)) cols;
  for i = 0 to n do assert (Float.abs (a.(i) +. a.(n - i) -. width) <= 1.) done;
  check_edges a;
  let widths = Array.init (Random.int 16) (fun _ -> Random.int 24) in
  let order = Array.init (Array.length widths) (fun i -> Array.length widths - i - 1) in
  let scale = 1. +. Random.float 4. in
  let a = edges ~scale ~width:(Array.get widths) order in
  Array.iteri (fun i c ->
      assert (Float.abs (a.(i + 1) -. a.(i) -. float_of_int (Int.max 4 widths.(c)) *. scale) <= 1.)) order;
  check_edges a;
  let h = 1 + Random.int 40 and available = Random.int 900 and totals = Random.bool () in
  let rows = rows ~height:(float_of_int h) ~totals (float_of_int available) in
  let used = (rows + 1 + Bool.to_int totals) * h in
  assert ((rows = 0 || used <= available) && used + h > available);
  let y = Random.int ((rows + 3) * h) - h in
  let expected = ref (-1) in
  for i = 0 to rows - 1 do
    if (i + 1) * h <= y && y < (i + 2) * h then expected := i
  done;
  assert (slot ~height:(float_of_int h) ~rows (float_of_int y) = !expected)

let repaint () =
  let stamps = Array.init 10 (fun _ -> stamp ()) and previous = Array.make 10 None in
  for _ = 1 to 20000 do
    let i = Random.int 10 and entry = Random.int 3 - 1 and flags = Random.int 2 in
    let version = if Random.bool () then max_int else min_int in
    let same = match previous.(i) with
      | None -> false
      | Some (e, v, f) -> e = entry && v = version && f = flags
    in
    assert (update stamps.(i) ~entry ~version ~flags <> same);
    previous.(i) <- Some (entry, version, flags)
  done

let text () =
  let measure s = float_of_int (String.length s) in
  let letters = Array.init (Random.int 30) (fun _ -> if Random.bool () then "€" else "x") in
  let s = String.concat "" (Array.to_list letters) and width = float_of_int (Random.int 50) in
  let best = ref (if width >= 3. then "…" else "") and prefix = ref "" in
  Array.iter (fun c ->
      prefix := !prefix ^ c;
      if measure !prefix +. 3. <= width then best := !prefix ^ "…") letters;
  assert (String.equal (shorten ~measure ~width s) (if measure s <= width then s else !best))

let () =
  Random.init 124;
  repaint ();
  for _ = 1 to 2000 do geometry (); text () done
