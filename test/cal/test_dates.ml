open Cal
module F = Stdlib_upstream_compatible.Float_u

let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let civil z = let #(y, m, d) = Civil.civil z in y, m, d

(* Count from a known Thursday, independently of the era arithmetic. *)
let walk first last start weekday =
  let z = ref start and wd = ref weekday in
  for y = first to last do
    let leap = y mod 400 = 0 || (y mod 4 = 0 && y mod 100 <> 0) in
    let lengths = [|31; (if leap then 29 else 28); 31; 30; 31; 30; 31; 31; 30; 31; 30; 31|] in
    Array.iteri (fun i n ->
      let m = i + 1 in
      assert (Civil.days_in_month y m = n);
      for d = 1 to n do
        assert (Civil.days y m d = !z);
        assert (civil !z = (y, m, d));
        assert (Civil.weekday !z = !wd);
        assert (Civil.nth_weekday y m ((d - 1) / 7 + 1) !wd = !z);
        if d + 7 > n then assert (Civil.nth_weekday y m (-1) !wd = !z);
        let t = F.to_float (Civil.time_of_day !z) in
        assert (Civil.day_of_time (F.of_float t) = !z);
        assert (Civil.day_of_time (F.of_float (t -. 0.125)) = !z - 1);
        incr z;
        wd := (!wd + 1) mod 7
      done) lengths
  done

let () =
  walk 1970 2401 0 3;
  (* Six complete 400-year cycles earlier. *)
  walk (-430) 1969 (-6 * 146097) 3;
  List.iter (fun y ->
    assert (civil (Civil.days y 1 1) = (y, 1, 1));
    assert (civil (Civil.days y 12 31) = (y, 12, 31))) [-5_000_000; 5_000_000];
  List.iter (fun z ->
    invalid (fun () -> Civil.days z 1 1);
    invalid (fun () -> civil z);
    invalid (fun () -> Civil.weekday z)) [min_int; max_int];
  invalid (fun () -> Civil.days 1900 2 29);
  invalid (fun () -> Civil.days 2000 0 1);
  invalid (fun () -> Civil.nth_weekday 2021 2 5 0);
  assert (Civil.day_of_time (F.of_float (Float.next_after 0. (-1.))) = -1);
  List.iter (fun t -> invalid (fun () -> Civil.day_of_time (F.of_float t))) [nan; infinity; neg_infinity; max_float]

let transition z before at after =
  let offset t = Zone.offset_at z (F.of_float t) in
  List.iter (fun dt ->
    let u = at +. dt in
    let o = if dt < 0. then before else after in
    assert (offset u = o);
    let l = Zone.to_local z (F.of_float u) in
    assert (F.to_float l = u +. float_of_int o);
    let expected = if dt >= 0. && dt < float_of_int (before - after) then u -. float_of_int (before - after) else u in
    assert (F.to_float (Zone.of_local z l) = expected)) [0.; -1.; 1.; -0.5; 0.5; 86400.; -86400.; 0.];
  let lo = at +. float_of_int (Int.min before after) and hi = at +. float_of_int (Int.max before after) in
  List.iter (fun local ->
    let l = F.of_float local in
    let inside = local >= lo && local < hi in
    assert (Zone.is_repeated z l = (inside && before > after));
    assert (Zone.is_skipped z l = (inside && before < after));
    let utc = local -. float_of_int (if local < hi then before else after) in
    assert (F.to_float (Zone.of_local z l) = utc);
    assert (F.to_float (Zone.boundary z l) = if inside && before < after then at else utc))
    [lo -. 1.; lo; (lo +. hi) /. 2.; hi -. 1.; hi]

let fixture line =
  match String.split_on_char ' ' line with
  | name :: year :: initial :: changes ->
      let z = Option.get (Zone.find name) in
      let before = ref (int_of_string initial) and actual = Zone.transitions z in
      assert (Zone.initial z = !before);
      assert (Zone.offset_at z (Civil.time_of_day (Civil.days (int_of_string year) 1 1)) = !before);
      assert (List.length changes = Array.length actual);
      List.iteri (fun i change ->
        match String.split_on_char ':' change with
        | [u; o] ->
            let at = float_of_string u and after = int_of_string o in
            assert (actual.(i) = (at, after));
            transition z !before at after;
            before := after
        | _ -> assert false) changes;
      List.iter (fun u ->
        let t = F.of_float u in
        assert (Zone.offset_at z t = if u = infinity then !before else Zone.initial z);
        assert (Float.equal (F.to_float (Zone.to_local z t)) u);
        assert (Float.equal (F.to_float (Zone.of_local z t)) u);
        assert (not (Zone.is_skipped z t || Zone.is_repeated z t))) [nan; neg_infinity; infinity];
      name
  | _ -> assert false

let () =
  let names = In_channel.with_open_text "offsets.txt" (fun ic -> List.map fixture (List.tl (In_channel.input_lines ic))) in
  assert (names = List.map Zone.name Zone.shipped);
  let open Zone in
  let build = of_transitions ~name:"test" ~initial:0 in
  List.iter (fun u -> invalid (fun () -> build [|u, 1|])) [infinity; neg_infinity; nan];
  invalid (fun () -> build [|0., 1; 172800., 2|]);
  invalid (fun () -> fixed ~name:"test" max_int);
  let z = build [|0., 0; 200000., 1800|] in
  assert (Array.length (transitions z) = 1);
  transition z 0 200000. 1800;
  let change day = { month = 1; day; at = 0; clock = Utc } in
  let dst = Some { starts = change (Day 20); ends = change (On_or_after (2, 0)); save = 3600 } in
  let era = { from_year = 2023; std = 0; dst } in
  let rules = of_rules ~name:"test" ~until:2024 in
  assert (initial (rules [era]) = 3600);
  invalid (fun () -> rules [era; era]);
  invalid (fun () -> rules [{era with std = max_int}]);
  invalid (fun () -> rules [])
