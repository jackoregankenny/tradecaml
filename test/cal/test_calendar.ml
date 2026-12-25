open Cal
open Calendar
module F = Stdlib_upstream_compatible.Float_u

let midnight d = F.to_float (Civil.time_of_day d)
let utc z d seconds = F.to_float (Zone.of_local z (F.of_float (midnight d +. float_of_int seconds)))
let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

(* Published NYSE schedules, month and day, then 13:00 closes.
   See the dated announcements linked in src/cal/README.md. *)
let nyse = [|
  [101; 120; 217; 410; 525; 703; 907; 1126; 1225], [1127; 1224];
  [101; 118; 215; 402; 531; 705; 906; 1125; 1224], [1126];
  [117; 221; 415; 530; 620; 704; 905; 1124; 1226], [1125];
  [102; 116; 220; 407; 529; 619; 704; 904; 1123; 1225], [703; 1124];
  [101; 115; 219; 329; 527; 619; 704; 902; 1128; 1225], [703; 1129; 1224];
  [101; 120; 217; 418; 526; 619; 704; 901; 1127; 1225], [703; 1128; 1224];
  [101; 119; 216; 403; 525; 619; 703; 907; 1126; 1225], [1127; 1224];
  [101; 118; 215; 326; 531; 618; 705; 906; 1125; 1224], [1126];
  [117; 221; 414; 529; 619; 704; 904; 1123; 1225], [703; 1124]
|]

let equities d =
  let #(y, m, day) = Civil.civil d in
  let closed, early = nyse.(y - 2020) and key = 100 * m + day in
  if Civil.weekday d >= 5 || List.mem key closed then []
  else [34200, (if List.mem key early then 46800 else 57600)]

(* List all sessions, then discard past closes one at a time. Generate
   padding at both ends so the first and last checked boundaries have
   neighbours. None of the model's endpoints fall inside a clock jump. *)
let model cal z hours =
  let first = Civil.days 2020 1 1 and last = Civil.days 2028 12 31 in
  let sessions = ref [] in
  for d = last + 10 downto first - 10 do
    let periods = List.map (fun (a, b) -> utc z d a, utc z d b, d) (hours d) in
    sessions := periods @ !sessions
  done;
  let rec check rest u =
    match rest with
    | (_, b, _) :: rest when b <= u -> check rest u
    | (a, b, d) :: (next, _, _) :: _ ->
        let t = F.of_float u and inside = a <= u in
        let actual = session_of cal t in
        assert (is_open cal t = inside);
        assert (trade_date cal t = if inside then d else min_int);
        assert (actual.#date = if inside then d else min_int);
        assert (Float.equal (F.to_float actual.#opens) (if inside then a else nan));
        assert (Float.equal (F.to_float actual.#closes) (if inside then b else nan));
        assert (F.to_float (next_open cal t) = if inside then next else a);
        assert (F.to_float (next_close cal t) = b);
        rest
    | _ -> assert false
  in
  let cursor = ref !sessions in
  let probe u = cursor := check !cursor u in
  let probes = List.concat_map (fun (a, b, d) ->
    if first <= d && d <= last then [a -. 1.; a; a +. 1.; b -. 1.; b; b +. 1.] else []) !sessions in
  List.iter probe (List.sort Float.compare probes);
  let random = Random.State.make [|42|] in
  for _ = 1 to 1000 do
    let t = midnight first +. Random.State.float random (midnight (last + 1) -. midnight first) in
    ignore (check !sessions t);
    ignore (check !sessions t)
  done

let weekdays intervals d = if Civil.weekday d < 5 then intervals else []
let daily zone intervals =
  create ~name:"daily" ~zone ~week:(List.init 7 (fun weekday -> { weekday; intervals })) ()

let () =
  model us_equities Zone.new_york (fun d ->
    let y = Civil.year d in
    if d = Civil.days 2029 1 1 then [] else if y < 2020 || y > 2028 then weekdays [34200, 57600] d else equities d);
  model cme_globex Zone.chicago (weekdays [-25200, 57600]);
  model always_open Zone.utc (fun _ -> [0, 86400]);
  let split = [32400, 41400; 45000, 55800] in
  let tokyo = create ~name:"split" ~zone:Zone.tokyo ~week:(List.init 5 (fun weekday -> {weekday; intervals = split})) () in
  model tokyo Zone.tokyo (weekdays split);
  let overnight = [-10800, 14400] in
  model (daily Zone.new_york overnight) Zone.new_york (fun _ -> overnight)

let () =
  let z = Zone.new_york and d = Civil.days 2024 3 10 in
  let spring = F.of_float (midnight d +. 7. *. 3600.) in
  let t = daily z [7200, 9000; 10200, 11400] in
  let s = session_of t spring in
  assert (F.to_float s.#opens = F.to_float spring);
  assert (F.to_float s.#closes = F.to_float spring +. 600.);
  let fall = midnight (Civil.days 2024 11 3) +. 5. *. 3600. in
  let t = daily z [5400, 7200] in
  let s = session_of t (F.of_float (fall +. 3600.)) in
  assert (F.to_float s.#opens = fall +. 1800.);
  assert (F.to_float s.#closes = fall +. 7200.);
  let no_session cal t =
    let s = session_of cal t in
    assert (not (is_open cal t));
    assert (s.#date = min_int && trade_date cal t = min_int);
    List.iter (fun x -> assert (Float.is_nan x))
      [F.to_float s.#opens; F.to_float s.#closes; F.to_float (next_open cal t); F.to_float (next_close cal t)]
  in
  List.iter (fun t -> no_session always_open (F.of_float t)) [nan; infinity; neg_infinity; max_float; -.max_float];
  let make week exceptions = create ~name:"test" ~zone:Zone.utc ~week ~exceptions () in
  let empty = make [] [] in
  no_session empty #0.;
  let once = with_exceptions empty [10, Hours [-60, 60]; 1, Closed] in
  assert (F.to_float (next_open once (F.of_float (-1.))) = midnight 10 -. 60.);
  assert (trade_date once (Civil.time_of_day 10) = 10);
  no_session once (F.of_float (midnight 10 +. 60.));
  let special = with_exceptions us_equities [Civil.days 2025 1 9, Closed; Civil.days 2024 11 29, Hours [34200, 57600]] in
  let at y m day = F.of_float (utc z (Civil.days y m day) 50400) in
  assert (is_open special (at 2024 11 29) && not (is_open us_equities (at 2024 11 29)));
  assert (not (is_open special (at 2025 1 9)) && is_open us_equities (at 2025 1 9));
  assert (trade_date always_open (F.of_float (-0.5)) = -1);
  let mon = {weekday = 0; intervals = [0, 86400]} in
  invalid (fun () -> make [mon; mon] []);
  invalid (fun () -> make [mon; {weekday = 1; intervals = [-1, 1]}] []);
  invalid (fun () -> make [{mon with weekday = max_int}] []);
  invalid (fun () -> make [] [0, Closed; 0, Closed]);
  invalid (fun () -> make [] [min_int, Closed]);
  invalid (fun () -> make [] [0, Hours [0, 0]]);
  invalid (fun () -> make [] [0, Hours [0, max_int]]);
  invalid (fun () -> with_exceptions always_open [0, Hours [-1, 1]])
