(* Week and exception intervals are in trade-date order, including across
   midnight. An interval lies within the two days ending at the next
   midnight. Zone.boundary preserves this order, even across a clock jump.
   Exceptions are unique and sorted. The only mutable state is a checked
   hint in [0, number of exceptions] for the first exception at or after
   the day being sought. *)

module F = Stdlib_upstream_compatible.Float_u

type hours = { weekday : int; intervals : (int * int) list }
type exception_day = Closed | Hours of (int * int) list
type session = #{ opens : float#; closes : float#; date : int }

type schedule = { periods : (int * int) list; first : int; last : int }
type t = {
  name : string;
  zone : Zone.t;
  week : schedule iarray;
  weekly : bool;
  exceptions : (int * schedule) iarray;
  hint : int Atomic.t;
}

let[@zero_alloc] name t = t.name
let[@zero_alloc] zone t = t.zone
let first_day = Civil.days (-5_000_000) 1 1
let last_day = Civil.days 5_000_000 12 31

(* Sentinels make the cross-midnight check vacuous for a closed day. *)
let closed = { periods = []; first = 86400; last = -86400 }

let schedule = function
  | [] -> closed
  | ((first, _) :: _ as periods) ->
      let last = List.fold_left (fun prev (a, b) ->
        if a < prev || b <= a || b > 86400 then invalid_arg "Calendar: invalid or overlapping hours";
        b) (-86400) periods in
      { periods; first; last }

let check_pair a b =
  if a.last > 86400 + b.first then invalid_arg "Calendar: overlap between trade dates"

let weekly_hours week =
  let seen = Array.make 7 false and days = Array.make 7 closed in
  List.iter (fun { weekday; intervals } ->
    if weekday < 0 || weekday > 6 || seen.(weekday) then invalid_arg "Calendar: invalid or duplicate weekday";
    seen.(weekday) <- true;
    days.(weekday) <- schedule intervals) week;
  Array.iteri (fun i a -> check_pair a days.((i + 1) mod 7)) days;
  Frozen.init 7 (Array.get days)

let replacements exceptions =
  let days = List.sort (fun (a, _) (b, _) -> Int.compare a b) exceptions in
  let[@tail_mod_cons] rec check prev = function
    | [] -> []
    | (day, ex) :: rest ->
        if day = prev || day < first_day || day > last_day then invalid_arg "Calendar: invalid or duplicate date";
        let hours = match ex with Closed -> closed | Hours xs -> schedule xs in
        (day, hours) :: check day rest
  in
  check min_int days

let build name zone week days =
  let regular day = Frozen.get week (Civil.weekday day) in
  let rec check prev = function
    | [] -> ()
    | (day, hours) :: rest ->
        if day > first_day && prev <> day - 1 then check_pair (regular (day - 1)) hours;
        if day < last_day then begin
          match rest with
          | (next, b) :: _ when next = day + 1 -> check_pair hours b
          | _ -> check_pair hours (regular (day + 1))
        end;
        check day rest
  in
  check min_int days;
  let weekly = List.exists (fun s -> match s.periods with [] -> false | _ -> true) (Frozen.to_list week) in
  { name; zone; week; weekly; exceptions = Frozen.of_list days; hint = Atomic.make 0 }

let create ~name ~zone ~week ?(exceptions = []) () =
  build name zone (weekly_hours week) (replacements exceptions)

let with_exceptions t exceptions =
  let[@tail_mod_cons] rec merge old fresh =
    match old, fresh with
    | [], xs | xs, [] -> xs
    | ((a, _) as x) :: xs, ((b, _) as y) :: ys ->
        let order = Int.compare a b in
        if order < 0 then x :: merge xs fresh
        else if order > 0 then y :: merge old ys
        else y :: merge xs ys
  in
  build t.name t.zone t.week (merge (Frozen.to_list t.exceptions) (replacements exceptions))

(* ---- Queries ---- *)

let[@zero_alloc] lower_bound t day =
  let k = Atomic.get t.hint and n = Frozen.length t.exceptions in
  if (k = 0 || fst (Frozen.get t.exceptions (k - 1)) < day)
     && (k = n || fst (Frozen.get t.exceptions k) >= day) then k
  else begin
    let lo = ref 0 and hi = ref n in
    while !lo < !hi do
      let mid = !lo + ((!hi - !lo) lsr 1) in
      if fst (Frozen.get t.exceptions mid) < day then lo := mid + 1 else hi := mid
    done;
    Atomic.set t.hint !lo;
    !lo
  end

let[@inline] missing () = #{ opens = F.of_float nan; closes = F.of_float nan; date = min_int }

let[@inline] endpoint t date seconds =
  Zone.boundary t.zone (F.of_float (F.to_float (Civil.time_of_day date) +. float_of_int seconds))

(* [opening] skips a session already in progress. Otherwise the first
   session closing after u also tells us whether we're currently open. *)
let[@zero_alloc] rec in_day t date u opening = function
  | [] -> missing ()
  | (a, b) :: rest ->
      let closes = endpoint t date b in
      if F.to_float closes <= F.to_float u then in_day t date u opening rest
      else begin
        let opens = endpoint t date a in
        if F.to_float opens >= F.to_float closes || (opening && F.to_float opens <= F.to_float u)
        then in_day t date u opening rest
        else #{ opens; closes; date }
      end

let[@zero_alloc] rec seek t day i u opening =
  let next = if i < Frozen.length t.exceptions then fst (Frozen.get t.exceptions i) else max_int in
  let date = if t.weekly then day else next in
  if date > last_day then missing ()
  else begin
    let special = date = next in
    let hours = if special then snd (Frozen.get t.exceptions i) else Frozen.get t.week (Civil.weekday date) in
    let s = in_day t date u opening hours.periods in
    if s.#date <> min_int then s
    else seek t (date + 1) (if special then i + 1 else i) u opening
  end

let[@zero_alloc] find t u opening =
  let d = Float.floor (F.to_float u /. 86400.) in
  if not (d >= float_of_int first_day && d <= float_of_int last_day) then missing ()
  else begin
    (* A trade date ends no later than its following midnight + 18h UTC. *)
    let day = Int.max first_day (int_of_float d - 1) in
    seek t day (lower_bound t day) u opening
  end

let[@zero_alloc] session_of t u =
  let s = find t u false in
  if F.to_float s.#opens <= F.to_float u then s else missing ()

let[@zero_alloc] trade_date t u = (session_of t u).#date
let[@zero_alloc] is_open t u = trade_date t u <> min_int
let[@zero_alloc] next_open t u = (find t u true).#opens
let[@zero_alloc] next_close t u = (find t u false).#closes

(* ---- Example calendars ---- *)

let week n a b = List.init n (fun weekday -> { weekday; intervals = [a, b] })

let always_open = create ~name:"Always open" ~zone:Zone.utc ~week:(week 7 0 86400) ()
let cme_globex = create ~name:"CME Globex" ~zone:Zone.chicago ~week:(week 5 (-25200) 57600) ()

(* Gregorian computus (Meeus/Jones/Butcher). *)
let good_friday y =
  let a = y mod 19 and b = y / 100 and c = y mod 100 in
  let f = (b + 8) / 25 in
  let g = (b - f + 1) / 3 in
  let h = (19 * a + b - b / 4 - g + 15) mod 30 in
  let l = (32 + 2 * (b mod 4) + 2 * (c / 4) - h - c mod 4) mod 7 in
  let m = (a + 11 * h + 22 * l) / 451 in
  let p = h + l - 7 * m + 114 in
  Civil.days y (p / 31) (p mod 31 + 1) - 2

let holidays y =
  let date = Civil.days y and nth = Civil.nth_weekday y in
  let observed d = match Civil.weekday d with 5 -> d - 1 | 6 -> d + 1 | _ -> d in
  (* Saturday New Year never takes the previous year's last trading day. *)
  let jan = date 1 1 and thanksgiving = nth 11 4 3 in
  let days = [
    (if Civil.weekday jan = 6 then jan + 1 else jan);
    nth 1 3 0; nth 2 3 0; good_friday y; nth 5 (-1) 0;
    observed (date 7 4); nth 9 1 0; thanksgiving; observed (date 12 25)
  ] in
  let days = if y >= 2022 then observed (date 6 19) :: days else days in
  let early d = if Civil.weekday d < 5 && not (List.exists (Int.equal d) days)
    then Some (d, Hours [34200, 46800]) else None in
  List.map (fun d -> d, Closed) days @ List.filter_map early [date 7 3; thanksgiving + 1; date 12 24]

let us_equities =
  let exceptions = List.concat (List.init 80 (fun i -> holidays (2020 + i))) in
  create ~name:"US equities" ~zone:Zone.new_york ~week:(week 5 34200 57600) ~exceptions ()
