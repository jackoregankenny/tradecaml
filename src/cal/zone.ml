(* Time zones: see the interface.

   Invariants, kept by the two constructors and nothing else:
   - [starts.(0)] is [neg_infinity] and [starts] strictly increases, each
     instant more than two days after the one before. [offs.(k)] is the
     offset from [starts.(k)] to [starts.(k + 1)] (or forever, for the last).
   - Consecutive offsets differ, so every entry after the first is a real
     change.
   - [k] is a valid index: the interval of the last [offset_at] answer, a
     hint only. One atomic snapshot per lookup, always checked against
     immutable bounds. Another domain can only spoil the hit rate. *)

module Fu = Stdlib_upstream_compatible.Float_u


type t = { name : string; starts : float iarray; offs : int iarray; k : int Atomic.t }

let[@zero_alloc] name t = t.name
let[@zero_alloc] initial t = Frozen.get t.offs 0
let two_days = 172800.
let max_offset = 64800

let[@inline] upper t k =
  if k + 1 < Frozen.length t.offs then Frozen.get t.starts (k + 1) else infinity

(* Largest k with starts.(k) <= u; starts.(0) is -inf, so k >= 0. *)
let[@zero_alloc] search t u =
  let u = Fu.to_float u in
  let lo = ref 0 and hi = ref (Frozen.length t.offs) in
  while !hi - !lo > 1 do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    if Frozen.get t.starts mid <= u then lo := mid else hi := mid
  done;
  !lo

let[@zero_alloc] offset_at t instant =
  let u = Fu.to_float instant in
  let k = Atomic.get t.k in
  if Frozen.get t.starts k <= u && u < upper t k then Frozen.get t.offs k
  else if Float.is_nan u then Frozen.get t.offs 0
  else begin
    let k = search t instant in
    Atomic.set t.k k;
    Frozen.get t.offs k
  end

let[@inline always] offset_f t u = offset_at t (Fu.of_float u)
let[@zero_alloc] to_local t u = let u = Fu.to_float u in Fu.of_float (u +. float_of_int (offset_f t u))

(* A local time's offsets a day either side: at most one change lies
   between them, so [l - before] and [l - after] are the only candidates. *)
let[@inline always] valid t l o = offset_f t (l -. float_of_int o) = o

(* For interval endpoints, clamp the whole gap to the change itself.
   Moving 02:50 to 03:50 would put it after an endpoint at 03:10. *)
let[@zero_alloc] resolve t l ~clamp =
  let l = Fu.to_float l in
  let ob = offset_f t (l -. 86400.) and oa = offset_f t (l +. 86400.) in
  if ob = oa || valid t l ob then Fu.of_float (l -. float_of_int ob)
  else if valid t l oa then Fu.of_float (l -. float_of_int oa)
  else if clamp then Fu.of_float (Frozen.get t.starts (search t (Fu.of_float (l +. 86400.))))
  else Fu.of_float (l -. float_of_int ob)

let[@zero_alloc] of_local t l = resolve t l ~clamp:false
let[@zero_alloc] boundary t l = resolve t l ~clamp:true

let[@zero_alloc] is_repeated t l =
  let l = Fu.to_float l in
  let ob = offset_f t (l -. 86400.) and oa = offset_f t (l +. 86400.) in
  ob <> oa && valid t l ob && valid t l oa

let[@zero_alloc] is_skipped t l =
  let l = Fu.to_float l in
  let ob = offset_f t (l -. 86400.) and oa = offset_f t (l +. 86400.) in
  ob <> oa && (not (valid t l ob)) && not (valid t l oa)

(* ---- Construction ---- *)

let check_offset o = if o < -max_offset || o > max_offset then invalid_arg "Zone: offset beyond 18 hours"

let check_step prev (u, o) =
  check_offset o;
  if not (Float.is_finite u && u -. prev > two_days) then
    invalid_arg "Zone: transitions must be finite, increasing and over two days apart";
  u

let of_transitions ~name ~initial ts =
  check_offset initial;
  ignore (Array.fold_left check_step neg_infinity ts);
  let ts = Array.to_list ts in
  (* Drop entries that change nothing, keeping the invariant. *)
  let[@tail_mod_cons] rec dedupe prev = function
    | [] -> []
    | (_, o) :: rest when Int.equal o prev -> dedupe prev rest
    | (u, o) :: rest -> (u, o) :: dedupe o rest
  in
  let ts = Array.of_list ((neg_infinity, initial) :: dedupe initial ts) in
  { name; starts = Frozen.init (Array.length ts) (fun i -> fst ts.(i));
    offs = Frozen.init (Array.length ts) (fun i -> snd ts.(i)); k = Atomic.make 0 }

let fixed ~name o = of_transitions ~name ~initial:o [||]
let utc = fixed ~name:"UTC" 0
let transitions t = Array.init (Frozen.length t.offs - 1) (fun i -> (Frozen.get t.starts (i + 1), Frozen.get t.offs (i + 1)))

(* ---- Rules ---- *)

type day = Day of int | Nth of int * int | On_or_after of int * int
type clock = Wall | Standard | Utc
type change = { month : int; day : day; at : int; clock : clock }
type dst = { save : int; starts : change; ends : change }
type era = { from_year : int; std : int; dst : dst option }

let change_day y c =
  match c.day with
  | Day d -> Civil.days y c.month d
  | Nth (n, wd) -> Civil.nth_weekday y c.month n wd
  | On_or_after (d, wd) -> Civil.weekday_on_or_after (Civil.days y c.month d) wd

(* UTC instant of [c] in year [y], [before] being the offset just before. *)
let instant y c ~std ~before =
  let local = Fu.to_float (Civil.time_of_day (change_day y c)) +. float_of_int c.at in
  local -. float_of_int (match c.clock with Wall -> before | Standard -> std | Utc -> 0)

let validate e =
  check_offset e.std;
  match e.dst with
  | None -> ()
  | Some d ->
      if d.save < -2 * max_offset || d.save > 2 * max_offset || d.save = 0 then invalid_arg "Zone: invalid saving";
      check_offset (e.std + d.save);
      List.iter (fun c ->
        if c.at < 0 || c.at >= 86400 then invalid_arg "Zone: invalid time") [d.starts; d.ends]

(* Determine the order from the instants, even for changes in the same
   month. Keep January markers only where the offset really changes. *)
let year_changes e y =
  match e.dst with
  | None -> e.std, []
  | Some d ->
      let on = e.std + d.save in
      let a = instant y d.starts ~std:e.std ~before:e.std and b = instant y d.ends ~std:e.std ~before:on in
      if a < b then e.std, [a, on; b, e.std] else on, [b, e.std; a, on]

let of_rules ~name ?(until = 2100) eras =
  if until < -4_999_999 || until > 5_000_001 then invalid_arg "Zone.of_rules: until out of range";
  let rec expand initial prev acc = function
    | [] -> of_transitions ~name ~initial (Array.of_list (List.rev acc))
    | e :: rest ->
        validate e;
        ignore (Civil.days e.from_year 1 1);
        let stop = match rest with [] -> until | next :: _ -> next.from_year in
        if stop > until || stop <= e.from_year then invalid_arg "Zone.of_rules: eras must be in increasing years";
        let rec years prev acc y =
          if y = stop then expand initial prev acc rest
          else begin
            let jan, changes = year_changes e y in
            let acc =
              if jan = prev then acc
              else (Fu.to_float (Civil.time_of_day (Civil.days y 1 1)) -. float_of_int prev, jan) :: acc
            in
            years jan (List.rev_append changes acc) (y + 1)
          end
        in
        years prev acc e.from_year
  in
  match eras with
  | [] -> invalid_arg "Zone.of_rules: no eras"
  | first :: _ ->
      validate first;
      let initial, _ = year_changes first first.from_year in
      expand initial initial [] eras

(* ---- Shipped zones ---- *)

let sun = 6
let at_ ~month day at clock = { month; day; at; clock }
let us_old = { save = 3600; starts = at_ ~month:4 (Nth (1, sun)) 7200 Wall; ends = at_ ~month:10 (Nth (-1, sun)) 7200 Wall }
let us_2007 = { save = 3600; starts = at_ ~month:3 (Nth (2, sun)) 7200 Wall; ends = at_ ~month:11 (Nth (1, sun)) 7200 Wall }
let us std = [ { from_year = 1987; std; dst = Some us_old }; { from_year = 2007; std; dst = Some us_2007 } ]
let eu = { save = 3600; starts = at_ ~month:3 (Nth (-1, sun)) 3600 Utc; ends = at_ ~month:10 (Nth (-1, sun)) 3600 Utc }
let au = { save = 3600; starts = at_ ~month:10 (Nth (1, sun)) 7200 Standard; ends = at_ ~month:4 (Nth (1, sun)) 10800 Wall }

let new_york = of_rules ~name:"America/New_York" (us (-18000))
let chicago = of_rules ~name:"America/Chicago" (us (-21600))
let london = of_rules ~name:"Europe/London" [ { from_year = 1996; std = 0; dst = Some eu } ]
let frankfurt = of_rules ~name:"Europe/Berlin" [ { from_year = 1996; std = 3600; dst = Some eu } ]
let tokyo = fixed ~name:"Asia/Tokyo" 32400
let hong_kong = fixed ~name:"Asia/Hong_Kong" 28800
let sydney = of_rules ~name:"Australia/Sydney" [ { from_year = 2008; std = 36000; dst = Some au } ]
let shipped = [ utc; new_york; chicago; london; frankfurt; tokyo; hong_kong; sydney ]
(* Keep the option wrappers with the picker data. *)
let named = List.map (fun z -> z.name, Some z) shipped

let[@zero_alloc] rec lookup s = function
  | [] -> None
  | (key, zone) :: rest -> if String.equal key s then zone else lookup s rest

let[@zero_alloc] find s = lookup s named
