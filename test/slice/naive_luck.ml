(* What [Luck] should answer, worked out the long way. A round moves every
   outcome by hand, then tries each range of each chart by going back to the
   rows. Nothing is kept between ranges, passes or rounds. *)

module Charts = Naive_charts

let tie = 1e-9

(* The distance between two averages, in standard errors of a sample of
   [rows] from all [n], drawn without replacement. *)
let unusual m ~rows ~total =
  let #{ rows = n; mean; error; _ } : Charts.group = Charts.all m in
  let mean = Float_u.to_float mean and error = Float_u.to_float error in
  let sample = 1. -. (float rows /. float n) in
  if rows = n || error = 0. then 0.
  else abs_float ((total /. float rows) -. mean) /. (error *. sqrt (float n /. float rows *. sample))

let slide m ~round =
  let turn = float (round + 1) *. 0.6180339887498949 in
  1 + truncate (float (Charts.length m - 1) *. (0.02 +. (0.96 *. (turn -. floor turn))))

(* The best score of a round, and how many times it read the table. *)
let hunt m ~least ~depth ~round =
  let n = Charts.length m in
  let by = slide m ~round in
  assert (n = 1 || (by >= 1 && by < n));
  let moved = Array.init n (fun row -> Charts.outcome m ((row + by) mod n)) in
  let rec go chosen best passes =
    let candidates = ref [] in
    for chart = 0 to Charts.charts m - 1 do
      if not (List.exists (fun (c, _, _) -> c = chart) chosen) then
        for first = 0 to Charts.bins m ~chart - 1 do
          for last = first to Charts.bins m ~chart - 1 do
            candidates := (chart, first, last) :: !candidates
          done
        done
    done;
    let inside row (chart, first, last) =
      let bar = Charts.place m ~chart row in
      bar <> Charts.missing && bar >= first && bar <= last
    in
    let left = List.filter (fun row -> List.for_all (inside row) chosen) (List.init n Fun.id) in
    let score range =
      let rows = List.filter (fun row -> inside row range) left in
      let total = List.fold_left (fun sum row -> sum +. moved.(row)) 0. rows in
      if List.length rows < least then neg_infinity else unusual m ~rows:(List.length rows) ~total
    in
    let better (best, pick) range =
      let s = score range in
      if s > best +. tie then s, Some range else best, pick
    in
    match List.fold_left better (best, None) (List.rev !candidates) with
    | best, Some range when passes + 1 < depth -> go (range :: chosen) best (passes + 1)
    | best, _ -> best, passes + 1
  in
  go [] 0. 0

(* Follows [Luck.run] by adding up the rows it was given. *)
type t = {
  charts : Charts.t;
  least : int;
  mutable depth : int;
  mutable length : int;
  mutable rows : int;  (* given since the last reset *)
  mutable used : int;  (* by finished rounds *)
  mutable found : float list;  (* newest first *)
  mutable next : (float * int) option;
}

let create ?(least = 30) charts =
  { charts; least; depth = 0; length = 0; rows = 0; used = 0; found = []; next = None }

let sync t =
  let depth = ref 0 in
  for chart = 0 to Charts.charts t.charts - 1 do
    if Charts.first t.charts ~chart >= 0 then incr depth
  done;
  let length = Charts.length t.charts in
  if !depth <> t.depth || length <> t.length then begin
    t.depth <- !depth;
    t.length <- length;
    t.rows <- 0;
    t.used <- 0;
    t.found <- [];
    t.next <- None
  end

let rounds t = sync t; List.length t.found

let rec finish t =
  let best, passes =
    match t.next with
    | Some next -> next
    | None ->
      let next = hunt t.charts ~least:t.least ~depth:t.depth ~round:(List.length t.found) in
      t.next <- Some next;
      next
  in
  if t.used + (passes * t.length) <= t.rows then begin
    t.used <- t.used + (passes * t.length);
    t.found <- best :: t.found;
    t.next <- None;
    finish t
  end

let run t ~rows =
  sync t;
  if t.depth > 0 && t.length > 0 then begin
    t.rows <- t.rows + rows;
    finish t
  end

let latest t = List.hd t.found

let score t =
  sync t;
  let #{ rows; total; _ } : Charts.group = Charts.kept t.charts in
  if t.depth = 0 || rows < t.least then nan else unusual t.charts ~rows ~total:(Float_u.to_float total)

let chance t =
  let score = score t in
  if t.found = [] || Float.is_nan score then nan
  else
    let as_good = List.filter (fun found -> found >= score -. tie) t.found in
    float (1 + List.length as_good) /. float (1 + List.length t.found)
