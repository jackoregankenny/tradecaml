(* A round picks a slide [shift], then hunts up to [depth] charts deep. Each
   step adds the outcomes, slid along by [shift], into the bars of the charts
   not yet used, for the rows inside what it has chosen so far. It then takes
   the range with the best score. [at] is how far through the rows the current
   step has read. The arrays follow the fixed chart widths. Rows and
   shifted outcomes are read only after sync, within [0,length). A step
   uses a chart once, and [best] holds scores for [0,rounds). *)
type t = {
  charts : Charts.t;
  least : int;
  first : int array;  (* the hunt's own selections, -1 for none *)
  last : int array;
  rows : int array array;
  total : Float.Array.t array;
  mutable depth : int;
  mutable length : int;  (* rows when round 0 began *)
  mutable step : int;
  mutable at : int;
  mutable found : float#;  (* the best score so far in this round *)
  mutable best : Float.Array.t;  (* each finished round's *)
  mutable rounds : int;
}

let create ?(least = 30) charts =
  if least < 2 then invalid_arg "Luck.create: least must be at least 2";
  let each make = Array.init (Charts.charts charts) (fun chart -> make (Charts.bins charts ~chart)) in
  { charts; least; first = each (fun _ -> -1); last = each (fun _ -> -1); rows = each (fun n -> Array.make n 0);
    total = each (fun n -> Float.Array.make n 0.); depth = 0; length = 0; step = 0; at = 0; found = #0.;
    best = Float.Array.create 0; rounds = 0 }

let in_use t =
  let n = ref 0 in
  for chart = 0 to Charts.charts t.charts - 1 do
    if Charts.first t.charts ~chart >= 0 then incr n
  done;
  !n

(* Scores closer than this are the same score, added up in another order. *)
let tie = 1e-9

(* How far the average of [rows] of the [n] outcomes is from all of theirs,
   in standard errors of a sample drawn without replacement. *)
let[@inline] unusual (all : Charts.group) ~rows ~total =
  let #{ rows = n; mean; error; _ } : Charts.group = all in
  let n = Float.of_int n and rows = Float.of_int rows and error = Float_u.to_float error in
  let gap = (Float_u.to_float total /. rows) -. Float_u.to_float mean in
  if rows = n || error = 0. then #0.
  else Float_u.of_float (Float.abs gap /. (error *. Float.sqrt ((n /. rows) -. 1.)))

let clear_bars t =
  for chart = 0 to Array.length t.rows - 1 do
    let counts = t.rows.(chart) and sums = t.total.(chart) in
    for bar = 0 to Array.length counts - 1 do
      counts.(bar) <- 0;
      Float.Array.set sums bar 0.
    done
  done

let start_round t =
  for chart = 0 to Array.length t.first - 1 do t.first.(chart) <- -1 done;
  clear_bars t;
  t.step <- 0;
  t.at <- 0;
  t.found <- #0.

(* Multiples of the golden ratio fill the circle evenly. Stay away from its
   ends, where outcomes are nearly in place, and never leave them there: 1 to
   [length - 1]. There are only so many, so in a small table they repeat. *)
let shift t =
  let turn = Float.of_int (t.rounds + 1) *. 0.6180339887498949 in
  let n = Float.of_int (t.length - 1) in
  1 + Float.to_int (n *. (0.02 +. (0.96 *. (turn -. Float.floor turn))))

let rec inside t row chart =
  chart < 0
  || ((t.first.(chart) < 0
       || (let bar = Charts.place t.charts ~chart row in bar >= t.first.(chart) && bar <= t.last.(chart)))
      && inside t row (chart - 1))

(* The best range of the charts not yet used, chosen if it beats what we have. *)
let[@zero_alloc] choose t =
  let all = Charts.all_from_first t.charts in
  let pick = ref (-1) and lo = ref 0 and hi = ref 0 in
  for chart = 0 to Array.length t.rows - 1 do
    let counts = t.rows.(chart) in
    if t.first.(chart) < 0 then
      for first = 0 to Array.length counts - 1 do
        let rows = ref 0 and total = ref 0. in
        for last = first to Array.length counts - 1 do
          rows := !rows + counts.(last);
          total := !total +. Float.Array.get t.total.(chart) last;
          if !rows >= t.least then begin
            let score = Float_u.to_float (unusual all ~rows:!rows ~total:(Float_u.of_float !total)) in
            if score > Float_u.to_float t.found +. tie then begin
              t.found <- Float_u.of_float score;
              pick := chart;
              lo := first;
              hi := last
            end
          end
        done
      done
  done;
  if !pick >= 0 then begin
    t.first.(!pick) <- !lo;
    t.last.(!pick) <- !hi
  end;
  !pick >= 0

let end_round t =
  if t.rounds = Float.Array.length t.best then begin
    let room = Sys.max_floatarray_length - t.rounds in
    let n = t.rounds + Int.min room (Int.max 256 t.rounds) in
    t.best <- Grow.floats_keep t.best t.rounds n
  end;
  Float.Array.set t.best t.rounds (Float_u.to_float t.found);
  t.rounds <- t.rounds + 1;
  start_round t

let sync t =
  let depth = in_use t and length = Charts.length t.charts in
  if depth <> t.depth || length <> t.length then begin
    t.depth <- depth;
    t.length <- length;
    t.rounds <- 0;
    start_round t
  end

let run t ~rows =
  sync t;
  if t.depth > 0 && t.length > 0 then begin
    let left = ref rows in
    while !left > 0 && t.rounds < Sys.max_floatarray_length do
      let slide = shift t and take = Int.min (t.length - t.at) !left in
      let stop = t.at + take in
      (* Subtract before adding so neither index can overflow a browser int. *)
      let wrap = t.length - slide in
      for row = t.at to stop - 1 do
        if t.step = 0 || inside t row (Array.length t.first - 1) then begin
          let source = if row >= wrap then row - wrap else row + slide in
          let v = Charts.outcome t.charts source in
          for chart = 0 to Array.length t.rows - 1 do
            if t.first.(chart) < 0 then begin
              let bar = Charts.place t.charts ~chart row in
              if bar <> Charts.missing then begin
                let counts = t.rows.(chart) and sums = t.total.(chart) in
                counts.(bar) <- counts.(bar) + 1;
                Float.Array.set sums bar (Float.Array.get sums bar +. v)
              end
            end
          done
        end
      done;
      left := !left - take;
      t.at <- stop;
      if stop = t.length then
        if choose t && t.step + 1 < t.depth then begin
          t.step <- t.step + 1;
          t.at <- 0;
          clear_bars t
        end
        else end_round t
    done
  end

let rounds t = sync t; t.rounds
let found t round = Float.Array.get t.best round

let score t =
  let #{ rows; total; _ } : Charts.group = Charts.kept_from_first t.charts in
  if in_use t = 0 || rows < t.least then Float_u.of_float Float.nan
  else unusual (Charts.all_from_first t.charts) ~rows ~total

let chance t =
  sync t;
  let score = Float_u.to_float (score t) in
  if t.rounds = 0 || Float.is_nan score then Float_u.of_float Float.nan
  else begin
    let as_good = ref 0 in
    for round = 0 to t.rounds - 1 do
      if Float.Array.get t.best round >= score -. tie then incr as_good
    done;
    Float_u.of_float ((1. +. Float.of_int !as_good) /. (1. +. Float.of_int t.rounds))
  end
