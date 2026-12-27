open Pure

(* A window contains up to p consecutive valid observations, each a
   triple (gap, return, range term). The first two need sample variances,
   the last only a mean. An invalid observation breaks the run. The scan
   starts at most p-1 observations before the first requested output,
   so every source access lies in [first,n), including yesterday's close. *)

type estimator = Close | Parkinson | Garman_klass | Yang_zhang

let[@inline] valid x = Float.(x > 0. && is_finite x)

(* Avoid overflow and underflow even for two finite positive prices. *)
let[@inline] log_ratio x y =
  let r = x /. y in
  if Float.(r >= min_float && is_finite r) then log r else log x -. log y

let log_two = log 2.

let[@inline always] observation kind open_ high low close i =
  match kind with
  | Close ->
    let c = Column.get close i and prev = Column.get close (i - 1) in
    if valid c && valid prev then #(#0., Float_u.of_float (log_ratio c prev), #0.)
    else #(#0., #0., Float_u.of_float nan)
  | Parkinson ->
    let h = Column.get high i and l = Column.get low i in
    if valid h && valid l && Float.(h >= l) then begin
      let r = log_ratio h l in
      #(#0., #0., Float_u.of_float (r *. r /. (4. *. log_two)))
    end else #(#0., #0., Float_u.of_float nan)
  | Garman_klass | Yang_zhang ->
    let o = Column.get open_ i and h = Column.get high i and l = Column.get low i and c = Column.get close i in
    let prev = match kind with Yang_zhang -> Column.get close (i - 1) | _ -> o in
    if valid l && valid h && Float.(l <= o && o <= h && l <= c && c <= h) && valid prev then begin
      let d = log_ratio c o in
      match kind with
      | Yang_zhang ->
        let rs = log_ratio h o *. log_ratio h c +. log_ratio l o *. log_ratio l c in
        #(Float_u.of_float (log_ratio o prev), Float_u.of_float d, Float_u.of_float rs)
      | _ ->
        let r = log_ratio h l in
        #(#0., #0., Float_u.of_float (0.5 *. r *. r -. (2. *. log_two -. 1.) *. d *. d))
    end else #(#0., #0., Float_u.of_float nan)

(* Welford's update, replacing the outgoing value once the window fills. *)
let[@inline always] update full size mean m2 incoming outgoing =
  let x = Float_u.to_float incoming and y = Float_u.to_float outgoing in
  let delta = if full then x -. y else x -. mean in
  let next = mean +. delta /. size in
  let change = if full then (x -. next) +. (y -. mean) else x -. next in
  #(Float_u.of_float next, Float_u.of_float (Float.max 0. (m2 +. delta *. change)))

let[@inline always] run kind ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year ~from ~n =
  let annual = Float_u.to_float periods_per_year in
  if p < 1 || first < 0 || from < 0 || n < from || not (valid annual) then invalid_arg "Realised: invalid parameters";
  if dst == open_ || dst == high || dst == low || dst == close then invalid_arg "Realised: aliased destination";
  let previous = match kind with Close | Yang_zhang -> true | _ -> false in
  let start = if first >= n || (previous && p = 1) then n else if previous then first + 1 else first in
  for i = from to Int.min n start - 1 do Column.set dst i nan done;
  let fp = float_of_int p in
  let k = 0.34 /. (1.34 +. (fp +. 1.) /. (fp -. 1.)) in
  let filled = ref 0 and flat = ref 0 and sum = ref 0. in
  let gap = ref 0. and gap_m2 = ref 0. and day = ref 0. and day_m2 = ref 0. in
  for i = Int.max start (from - (p - 1)) to n - 1 do
    let #(g, d, r) = observation kind open_ high low close i in
    let range = Float_u.to_float r in
    if Float.is_nan range then begin
      filled := 0; flat := 0;
      gap := 0.; gap_m2 := 0.; day := 0.; day_m2 := 0.; sum := 0.
    end else begin
      let full = !filled = p in
      let #(g0, d0, r0) = if full then observation kind open_ high low close (i - p) else #(#0., #0., #0.) in
      if not full then incr filled;
      let size = float_of_int !filled in
      let #(mg, vg) = update full size !gap !gap_m2 g g0 in
      let #(md, vd) = update full size !day !day_m2 d d0 in
      gap := Float_u.to_float mg; gap_m2 := Float_u.to_float vg;
      day := Float_u.to_float md; day_m2 := Float_u.to_float vd;
      sum := (!sum -. Float_u.to_float r0) +. range;
      (* Once all moves have rolled off, discard any rounding residue. *)
      if Float.(range = 0. && Float_u.to_float d = 0. && Float_u.to_float g = 0.) then flat := Int.min p (!flat + 1)
      else flat := 0;
      if !flat = p then begin
        gap := 0.; gap_m2 := 0.; day := 0.; day_m2 := 0.; sum := 0.
      end
    end;
    if i >= from then begin
      let v =
        if !filled < p then nan
        else match kind with
          | Close -> !day_m2 /. (fp -. 1.)
          | Parkinson | Garman_klass -> !sum /. fp
          | Yang_zhang -> (!gap_m2 +. k *. !day_m2) /. (fp -. 1.) +. (1. -. k) *. !sum /. fp
      in
      Column.set dst i (sqrt (annual *. Float.max 0. v))
    end
  done

let[@zero_alloc] close_to_close ~src ~dst ~first ~p ~periods_per_year ~from ~n =
  run Close ~open_:src ~high:src ~low:src ~close:src ~dst ~first ~p ~periods_per_year ~from ~n

let[@zero_alloc] parkinson ~high ~low ~dst ~first ~p ~periods_per_year ~from ~n =
  run Parkinson ~open_:high ~high ~low ~close:low ~dst ~first ~p ~periods_per_year ~from ~n

let[@zero_alloc] garman_klass ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year ~from ~n =
  run Garman_klass ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year ~from ~n

let[@zero_alloc] yang_zhang ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year ~from ~n =
  run Yang_zhang ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year ~from ~n
