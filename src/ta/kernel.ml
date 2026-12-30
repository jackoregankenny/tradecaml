open Pure

(* Rolling-window and smoothing kernels over float columns.

   Each fills dst for [from, n). Window kernels warm-start at the first
   defined bar they're asked for with one O(p) pass, then slide in O(1).
   Recursive kernels (ema, rma, cumsum) read dst.(from - 1). Helpers that
   return a float and might not be inlined return float#, so nothing is
   boxed. *)

(* Callers reserve [0,n). A window ends no earlier than first+p-1,
   so even its oldest read is >= first. Recursive reads at i-1 only
   follow the seed. Cap the seed before adding, even for first=max_int. *)
let[@inline] check_range from n =
  if from < 0 || from > n then invalid_arg "Kernel: invalid range"

let[@inline] start first offset n =
  if first < 0 || offset < 0 then invalid_arg "Kernel: negative first or lag";
  if first >= n - offset then n else first + offset

let[@inline] seed first p n =
  if p < 1 then invalid_arg "Kernel: non-positive period";
  start first (p - 1) n

let[@inline] get a i = Column.get a i
let[@inline] set a i v = Column.set a i v

(* The long loops work a stretch at a time: bars [i, stop) for which every
   column stays in the chunk it is in at i. Bar j of a stretch is then at
   j + [shift] in that chunk, and j + shift is in range because j < stop. *)
let[@inline] shift c i = Column.offset c (i + Column.origin c) - i
let[@inline] chunk c i = Column.chunk c (i + Column.origin c)
let[@inline] stretch c i n =
  let left = Column.chunk_size c - Column.offset c (i + Column.origin c) in
  if left < n - i then i + left else n
let[@inline] at a i = Float.Array.unsafe_get a i
let[@inline] put a i v = Float.Array.unsafe_set a i v

let[@zero_alloc] window_sum src j p : float# =
  let s = ref 0. in
  for m = j - p + 1 to j do
    s := !s +. get src m
  done;
  Float_u.of_float !s

(* nan up to the first defined bar; returns where real values start. *)
let[@zero_alloc] blank dst ~start ~from ~n =
  check_range from n;
  for i = from to Int.min n start - 1 do set dst i nan done;
  Int.max from start

(* Keep sums and the sliding mean near zero: subtract one price before
   accumulating. This also keeps error in the plain sum from feeding the
   weighted sum on every slide. *)
let[@zero_alloc] centered_sum src j p (base : float#) : float# =
  let s = ref 0. in
  for m = j - p + 1 to j do
    s := !s +. (get src m -. Float_u.to_float base)
  done;
  Float_u.of_float !s

(* A NaN poisons a sliding sum even after it leaves the window.
   After writing a missing result at i-1, skip to the next complete
   window. Search forward once, including any overlapping gaps. *)
let[@zero_alloc] recover src dst p i n =
  let j = ref (i - p + 1) and good = ref 0 in
  while !j < n && !good < p do
    if Float.is_nan (get src !j) then good := 0 else incr good;
    incr j
  done;
  let stop = if !good = p then !j - 1 else n in
  for k = i to stop - 1 do set dst k nan done;
  stop

(* A one-point average is a copy. Subtracting the previous price first
   could erase small prices after a large one, or carry a NaN forward. *)
let[@zero_alloc] copy src dst i0 n =
  for i = i0 to n - 1 do set dst i (get src i) done

let[@zero_alloc] sma ~src ~dst ~first ~p ~from ~n =
  let fp = float_of_int p in
  let i0 = blank dst ~start:(seed first p n) ~from ~n in
  if p = 1 then copy src dst i0 n
  else begin
    let next = ref i0 in
    while !next < n do
      let i0 = !next in
      let base = get src i0 in
      let sum = ref (Float_u.to_float (centered_sum src i0 p (Float_u.of_float base))) in
      set dst i0 (base +. (!sum /. fp));
      next := i0 + 1;
      while !next < n && not (Float.is_nan !sum) do
        let i = !next in
        let stop = stretch dst i (stretch src i (stretch src (i - p) (n - p) + p)) in
        let a = chunk src i and b = chunk src (i - p) and d = chunk dst i in
        let sa = shift src i and sb = shift src (i - p) - p and sd = shift dst i in
        while !next < stop && not (Float.is_nan !sum) do
          let i = !next in
          sum := !sum +. (at a (i + sa) -. at b (i + sb));
          put d (i + sd) (base +. (!sum /. fp));
          next := i + 1
        done
      done;
      if !next < n then next := recover src dst p !next n
    done
  end

let[@inline always] smooth ~alpha ~src ~dst ~first ~p ~from ~n =
  let seed = seed first p n in
  let i0 = blank dst ~start:seed ~from ~n in
  if p = 1 then copy src dst i0 n
  else if i0 < n then begin
    if i0 = seed then set dst i0 (Float_u.to_float (window_sum src i0 p) /. float_of_int p);
    let next = ref (if i0 = seed then i0 + 1 else i0) in
    (* Past the seed, so there is a value before [next]. *)
    let last = ref (get dst (!next - 1)) and keep = 1. -. alpha in
    while !next < n do
      let i = !next in
      let stop = stretch dst i (stretch src i n) in
      let a = chunk src i and d = chunk dst i and sa = shift src i and sd = shift dst i in
      for i = i to stop - 1 do
        let v = (alpha *. at a (i + sa)) +. (keep *. !last) in
        put d (i + sd) v;
        last := v
      done;
      next := stop
    done
  end

let[@zero_alloc] ema ~src ~dst ~first ~p ~from ~n =
  smooth ~alpha:(2. /. (float_of_int p +. 1.)) ~src ~dst ~first ~p ~from ~n

let[@zero_alloc] rma ~src ~dst ~first ~p ~from ~n =
  smooth ~alpha:(1. /. float_of_int p) ~src ~dst ~first ~p ~from ~n

(* Weighted sum W and plain sum S of the window; sliding drops every
   weight by one (W - S) and adds the new value at weight p. *)
let[@zero_alloc] wma ~src ~dst ~first ~p ~from ~n =
  let fp = float_of_int p in
  let denom = fp *. (fp +. 1.) /. 2. in
  let i0 = blank dst ~start:(seed first p n) ~from ~n in
  if p = 1 then copy src dst i0 n
  else begin
    let next = ref i0 in
    while !next < n do
      let i0 = !next in
      let base = get src i0 in
      let s = ref 0. and w = ref 0. in
      for m = i0 - p + 1 to i0 do
        let x = get src m -. base in
        s := !s +. x;
        w := !w +. (float_of_int (m - i0 + p) *. x)
      done;
      set dst i0 (base +. (!w /. denom));
      next := i0 + 1;
      while !next < n && not (Float.is_nan !w) do
        let i = !next in
        let x = get src i -. base in
        w := !w -. !s +. (fp *. x);
        s := !s +. x -. (get src (i - p) -. base);
        set dst i (base +. (!w /. denom));
        incr next
      done;
      if !next < n then next := recover src dst p !next n
    done
  end

(* Sliding Welford: mean and sum of squared deviations M2, updated when
   x_in replaces x_out. Steadier than sum-of-squares on large prices. *)
let[@zero_alloc] stdev ~src ~dst ~first ~p ~from ~n =
  let fp = float_of_int p in
  let i0 = blank dst ~start:(seed first p n) ~from ~n in
  if p = 1 then for i = i0 to n - 1 do set dst i (if Float.is_nan (get src i) then nan else 0.) done
  else begin
    let next = ref i0 in
    while !next < n do
      let i0 = !next in
      let base = get src i0 in
      let sum = Float_u.to_float (centered_sum src i0 p (Float_u.of_float base)) in
      let mean = ref (sum /. fp) and m2 = ref 0. in
      for m = i0 - p + 1 to i0 do
        let d = get src m -. base -. !mean in
        m2 := !m2 +. (d *. d)
      done;
      set dst i0 (sqrt (!m2 /. fp));
      next := i0 + 1;
      while !next < n && not (Float.is_nan !m2) do
        let i = !next in
        let stop = stretch dst i (stretch src i (stretch src (i - p) (n - p) + p)) in
        let a = chunk src i and b = chunk src (i - p) and d = chunk dst i in
        let sa = shift src i and sb = shift src (i - p) - p and sd = shift dst i in
        while !next < stop && not (Float.is_nan !m2) do
          let i = !next in
          let x_in = at a (i + sa) -. base and x_out = at b (i + sb) -. base in
          let old = !mean in
          let now = old +. ((x_in -. x_out) /. fp) in
          mean := now;
          (* Rounding can take it below zero. NaN stays. *)
          let m = !m2 +. ((x_in -. x_out) *. (x_in -. now +. x_out -. old)) in
          let m = if Float.(m > 0.) || Float.is_nan m then m else 0. in
          m2 := m;
          put d (i + sd) (sqrt (m /. fp));
          next := i + 1
        done
      done;
      if !next < n then next := recover src dst p !next n
    done
  end

(* Track the extreme's index; rescan the window only when it falls out. *)
let[@inline] better ~max a b = Float.is_nan a || if max then Float.(a >= b) else Float.(a <= b)

(* Index of the window's extreme ending at [i], latest on ties. *)
let[@zero_alloc] scan ~max src i p =
  let at = ref (i - p + 1) in
  for m = i - p + 2 to i do
    if better ~max (get src m) (get src !at) then at := m
  done;
  !at

let[@zero_alloc] extreme ~max ~src ~dst ~first ~p ~from ~n =
  let i0 = blank dst ~start:(seed first p n) ~from ~n in
  if i0 < n then begin
    let at = ref (scan ~max src i0 p) in
    set dst i0 (get src !at);
    for i = i0 + 1 to n - 1 do
      if better ~max (get src i) (get src !at) then at := i
      else if !at <= i - p then at := scan ~max src i p;
      set dst i (get src !at)
    done
  end

let[@zero_alloc] highest ~src ~dst ~first ~p ~from ~n = extreme ~max:true ~src ~dst ~first ~p ~from ~n
let[@zero_alloc] lowest ~src ~dst ~first ~p ~from ~n = extreme ~max:false ~src ~dst ~first ~p ~from ~n

let[@zero_alloc] change ~src ~dst ~first ~lag ~from ~n =
  let i0 = blank dst ~start:(start first lag n) ~from ~n in
  for i = i0 to n - 1 do
    set dst i (get src i -. get src (i - lag))
  done

let[@zero_alloc] true_range ~high ~low ~close ~dst ~from ~n =
  check_range from n;
  for i = from to n - 1 do
    let h = get high i and l = get low i in
    if i = 0 then set dst i (h -. l)
    else begin
      let c = get close (i - 1) in
      set dst i (Float.max h c -. Float.min l c)
    end
  done

let[@zero_alloc] cumsum ~src ~dst ~first ~from ~n =
  let i0 = blank dst ~start:(start first 0 n) ~from ~n in
  for i = i0 to n - 1 do
    let x = get src i in
    let x = if Float.is_nan x then 0. else x in
    set dst i (if i = first then x else get dst (i - 1) +. x)
  done
