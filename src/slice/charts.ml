(* Rows [0,length) live in complete 4096-slot chunks. Each has one byte
   column per chart. A byte is a valid bar or 255, mapped to the extra
   slot [bins] in tallies. A selection excludes that slot, a clear includes
   it. All three arrays in a tally have the same capacity.

   [whole] and [all] count unconditionally. [shown] ignores just its own
   selection, [kept] ignores none. They are always current, even before
   the first focus (focused = -1, no selections).
   With focus F, every other chart C has a table of (F.bins+1) rows of
   (C.bins+1) slots, ignoring the selections on F and C. Changing only F
   leaves these tables and F.shown intact. Adds extend them in place.
   Changing focus rebuilds the tables but leaves all visible counts alone.

   Outcomes are kept as their distance from the first one, [origin], which
   keeps totals small when they are all alike: think of prices near
   50,000,000. A tally's [spread] is the sum of squared distances from its own
   average. The usual shortcut, the sum of the squares less the square of the sum,
   would lose it wherever outcomes are alike but far from the first. *)

type tally = { rows : int array; total : Float.Array.t; spread : Float.Array.t }
type group = #{ rows : int; total : float#; mean : float#; error : float# }

type chart = {
  bins : int;
  mutable first : int;
  mutable last : int;
  shown : tally;
  whole : tally;
  mutable table : tally;
}

type chunk = { outcomes : Float.Array.t; columns : bytes array }

type t = {
  charts : chart array;
  mutable chunks : chunk array;
  mutable length : int;
  mutable focused : int;
  mutable origin : float#;
  kept : tally;
  all : tally;
}

let missing = 255
let bits = 12
let size = 1 lsl bits
let offset row = row land (size - 1)

let tally n = { rows = Array.make n 0; total = Float.Array.make n 0.; spread = Float.Array.make n 0. }

(* Only on growth to a wider focus. Allocate the record along with its arrays. *)
let[@zero_alloc assume] [@inline never] grow_table c n = c.table <- tally n

let zero (a : tally) n =
  for i = 0 to n - 1 do
    a.rows.(i) <- 0;
    Float.Array.set a.total i 0.;
    Float.Array.set a.spread i 0.
  done

(* Add [rows] more outcomes to place [i]. Two averages that differ widen the
   spread, by the square of the gap times rows * n / (rows + n). *)
let[@inline] add_to (a : tally) i rows total spread =
  let n = a.rows.(i) and sum = Float.Array.get a.total i in
  let total = Float_u.to_float total and spread = Float_u.to_float spread in
  let x = Float.of_int rows and y = Float.of_int n in
  let gap = (y *. total) -. (x *. sum) in
  let between = if n = 0 then 0. else gap *. gap /. (x *. y *. (x +. y)) in
  a.rows.(i) <- n + rows;
  Float.Array.set a.total i (sum +. total);
  Float.Array.set a.spread i (Float.Array.get a.spread i +. spread +. between)

let[@inline] count a i v = add_to a i 1 v #0.

let create ~bins =
  if Array.length bins = 0 then invalid_arg "Charts.create: no charts";
  let chart bins =
    if bins < 1 || bins > 255 then invalid_arg "Charts.create: need 1 to 255 bars";
    { bins; first = -1; last = -1; shown = tally (bins + 1); whole = tally bins; table = tally 0 }
  in
  { charts = Array.map chart bins; chunks = [||]; length = 0; focused = -1; origin = #0.; kept = tally 1; all = tally 1 }

let charts t = Array.length t.charts
let length t = t.length
let chart t c = if c < 0 || c >= charts t then invalid_arg "Charts: no such chart" else t.charts.(c)
let bins t ~chart:c = (chart t c).bins
let first t ~chart:c = (chart t c).first
let last t ~chart:c = (chart t c).last

let chunk t row = t.chunks.(row lsr bits)
(* Inline the boxed accessor so Luck can consume its float without allocation. *)
let[@inline always] outcome t row = Float.Array.get (chunk t row).outcomes (offset row)
let[@inline always] place t ~chart row = Bytes.get_uint8 (chunk t row).columns.(chart) (offset row)

(* Only chunk growth allocates. The directory doubles and never copies rows. *)
let[@zero_alloc assume] [@inline never] extend t id =
  let block = { outcomes = Float.Array.create size; columns = Array.init (charts t) (fun _ -> Bytes.create size) } in
  if id = Array.length t.chunks then begin
    let capacity = Int.max 1 (Int.min Sys.max_array_length (2 * id)) in
    let chunks = Array.make capacity block in
    Array.blit t.chunks 0 chunks 0 id;
    t.chunks <- chunks
  end
  else t.chunks.(id) <- block

let slot c bar = if bar = missing then c.bins else bar
let passes c bar = c.first < 0 || (bar >= c.first && bar <= c.last)

(* -1 for no failures, the chart number for one, -2 for more. *)
let failures t block i =
  let failed = ref (-1) in
  for j = 0 to charts t - 1 do
    let c = t.charts.(j) in
    if j <> t.focused && c.first >= 0 && not (passes c (Bytes.get_uint8 block.columns.(j) i)) then
      failed := if !failed = -1 then j else -2
  done;
  !failed

let record t block i ~adding =
  let failed = failures t block i in
  if failed <> -2 then begin
    let v = Float_u.of_float (Float.Array.get block.outcomes i) in
    let f = t.charts.(t.focused) in
    let x = slot f (Bytes.get_uint8 block.columns.(t.focused) i) in
    let show = adding && passes f x in
    if adding && failed = -1 then begin
      count f.shown x v;
      if show then count t.kept 0 v
    end;
    for j = 0 to charts t - 1 do
      if j <> t.focused && (failed = -1 || failed = j) then begin
        let c = t.charts.(j) in
        let y = slot c (Bytes.get_uint8 block.columns.(j) i) in
        count c.table ((x * (c.bins + 1)) + y) v;
        if show then count c.shown y v
      end
    done
  end

let add t ~outcome bars =
  if not (Float.abs outcome <= 1e100) then invalid_arg "Charts.add: outcome out of range";
  if Array.length bars <> charts t then invalid_arg "Charts.add: one bar per chart";
  for j = 0 to charts t - 1 do
    if bars.(j) < -1 || bars.(j) >= t.charts.(j).bins then invalid_arg "Charts.add: no such bar"
  done;
  if t.length = max_int || t.length lsr bits >= Sys.max_array_length then invalid_arg "Charts.add: full";
  let i = offset t.length in
  if i = 0 then extend t (t.length lsr bits);
  if t.length = 0 then t.origin <- Float_u.of_float outcome;
  let block = chunk t t.length and v = Float_u.sub (Float_u.of_float outcome) t.origin in
  Float.Array.set block.outcomes i (Float_u.to_float v);
  for j = 0 to charts t - 1 do
    let c = t.charts.(j) and bar = bars.(j) in
    Bytes.set_uint8 block.columns.(j) i (if bar < 0 then missing else bar);
    if bar >= 0 then count c.whole bar v;
    if t.focused < 0 then count c.shown (if bar < 0 then c.bins else bar) v
  done;
  count t.all 0 v;
  if t.focused < 0 then count t.kept 0 v else record t block i ~adding:true;
  t.length <- t.length + 1

let focus t ~chart:j =
  let f = chart t j in
  if t.focused <> j then begin
    for k = 0 to charts t - 1 do
      if k <> j then begin
        let c = t.charts.(k) in
        let n = (f.bins + 1) * (c.bins + 1) in
        if Array.length c.table.rows < n then grow_table c n else zero c.table n
      end
    done;
    t.focused <- j;
    for row = 0 to t.length - 1 do
      record t (chunk t row) (offset row) ~adding:false
    done
  end

let sum_rows (src : tally) (dst : tally) width first last =
  zero dst width;
  for x = first to last do
    let base = x * width in
    for y = 0 to width - 1 do
      let i = base + y in
      if src.rows.(i) > 0 then
        add_to dst y src.rows.(i) (Float_u.of_float (Float.Array.get src.total i))
          (Float_u.of_float (Float.Array.get src.spread i))
    done
  done

let move t j f first last =
  focus t ~chart:j;
  f.first <- first;
  f.last <- last;
  let lo = if first < 0 then 0 else first and hi = if last < 0 then f.bins else last in
  sum_rows f.shown t.kept 1 lo hi;
  for k = 0 to charts t - 1 do
    if k <> j then begin
      let c = t.charts.(k) in
      sum_rows c.table c.shown (c.bins + 1) lo hi
    end
  done

let select t ~chart:j ~first ~last =
  let f = chart t j in
  if first < 0 || last < first || last >= f.bins then invalid_arg "Charts.select: bad range";
  move t j f first last

let clear t ~chart:j = move t j (chart t j) (-1) (-1)

let[@inline] group origin (y : tally) i =
  let rows = y.rows.(i) and origin = Float_u.to_float origin in
  let sum = Float.Array.get y.total i and spread = Float.Array.get y.spread i and n = Float.of_int rows in
  let mean = if rows = 0 then Float.nan else sum /. n in
  let error = if rows < 2 then Float.nan else Float.sqrt (spread /. (n -. 1.) /. n) in
  #{ rows; total = Float_u.of_float ((n *. origin) +. sum); mean = Float_u.of_float (origin +. mean);
     error = Float_u.of_float error }

let check_bar t j i =
  let c = chart t j in
  if i < 0 || i >= c.bins then invalid_arg "Charts: no such bar";
  c

let bar t ~chart i = group t.origin (check_bar t chart i).shown i
let whole t ~chart i = group t.origin (check_bar t chart i).whole i
let kept t = group t.origin t.kept 0
let all t = group t.origin t.all 0
let kept_from_first t = group #0. t.kept 0
let all_from_first t = group #0. t.all 0
