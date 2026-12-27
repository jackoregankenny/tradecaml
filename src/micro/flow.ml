open Pure

(* One forward merge of bucket starts and trades. [seen] is the first
   unconsumed trade. [row] is the last bucket reached, -1 before the
   first. Rows through [row] are initialised in all output columns.
   Trailing empties inherit its CVD at read time, so a live print never
   has to rewrite a whole suffix of empty buckets. *)
module Trades = Md.Trades

type buckets = Fixed of { start : float; step : float } | Starts of Column.t

type t = {
  buckets : buckets;
  anchor : float;
  buy : Column.t;
  sell : Column.t;
  inferred : Column.t;
  cvd : Column.t;
  mutable len : int;
  mutable seen : int;
  mutable origin : int;
  mutable row : int;
  mutable up : bool;
}

let create ?anchor buckets =
  (match buckets with
   | Fixed { start; step } ->
     if not Float.(is_finite start && is_finite step && step > 0.) then invalid_arg "Flow: invalid grid"
   | Starts _ -> ());
  (match anchor with
   | Some a when not (Float.is_finite a) -> invalid_arg "Flow: non-finite anchor"
   | _ -> ());
  { buckets; anchor = (match anchor with Some a -> a | None -> Float.neg_infinity);
    buy = Column.create (); sell = Column.create (); inferred = Column.create (); cvd = Column.create ();
    len = 0; seen = 0; origin = 0; row = -1; up = true }

let[@inline] start t i =
  match t.buckets with
  | Fixed { start; step } -> start +. (float_of_int i *. step)
  | Starts times -> Column.get times i

let[@zero_alloc] length t = t.len
let[@inline] check t i = if i < 0 || i >= t.len then invalid_arg "Flow: index out of bounds"
let[@inline] time t i = check t i; start t i
let[@inline] read t c i = check t i; if i > t.row then 0. else Column.get c i
let[@inline] buy t i = read t t.buy i
let[@inline] sell t i = read t t.sell i
let[@inline] inferred t i = read t t.inferred i
let[@inline] delta t i = buy t i -. sell t i
let[@inline] cumulative t = if t.row < 0 then 0. else Column.get t.cvd t.row
let[@inline] cvd t i = check t i; if i > t.row then cumulative t else Column.get t.cvd i

let[@zero_alloc] advance t =
  let i = t.row + 1 in
  Column.set t.buy i 0.;
  Column.set t.sell i 0.;
  Column.set t.inferred i 0.;
  Column.set t.cvd i (cumulative t);
  t.row <- i

let[@zero_alloc] add t tape i =
  let time = Trades.time tape i and size = Trades.size tape i in
  if i > 0 then begin
    let price = Trades.price tape i and prev = Trades.price tape (i - 1) in
    if Float.(price > prev) then t.up <- true else if Float.(price < prev) then t.up <- false
  end;
  while t.row + 1 < t.len && Float.(start t (t.row + 1) <= time) do advance t done;
  let row = t.row in
  if row >= 0 then begin
    let buy = match Trades.side tape i with
      | Buy -> true
      | Sell -> false
      | Unknown ->
        Column.set t.inferred row (Column.get t.inferred row +. size);
        t.up
    in
    let side = if buy then t.buy else t.sell in
    Column.set side row (Column.get side row +. size);
    if Float.(time >= t.anchor) then Column.set t.cvd row (cumulative t +. (if buy then size else -.size))
  end

(* Validate the new boundaries before writing anything, including the
   exclusive right edge on a fixed grid. Even a positive step can round
   away at a large epoch. *)
let[@zero_alloc] check_grid t from length =
  let last = match t.buckets with Fixed _ -> length | Starts _ -> length - 1 in
  for i = from to last do
    let x = start t i in
    if not (Float.is_finite x && (i = 0 || Float.(x > start t (i - 1)))) then invalid_arg "Flow: invalid bucket starts"
  done

let[@zero_alloc] compute t tape ~length ~reset =
  if length < 0 then invalid_arg "Flow: negative length";
  let reset = reset || Trades.origin tape <> t.origin || length < t.len in
  check_grid t (if reset then 0 else t.len) length;
  (* A newly supplied bar may split the previously open last bar. *)
  let reset = reset || (match t.buckets with
    | Fixed _ -> false
    | Starts _ -> length > t.len && t.seen > 0 && Float.(start t t.len <= Trades.time tape (t.seen - 1)))
  in
  let from = if reset then 0 else t.seen in
  let stop = match t.buckets with Fixed _ -> start t length | Starts _ -> Float.infinity in
  let limit = ref from in
  let n = if length = 0 then 0 else Trades.length tape in
  if n > 0 && not (Float.is_finite (Trades.time tape (n - 1))) then invalid_arg "Flow: non-finite time";
  while !limit < n && Float.(Trades.time tape !limit < stop) do
    let i = !limit in
    let size = Trades.size tape i in
    if not (Float.is_finite (Trades.time tape i) && Float.is_finite (Trades.price tape i)
            && Float.(size >= 0. && is_finite size)) then invalid_arg "Flow: invalid trade";
    incr limit
  done;
  if reset then begin t.row <- -1; t.up <- true end;
  if length > t.len then begin
    Column.reserve t.buy length; Column.reserve t.sell length;
    Column.reserve t.inferred length; Column.reserve t.cvd length
  end;
  t.len <- length;
  for i = from to !limit - 1 do add t tape i done;
  t.origin <- Trades.origin tape;
  t.seen <- !limit

let[@zero_alloc] update t tape ~length = compute t tape ~length ~reset:false
let[@zero_alloc] rebuild t tape ~length = compute t tape ~length ~reset:true
