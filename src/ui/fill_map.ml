(* One row per closed event in [history]. [times] is nondecreasing.
   For i < fixed, [future] holds the mid as of times[i] + horizon.
   At equality with the latest time we still read the live mid: another
   event at that same time can change it. All columns have room for n. *)
module H = Hindsight

type mode = Outcome | Wait
type t = {
  history : H.t;
  times : Column.t;
  future : Column.t;
  mutable bids : int array;
  mutable asks : int array;
  mutable n : int;
  mutable fixed : int;
  mutable horizon : float;
  mutable ats : int array;
  mutable sells : int array;
}

let check_horizon h =
  if not (Float.is_finite h && h >= 0.) then invalid_arg "Fill_map: invalid horizon"

let create ~horizon history =
  check_horizon horizon;
  if H.length history <> 0 then invalid_arg "Fill_map: expected an empty history";
  { history; times = Column.create (); future = Column.create (); bids = [||]; asks = [||];
    n = 0; fixed = 0; horizon; ats = [||]; sells = [||] }

let[@inline] check t =
  if t.n <> H.length t.history then invalid_arg "Fill_map: missing events"

let length t = t.n
let horizon t = t.horizon
let[@inline] event t i =
  if i < 0 || i >= t.n then invalid_arg "Fill_map: invalid event";
  i

let time t i = Column.get t.times (event t i)
let bid t i = t.bids.(event t i)
let ask t i = t.asks.(event t i)

let[@inline] quote t i =
  let b = t.bids.(i) and a = t.asks.(i) in
  if b = min_int || a = max_int then nan else (float b +. float a) *. 0.5

let mid t i = quote t (event t i)

let[@zero_alloc] advance t i =
  let now = Column.get t.times i in
  while t.fixed < i && Column.get t.times t.fixed +. t.horizon < now do
    Column.set t.future t.fixed (quote t (i - 1));
    t.fixed <- t.fixed + 1
  done

let[@zero_alloc] append t ~time ~bid ~ask =
  let i = t.n in
  if H.length t.history <> i + 1 || bid >= ask || not (Float.is_finite time)
     || (i > 0 && time < Column.get t.times (i - 1)) then invalid_arg "Fill_map.append";
  if i = Array.length t.bids then begin
    let size = Grow.next ~have:i ~need:(i + 1) in
    let bids = Grow.ints_keep t.bids size ~fill:0 and asks = Grow.ints_keep t.asks size ~fill:0 in
    t.bids <- bids;
    t.asks <- asks
  end;
  Column.reserve t.times (i + 1);
  Column.reserve t.future (i + 1);
  Column.set t.times i time;
  t.bids.(i) <- bid;
  t.asks.(i) <- ask;
  t.n <- i + 1;
  advance t i

let[@zero_alloc] set_horizon t h =
  check t;
  check_horizon h;
  if h <> t.horizon then begin
    t.horizon <- h;
    t.fixed <- 0;
    for i = 0 to t.n - 1 do advance t i done
  end

let[@inline] future t i =
  if i < t.fixed then Column.get t.future i
  else if Column.get t.times i +. t.horizon = Column.get t.times (t.n - 1) then quote t (t.n - 1)
  else nan

let[@inline] move t side price fill =
  let m = future t fill in
  match side with H.Buy -> m -. float price | Sell -> float price -. m

let[@zero_alloc] lookup t seconds =
  let time = Float_u.to_float seconds in
  if not (Float.is_finite time) then invalid_arg "Fill_map.at";
  let lo = ref 0 and hi = ref t.n in
  while !lo < !hi do
    let i = (!lo + !hi) lsr 1 in
    if Column.get t.times i <= time then lo := i + 1 else hi := i
  done;
  !lo - 1

let[@zero_alloc] at t time = lookup t (Float_u.of_float time)

(* Exact floor of (bid + ask) / 2 even across the sign bit. *)
let[@inline] side_at t i price =
  let b = t.bids.(i) and a = t.asks.(i) in
  if price <= (b land a) + ((b lxor a) asr 1) then H.Buy else H.Sell

type result = Never | Marketable | Filled of { time : float; wait : float; markout : float }
type order = { side : H.side; price : int; placed : float; result : result }

let probe t ?side ~time:placed ~price () =
  check t;
  let i = at t placed in
  if i < 0 || placed > time t (t.n - 1) || price = min_int || price = max_int then invalid_arg "Fill_map.probe";
  let side = match side with
    | Some s -> s
    | None ->
        if Float.is_nan (quote t i) then invalid_arg "Fill_map.probe: no mid";
        side_at t i price
  in
  let f = H.fill t.history ~at:i ~side ~price in
  let result =
    if f = H.never then Never
    else if f = H.marketable then Marketable
    else Filled { time = time t f; wait = time t f -. placed; markout = move t side price f }
  in
  { side; price; placed; result }

let blank = -128
let pending = -127

let[@inline] code t mode side price placed f =
  if f = H.never || f = H.marketable then blank
  else match mode with
    | Outcome ->
        let x = move t side price f in
        if Float.is_nan x then pending
        else int_of_float (Float.max (-126.) (Float.min 126. (2. *. x)))
    | Wait -> int_of_float (Float.min 36000. ((Column.get t.times f -. placed) *. 10.))

let[@inline] validate start stop =
  if not (Float.is_finite start && Float.is_finite stop && start < stop && Float.is_finite (stop -. start))
  then invalid_arg "Fill_map: invalid time range"

let[@zero_alloc] raster t ~mode ~start ~stop ~low ~columns ~rows ~dst =
  check t;
  validate start stop;
  if low = min_int || rows < 1 || low > max_int - rows || columns < 1 || columns > Array.length dst / rows
  then invalid_arg "Fill_map.raster";
  let cells = columns * rows in
  if t.n = 0 then
    for i = 0 to cells - 1 do dst.(i) <- blank done
  else begin
    if Array.length t.ats <> columns then t.ats <- Grow.ints columns;
    if Array.length t.sells < cells then t.sells <- Grow.ints cells;
    let step = (stop -. start) /. float columns in
    for x = 0 to columns - 1 do
      t.ats.(x) <- Int.max 0 (lookup t (Float_u.of_float (start +. (float x +. 0.5) *. step)))
    done;
    H.raster t.history ~side:Buy ~ats:t.ats ~low ~height:rows ~dst;
    H.raster t.history ~side:Sell ~ats:t.ats ~low ~height:rows ~dst:t.sells;
    for x = 0 to columns - 1 do
      let i = t.ats.(x) and placed = start +. (float x +. 0.5) *. step in
      let valid = placed >= Column.get t.times 0 && placed <= Column.get t.times (t.n - 1)
                  && t.bids.(i) <> min_int && t.asks.(i) <> max_int in
      for y = 0 to rows - 1 do
        let k = y * columns + x and price = low + y in
        dst.(k) <- (if not valid then blank else
          let side = side_at t i price in
          let f = match side with Buy -> dst.(k) | Sell -> t.sells.(k) in
          code t mode side price placed f)
      done
    done
  end

type stats = {
  mutable total : float;
  mutable filled : float;
  mutable waits : float;
  mutable marked : float;
  mutable moves : float;
}

let stats () = { total = 0.; filled = 0.; waits = 0.; marked = 0.; moves = 0. }
let share s = s.filled /. s.total
let mean_wait s = s.waits /. s.filled
let mean_markout s = s.moves /. s.marked

(* For a fixed passive price the first fill is nondecreasing in placement
   event. Equal answers at both ends let us integrate the entire run. *)
let[@zero_alloc] rec integrate t s side price patience left right lo hi first last =
  let a = Float_u.to_float left and b = Float_u.to_float right in
  if first = last then begin
    s.total <- s.total +. (b -. a);
    if first <> H.never && first <> H.marketable then begin
      let fill = Column.get t.times first in
      (* The earliest placement still waiting at the fill is fill - patience.
         A float may be too coarse for it, so add back what [cut] rounds off. *)
      let patience = Float_u.to_float patience in
      let cut = fill -. patience in
      let taken = cut -. fill in
      let rest = (fill -. (cut -. taken)) -. (patience +. taken) in
      let weight = Float.min (b -. a) (b -. cut -. rest) and shortest = fill -. b in
      if weight > 0. then begin
        let x = move t side price first in
        s.filled <- s.filled +. weight;
        s.waits <- s.waits +. weight *. (shortest +. 0.5 *. weight);
        if not (Float.is_nan x) then begin
          s.marked <- s.marked +. weight;
          s.moves <- s.moves +. weight *. x
        end
      end
    end
  end else begin
    let m = lo + (hi - lo + 1) / 2 in
    let cut = Float_u.of_float (Column.get t.times m) in
    if a < Float_u.to_float cut then
      integrate t s side price patience left cut lo (m - 1) first
        (if m - 1 = lo then first else H.fill t.history ~at:(m - 1) ~side ~price);
    if Float_u.to_float cut < b then
      integrate t s side price patience cut right m hi
        (if m = hi then last else H.fill t.history ~at:m ~side ~price) last
  end

let[@zero_alloc] by_distance t ~start ~stop ~patience ~side ~dst =
  check t;
  validate start stop;
  if not (Float.is_finite patience && patience >= 0.) then invalid_arg "Fill_map.by_distance";
  let n = Array.length dst in
  for d = 0 to n - 1 do
    let s = dst.(d) in
    s.total <- 0.; s.filled <- 0.; s.waits <- 0.; s.marked <- 0.; s.moves <- 0.
  done;
  let touch = match side with H.Buy -> t.bids | Sell -> t.asks in
  let i = ref (Int.max 0 (at t start)) in
  while !i + 1 < t.n && Column.get t.times !i < stop do
    let p = touch.(!i) and j = ref (!i + 1) in
    while !j + 1 < t.n && touch.(!j) = p && Column.get t.times !j < stop do incr j done;
    let a = Float.max start (Column.get t.times !i) and b = Float.min stop (Column.get t.times !j) in
    if a < b then
      for d = 0 to n - 1 do
        if (match side with Buy -> p > min_int + d | Sell -> p < max_int - d) then begin
          let price = match side with Buy -> p - d | Sell -> p + d in
          let first = H.fill t.history ~at:!i ~side ~price in
          let last = if !j = !i + 1 || first = H.never then first else H.fill t.history ~at:(!j - 1) ~side ~price in
          integrate t dst.(d) side price (Float_u.of_float patience) (Float_u.of_float a) (Float_u.of_float b)
            !i (!j - 1) first last
        end
      done;
    i := !j
  done
