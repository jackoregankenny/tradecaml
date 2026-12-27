(* Prices in each index increase with the ghost's priority: complement
   ticks for sells. This swaps the two reserved extremes exactly.
   - A tape holds [n] increasing event keys and their values. Touch keys
     are change events, values the opposite best (max_int if absent).
   - Each half-full or sparser power-of-two table maps executed prices to
     tapes of (birth, first execution). Both columns strictly increase:
     keep only record births, coalescing executions in the same event.
   - pending is the lowest reach in the open event, max_int if none.
     A ghost fills strictly above it. At close append at most one row.
     In the reach tree every complete aligned interval [lo, hi) of
     power-of-two length has its minimum at lo + hi - 1 (inorder).
     Leaves are even. Incomplete intervals have no summary. *)

type side = Buy | Sell

let marketable = -1
let never = max_int

let capacity =
  let n = ref 1 in
  while !n <= Sys.max_array_length / 4 do n := 2 * !n done;
  !n

type tape = {
  mutable price : int;
  mutable keys : int array;
  mutable values : int array;
  mutable n : int;
}

type index = {
  mutable queues : tape array;
  mutable used : int;
  touch : tape;
  mutable pending : int;
  mutable events : int array;
  mutable tree : int array;
  mutable rows : int;
}

type t = { buys : index; sells : index; mutable count : int; mutable recording : bool; mutable frozen : bool }

let tape () = { price = min_int; keys = [||]; values = [||]; n = 0 }

let index () =
  { queues = Array.init 16 (fun _ -> tape ()); used = 0; touch = tape ();
    pending = max_int; events = [||]; tree = [||]; rows = 0 }

let create () = { buys = index (); sells = index (); count = 0; recording = false; frozen = false }
let[@inline] own t = function Buy -> t.buys | Sell -> t.sells
let[@inline] opposite t = function Buy -> t.sells | Sell -> t.buys
let[@inline] priority side price = match side with Buy -> price | Sell -> lnot price

let[@zero_alloc] reserve a =
  if a.n = Array.length a.keys then begin
    let size = Int.max 2 (2 * a.n) in
    let keys = Grow.ints_keep a.keys size ~fill:0 and values = Grow.ints_keep a.values size ~fill:0 in
    a.keys <- keys;
    a.values <- values
  end

let[@inline] append a key value =
  a.keys.(a.n) <- key;
  a.values.(a.n) <- value;
  a.n <- a.n + 1

let[@zero_alloc] upper (keys : int array) n at =
  let lo = ref 0 and hi = ref n in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    if keys.(mid) <= at then lo := mid + 1 else hi := mid
  done;
  !lo

let[@zero_alloc] slot queues price =
  let mask = Array.length queues - 1 and x = price * 0x4f6cdd1d in
  let i = ref ((x lxor (x lsr 16)) land mask) in
  while queues.(!i).price <> min_int && queues.(!i).price <> price do
    i := (!i + 1) land mask
  done;
  !i

(* Like Grow, exempt only geometric growth. Allocate the empty tape
   records in bulk with the directory; all int buffers go through Grow. *)
let[@zero_alloc assume] [@inline never] grow_queues s =
  if s.used = capacity then invalid_arg "Hindsight: too many prices";
  let queues = Array.init (2 * Array.length s.queues) (fun _ -> tape ()) in
  Array.iter (fun a -> if a.price <> min_int then queues.(slot queues a.price) <- a) s.queues;
  s.queues <- queues

let[@inline] queue s price = s.queues.(slot s.queues price)

let[@zero_alloc] execution s price born event =
  let a = queue s price in
  let a =
    if a.price <> min_int then a
    else begin
      if 2 * s.used = Array.length s.queues then grow_queues s;
      let a = queue s price in
      reserve a;
      a.price <- price;
      s.used <- s.used + 1;
      a
    end
  in
  let last = a.n - 1 in
  if last < 0 || born > a.keys.(last) then
    if last >= 0 && a.values.(last) = event then a.keys.(last) <- born
    else (reserve a; append a born event)

let[@zero_alloc] begin_event t =
  if t.recording || t.frozen || t.count = capacity then invalid_arg "Hindsight.begin_event";
  t.recording <- true;
  t.count

let[@inline] check_price price =
  if price = min_int || price = max_int then invalid_arg "Hindsight: reserved tick"

let[@inline] check_report t price =
  if not t.recording then invalid_arg "Hindsight: no open event";
  check_price price

let[@inline] reach s p = s.pending <- Int.min s.pending p

let[@inline] check_birth t born =
  if born < 0 || born > t.count then invalid_arg "Hindsight: invalid birth"

let[@zero_alloc] executed t ~side ~price ~born =
  check_report t price;
  check_birth t born;
  let s = own t side and p = priority side price in
  execution s p born t.count;
  reach s p

let[@zero_alloc] allotted t ~side ~price ~born =
  check_report t price;
  check_birth t born;
  execution (own t side) (priority side price) born t.count

let[@zero_alloc] rested t ~side ~price =
  check_report t price;
  (* Resting also reaches the equal tick. *)
  reach (opposite t side) (lnot (priority side price) - 1)

let[@zero_alloc] crossed t ~price =
  check_report t price;
  reach t.buys price;
  reach t.sells (lnot price)

let[@inline] changed a p = a.n = 0 || a.values.(a.n - 1) <> p

let[@zero_alloc] prepare s p =
  if changed s.touch p then reserve s.touch;
  if s.pending <> max_int && s.rows = Array.length s.events then begin
    let size = Int.max 8 (2 * s.rows) in
    let events = Grow.ints_keep s.events size ~fill:0 and tree = Grow.ints_keep s.tree (2 * size) ~fill:0 in
    s.events <- events;
    s.tree <- tree
  end

let[@zero_alloc] close s event p =
  if changed s.touch p then append s.touch event p;
  if s.pending <> max_int then begin
    s.events.(s.rows) <- event;
    let pos = ref (2 * s.rows) and step = ref 1 in
    s.tree.(!pos) <- s.pending;
    s.rows <- s.rows + 1;
    (* Every right child completes exactly one more interval. *)
    while s.rows land !step = 0 do
      pos := !pos - !step;
      s.tree.(!pos) <- Int.min s.tree.(!pos - !step) s.tree.(!pos + !step);
      step := 2 * !step
    done;
    s.pending <- max_int
  end

let[@zero_alloc] touch t ~bid ~ask =
  if not t.recording || bid >= ask then invalid_arg "Hindsight.touch";
  prepare t.buys ask;
  prepare t.sells (lnot bid);
  close t.buys t.count ask;
  close t.sells t.count (lnot bid);
  t.count <- t.count + 1;
  t.recording <- false

(* Skip whole intervals that cannot fill. Only the two boundary paths
   and the path to the first hit can require descending the tree. *)
let[@zero_alloc] rec first s start stop p lo hi =
  if hi <= start || lo >= stop || (hi <= s.rows && s.tree.(lo + hi - 1) >= p) then stop
  else if hi - lo = 1 then lo
  else
    let mid = (lo + hi) lsr 1 in
    let i = first s start stop p lo mid in
    if i < stop then i else first s start stop p mid hi

let[@inline] touch_at s at =
  let a = s.touch in
  a.values.(upper a.keys a.n at - 1)

let[@inline] check_at t at =
  if at < 0 || at >= t.count then invalid_arg "Hindsight: invalid event"

let[@inline] check_closed t =
  if t.recording then invalid_arg "Hindsight: unfinished event"

let[@zero_alloc] length t = check_closed t; t.count
let[@zero_alloc] frozen t = t.frozen
let[@zero_alloc] freeze t = check_closed t; if not t.frozen then t.frozen <- true

(* Each index holds the other side's prices, complemented for bids. *)
let[@zero_alloc] best t ~at ~side =
  check_closed t;
  check_at t at;
  priority (match side with Buy -> Sell | Sell -> Buy) (touch_at (opposite t side) at)

let[@zero_alloc] fill t ~at ~side ~price =
  check_closed t;
  check_at t at;
  check_price price;
  let s = own t side and p = priority side price in
  if p >= touch_at s at then marketable
  else begin
    let a = queue s p in
    let i = upper a.keys a.n at in
    let by_queue = if i = a.n then never else a.values.(i) in
    let start = upper s.events s.rows at in
    let j = first s start s.rows p 0 (Array.length s.events) in
    if j = s.rows then by_queue else Int.min by_queue s.events.(j)
  end

(* Work backwards across columns. Within a column start with the most
   competitive price. Its first hit also fills every price strictly
   above that hit. For the remaining prices resume just past it. *)
let[@zero_alloc] reaches s side low height ats dst =
  let width = Array.length ats and stop = ref s.rows in
  let step = match side with Buy -> -1 | Sell -> 1 in
  for x = width - 1 downto 0 do
    let start = upper s.events !stop ats.(x) in
    let next = ref start and threshold = ref max_int and answer = ref never in
    let y = ref (match side with Buy -> height - 1 | Sell -> 0) in
    for _ = 1 to height do
      let p = priority side (low + !y) and cell = (!y * width) + x in
      if p <= !threshold && !next < !stop then begin
        let hit = first s !next !stop p 0 (Array.length s.events) in
        if hit = !stop then next := !stop
        else begin
          threshold := s.tree.(2 * hit);
          answer := s.events.(hit);
          next := hit + 1
        end
      end;
      dst.(cell) <- (if p > !threshold then !answer else if x + 1 < width then dst.(cell + 1) else never);
      y := !y + step
    done;
    stop := start
  done

let[@zero_alloc] raster t ~side ~ats ~low ~height ~dst =
  check_closed t;
  check_price low;
  let width = Array.length ats in
  if height < 0 || low > max_int - height || (height > 0 && width > Array.length dst / height)
     || (width > 0 && ats == dst) then invalid_arg "Hindsight.raster: invalid grid";
  for x = 0 to width - 1 do
    check_at t ats.(x);
    if x > 0 && ats.(x) < ats.(x - 1) then invalid_arg "Hindsight.raster: backward events"
  done;
  if width > 0 && height > 0 then begin
    let s = own t side in
    reaches s side low height ats dst;
    for y = 0 to height - 1 do
      let a = queue s (priority side (low + y)) in
      if a.n > 0 then begin
        let i = ref (upper a.keys a.n ats.(width - 1)) in
        for x = width - 1 downto 0 do
          while !i > 0 && a.keys.(!i - 1) > ats.(x) do decr i done;
          let cell = (y * width) + x in
          if !i < a.n then dst.(cell) <- Int.min dst.(cell) a.values.(!i)
        done
      end
    done;
    for x = 0 to width - 1 do
      let p = touch_at s ats.(x) in
      for y = 0 to height - 1 do
        if priority side (low + y) >= p then dst.(y * width + x) <- marketable
      done
    done
  end
