(* Prices in each index increase with the ghost's priority: complement
   ticks for sells. This swaps the two reserved extremes exactly.
   - Touch and displayed size tapes hold changes by event.
   - Each directory is a hash table from prices to tapes, at most half
     full. Those of queues hold (highest birth so far, event), one entry
     per execution event. Those of levels hold sizes, and prices lists the
     same levels in order of priority, worst first.
   - Births are maker events, -1 for a rest, -2 for an auction clear.
     A row holds all reports to one side in one event. Each nonzero
     block entry is one past the last row in 32 consecutive events.
     The range of reports ends
     at ends.(row), exclusive. pending is the lowest reach in the open
     event, max_int if none. A ghost fills strictly above it.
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

type directory = { mutable tapes : tape array; mutable used : int }

type index = {
  queues : directory;
  touch : tape;
  levels : directory;
  mutable prices : int array;
  mutable ends : int array;
  mutable thresholds : int array;
  mutable births : int array;
  mutable lots : int array;
  mutable reports : int;
  mutable ordered : bool;
  mutable pending : int;
  mutable events : int array;
  mutable blocks : int array;
  mutable tree : int array;
  mutable rows : int;
}

type t = { buys : index; sells : index; mutable count : int; mutable recording : bool; mutable frozen : bool }

let tape () = { price = min_int; keys = [||]; values = [||]; n = 0 }

let directory () = { tapes = Array.init 16 (fun _ -> tape ()); used = 0 }

let index () =
  { queues = directory (); touch = tape (); levels = directory (); prices = [||]; ends = [||]; thresholds = [||]; births = [||]; lots = [||];
    reports = 0; ordered = true; pending = max_int; events = [||]; blocks = [||]; tree = [||]; rows = 0 }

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

let[@zero_alloc] upper_from (keys : int array) first n at =
  let lo = ref first and hi = ref n in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if keys.(mid) <= at then lo := mid + 1 else hi := mid
  done;
  !lo

let[@inline] upper keys n at = upper_from keys 0 n at

(* A fill, its size and its last maker all need the same search.
   With at most one row per event, the block end bounds both ends. *)
let[@zero_alloc] after_event s at =
  let block = at lsr 5 in
  if block < Array.length s.blocks && s.blocks.(block) > 0 then
    let stop = s.blocks.(block) in
    upper_from s.events (Int.max 0 (stop - 32)) stop at
  else upper s.events s.rows at

let[@zero_alloc] slot tapes price =
  let mask = Array.length tapes - 1 and x = price * 0x4f6cdd1d in
  let i = ref ((x lxor (x lsr 16)) land mask) in
  while tapes.(!i).price <> min_int && tapes.(!i).price <> price do
    i := (!i + 1) land mask
  done;
  !i

let[@inline] find d price = d.tapes.(slot d.tapes price)

(* Like Grow, exempt only geometric growth. Allocate the empty tape
   records in bulk with the directory; all int buffers go through Grow. *)
let[@zero_alloc assume] [@inline never] grow d =
  if d.used = capacity then invalid_arg "Hindsight: too many prices";
  let tapes = Array.init (2 * Array.length d.tapes) (fun _ -> tape ()) in
  Array.iter (fun a -> if a.price <> min_int then tapes.(slot tapes a.price) <- a) d.tapes;
  d.tapes <- tapes

let[@zero_alloc] add d price =
  if 2 * d.used = Array.length d.tapes then grow d;
  let a = find d price in
  reserve a;
  a.price <- price;
  d.used <- d.used + 1;
  a

let[@zero_alloc] execution s price born event =
  let a = find s.queues price in
  let a = if a.price = min_int then add s.queues price else a in
  let last = a.n - 1 in
  let highest = if last < 0 then born else Int.max born a.keys.(last) in
  if last >= 0 && a.values.(last) = event then a.keys.(last) <- highest
  else begin
    if highest > born then s.ordered <- false;
    reserve a;
    append a highest event
  end

let[@zero_alloc] begin_event t =
  if t.recording || t.frozen || t.count = capacity then invalid_arg "Hindsight.begin_event";
  t.recording <- true;
  t.count

let[@inline] check_price price =
  if price = min_int || price = max_int then invalid_arg "Hindsight: reserved tick"

let[@inline] check_report t price =
  if not t.recording then invalid_arg "Hindsight: no open event";
  check_price price

let[@inline] check_lots lots =
  if lots <= 0 then invalid_arg "Hindsight: nonpositive lots"

let[@zero_alloc] reserve_report s =
  if s.reports = Array.length s.thresholds then begin
    let size = Int.max 8 (2 * s.reports) in
    let thresholds = Grow.ints_keep s.thresholds size ~fill:0
    and births = Grow.ints_keep s.births size ~fill:0
    and lots = Grow.ints_keep s.lots size ~fill:0 in
    s.thresholds <- thresholds;
    s.births <- births;
    s.lots <- lots
  end

(* A negative quantity marks a late allotment. It can only fill at
   equality, so it leaves the minimum reach alone. *)
let[@inline] report s key born lots =
  s.thresholds.(s.reports) <- key;
  s.births.(s.reports) <- born;
  s.lots.(s.reports) <- lots;
  s.reports <- s.reports + 1;
  if lots > 0 then s.pending <- Int.min s.pending key

let[@zero_alloc] maker t side price born lots =
  check_report t price;
  if born < 0 || born > t.count then invalid_arg "Hindsight: invalid birth";
  let s = own t side and p = priority side price in
  reserve_report s;
  execution s p born t.count;
  report s p born lots

let[@zero_alloc] executed t ~side ~price ~born ~lots =
  check_lots lots;
  maker t side price born lots

let[@zero_alloc] allotted t ~side ~price ~born ~lots =
  check_lots lots;
  maker t side price born (-lots)

let[@zero_alloc] rested t ~side ~price ~lots =
  check_report t price;
  check_lots lots;
  let s = opposite t side in
  reserve_report s;
  (* Resting also reaches the equal tick. No maker was born at -1. *)
  report s (lnot (priority side price) - 1) (-1) lots

let[@zero_alloc] crossed t ~price =
  check_report t price;
  reserve_report t.buys;
  reserve_report t.sells;
  report t.buys price (-2) max_int;
  report t.sells (lnot price) (-2) max_int

let[@zero_alloc] lower s p =
  let lo = ref 0 and hi = ref s.levels.used in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if s.prices.(mid) < p then lo := mid + 1 else hi := mid
  done;
  !lo

let[@zero_alloc] add_level s p =
  let n = s.levels.used and i = lower s p in
  if n = Array.length s.prices then s.prices <- Grow.ints_keep s.prices (Int.max 16 (2 * n)) ~fill:0;
  let a = add s.levels p in
  Grow.blit_ints s.prices i s.prices (i + 1) (n - i);
  s.prices.(i) <- p;
  a

let[@zero_alloc] resized t ~side ~price ~by =
  check_report t price;
  if by <> 0 then begin
    let s = own t side and p = priority side price in
    let a = find s.levels p in
    let last = a.n - 1 in
    let lots = if last < 0 then by else a.values.(last) + by in
    (* Adding to a nonnegative size also goes negative on overflow. *)
    if lots < 0 then invalid_arg "Hindsight: size out of range";
    let a = if last < 0 then add_level s p else a in
    if last >= 0 && a.keys.(last) = t.count then a.values.(last) <- lots
    else (reserve a; append a t.count lots)
  end

let[@inline] has_reports s = s.reports > (if s.rows = 0 then 0 else s.ends.(s.rows - 1))

let[@inline] changed a p = a.n = 0 || a.values.(a.n - 1) <> p

let[@zero_alloc] prepare s p =
  if changed s.touch p then reserve s.touch;
  if has_reports s && s.rows = Array.length s.events then begin
    let size = Int.max 8 (2 * s.rows) in
    let events = Grow.ints_keep s.events size ~fill:0 and ends = Grow.ints_keep s.ends size ~fill:0
    and tree = Grow.ints_keep s.tree (2 * size) ~fill:0 in
    s.events <- events;
    s.ends <- ends;
    s.tree <- tree
  end

let[@zero_alloc] close s event p =
  if changed s.touch p then append s.touch event p;
  if has_reports s then begin
    (* Sparse records need not allocate an index over empty events. *)
    let block = event lsr 5 in
    if block >= Array.length s.blocks && block <= s.rows then
      s.blocks <- Grow.ints_keep s.blocks (Int.max 8 (2 * block)) ~fill:0;
    if block < Array.length s.blocks then s.blocks.(block) <- s.rows + 1;
    s.events.(s.rows) <- event;
    s.ends.(s.rows) <- s.reports;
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

(* Call with start < hi. Skip the left child when it ends before
   the search starts. Only the two boundary paths and the path to
   the first hit can require descending the tree. *)
let[@zero_alloc] rec first s start stop p lo hi =
  if lo >= stop || (hi <= s.rows && s.tree.(lo + hi - 1) >= p) then stop
  else if hi - lo = 1 then lo
  else
    let mid = (lo + hi) lsr 1 in
    let i = if start >= mid then stop else first s start stop p lo mid in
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

let[@inline] check_query t at price =
  check_closed t;
  check_at t at;
  check_price price

let[@inline] shown a at =
  let i = upper a.keys a.n at in
  if i = 0 then 0 else a.values.(i - 1)

let[@zero_alloc] size t ~at ~side ~price =
  check_query t at price;
  shown (find (own t side).levels (priority side price)) at

let[@zero_alloc] fewest t ~from ~until ~side ~price =
  check_query t from price;
  check_at t until;
  if from > until then invalid_arg "Hindsight.fewest";
  let a = find (own t side).levels (priority side price) in
  let i = ref (upper a.keys a.n from) in
  let least = ref (if !i = 0 then 0 else a.values.(!i - 1)) in
  while !i < a.n && a.keys.(!i) <= until do
    least := Int.min !least a.values.(!i);
    incr i
  done;
  !least

let[@zero_alloc] next t ~at ~side ~price =
  check_query t at price;
  let s = own t side in
  let i = ref (lower s (priority side price) - 1) in
  while !i >= 0 && shown (find s.levels s.prices.(!i)) at = 0 do decr i done;
  priority side (if !i < 0 then min_int else s.prices.(!i))

let[@zero_alloc] sized t =
  check_closed t;
  let valid s levels =
    let p = s.touch.values.(s.touch.n - 1) in
    if p = max_int then true
    else
      let a = find levels (lnot p) in
      a.n > 0 && a.values.(a.n - 1) > 0
  in
  t.count = 0 || (valid t.buys t.sells.levels && valid t.sells t.buys.levels)

let[@zero_alloc] volume s at event p ~rests =
  let row = after_event s event - 1 in
  if row < 0 || s.events.(row) <> event then 0
  else begin
    let start = if row = 0 then 0 else s.ends.(row - 1) and sum = ref 0 in
    for i = start to s.ends.(row) - 1 do
      let key = s.thresholds.(i) and lots = s.lots.(i) in
      if (p > key && lots > 0 && ((not rests) || s.births.(i) = -1)) || (p = key && at < s.births.(i)) then
        sum := !sum + Int.min (abs lots) (max_int - !sum)
    done;
    !sum
  end

let[@zero_alloc] fill_lots t ~at ~event ~side ~price =
  check_query t at price;
  if event <= at || event >= t.count then invalid_arg "Hindsight.fill_lots";
  volume (own t side) at event (priority side price) ~rests:false

let[@zero_alloc] rest_lots t ~event ~side ~price =
  check_query t event price;
  volume (own t side) max_int event (priority side price) ~rests:true

let[@zero_alloc] worst_traded t ~event ~side =
  check_closed t;
  check_at t event;
  let s = own t side in
  let row = after_event s event - 1 and worst = ref max_int in
  if row >= 0 && s.events.(row) = event then begin
    let start = if row = 0 then 0 else s.ends.(row - 1) in
    for i = start to s.ends.(row) - 1 do
      if s.births.(i) >= 0 then worst := Int.min !worst s.thresholds.(i)
    done
  end;
  priority side (if !worst = max_int then min_int else !worst)

(* Start at the first possible row instead of descending from the root
   on every placement. The low bit gives the largest aligned interval
   starting here. Each miss at least doubles the next interval. *)
let[@zero_alloc] rec next_reach s start p =
  if start = s.rows then s.rows
  else
    let width = if start = 0 then Array.length s.events else start land (-start) in
    let stop = start + width in
    if stop <= s.rows && s.tree.(start + stop - 1) >= p then next_reach s stop p
    else first s start s.rows p start stop

let[@inline] by_reach s p after by_queue =
  let start = after_event s after in
  let j = next_reach s start p in
  if j = s.rows then by_queue else Int.min by_queue s.events.(j)

let[@zero_alloc] fill_after t ~at ~after ~side ~price =
  check_query t at price;
  if after < at || after >= t.count then invalid_arg "Hindsight.fill_after";
  let s = own t side and p = priority side price in
  let a = find s.queues p in
  let i = ref (upper a.keys a.n at) in
  (* Whoever was born after [at] traded after it too. *)
  if after > at then i := Int.max !i (upper a.values a.n after);
  (* Out of order, the running maximum may belong to a previous event.
     A strict reach is always good, even in a broken queue. *)
  let reach = by_reach s p after never in
  while !i < a.n && a.values.(!i) < reach && not s.ordered && volume s at a.values.(!i) p ~rests:false = 0 do
    incr i
  done;
  if !i = a.n then reach else Int.min reach a.values.(!i)

(* For the first fill the first qualifying maximum is itself a witness.
   It must be later than placement since birth never exceeds execution. *)
let[@zero_alloc] fill t ~at ~side ~price =
  check_query t at price;
  let s = own t side and p = priority side price in
  if p >= touch_at s at then marketable
  else begin
    let a = find s.queues p in
    let by_queue =
      if a.n = 0 || a.keys.(a.n - 1) <= at then never
      else if at < a.keys.(0) then a.values.(0)
      else a.values.(upper a.keys a.n at)
    in
    by_reach s p at by_queue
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
      let a = find s.queues (priority side (low + y)) in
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
