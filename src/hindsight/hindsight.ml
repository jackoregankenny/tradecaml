(* Prices in each index increase with the ghost's priority: complement
   ticks for sells. This swaps the two reserved extremes exactly.
   - Touch and displayed size tapes hold changes by event. For every tape [a],
     [0 <= a.n <= Array.length a.keys = Array.length a.values].
   - Each directory is a power-of-two hash table from prices to tapes, at most
     half full, with [mask = Array.length tapes - 1] and [keys] mirroring
     [tapes.(i).price] (min_int for empty). Those of queues hold (highest birth
     so far, event), one entry per execution event. Those of levels hold sizes,
     and [prices.(0 .. levels.used - 1)] lists the same levels in order of
     priority, worst first.
   - Births are maker events, 0 for an auction clear, -1 for a rest.
     A row holds all reports to one side in one event. [0 <= rows <= Array.length
     events = Array.length ends] and [Array.length tree = 2 * Array.length events].
     [0 <= reports <= Array.length thresholds = Array.length births = Array.length
     lots]. [row_start] is [reports] at the start of the open event.
     Each nonzero block entry is one past the last row in 32 consecutive events.
     The range of reports ends at ends.(row), exclusive. pending is the lowest
     reach in the open event, max_int if none. A ghost fills strictly above it.
     In the reach tree every complete aligned interval [lo, hi) of power-of-two
     length has its minimum at lo + hi - 1 (inorder). Leaves are even.
     Incomplete intervals have no summary. *)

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

type directory = {
  mutable dir_keys : int array;
  mutable tapes : tape array;
  mutable mask : int;
  mutable used : int;
}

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
  mutable row_start : int;
  mutable ordered : bool;
  mutable pending : int;
  mutable events : int array;
  mutable blocks : int array;
  mutable tree : int array;
  mutable rows : int;
}

type t = { buys : index; sells : index; mutable count : int; mutable recording : bool; mutable frozen : bool }

let tape () = { price = min_int; keys = [||]; values = [||]; n = 0 }

let directory () =
  { dir_keys = Array.make 16 min_int; tapes = Array.init 16 (fun _ -> tape ()); mask = 15; used = 0 }

let index () =
  { queues = directory (); touch = tape (); levels = directory (); prices = [||]; ends = [||];
    thresholds = [||]; births = [||]; lots = [||];
    reports = 0; row_start = 0; ordered = true; pending = max_int;
    events = [||]; blocks = [||]; tree = [||]; rows = 0 }

let create () = { buys = index (); sells = index (); count = 0; recording = false; frozen = false }
let[@inline] own t = function Buy -> t.buys | Sell -> t.sells
let[@inline] opposite t = function Buy -> t.sells | Sell -> t.buys
let[@inline] priority side price = match side with Buy -> price | Sell -> lnot price

let[@zero_alloc] [@inline never] grow_tape a =
  let size = Int.max 2 (2 * a.n) in
  let keys = Grow.ints_keep a.keys size ~fill:0 and values = Grow.ints_keep a.values size ~fill:0 in
  a.keys <- keys;
  a.values <- values

let[@zero_alloc] [@inline] reserve a =
  if a.n = Array.length a.keys then grow_tape a

let[@inline] append a key value =
  let n = a.n in
  Array.unsafe_set a.keys n key;
  Array.unsafe_set a.values n value;
  a.n <- n + 1

(* Caller guarantees [0 <= first <= n <= Array.length keys]. *)
let[@zero_alloc] [@inline] upper_from (keys : int array) first n at =
  let lo = ref first and hi = ref n in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Array.unsafe_get keys mid <= at then lo := mid + 1 else hi := mid
  done;
  !lo

let[@inline] upper keys n at = upper_from keys 0 n at

(* A fill, its size and its last maker all need the same search.
   With at most one row per event, the block end bounds both ends. *)
let[@zero_alloc] [@inline] after_event s at =
  let block = at lsr 5 in
  if block < Array.length s.blocks then begin
    let stop = Array.unsafe_get s.blocks block in
    if stop > 0 then upper_from s.events (Int.max 0 (stop - 32)) stop at
    else upper s.events s.rows at
  end else upper s.events s.rows at

let[@zero_alloc] [@inline] slot_in keys mask price =
  let x = price * 0x4f6cdd1d in
  let i = ref ((x lxor (x lsr 16)) land mask) in
  let k = ref (Array.unsafe_get keys !i) in
  while !k <> min_int && !k <> price do
    i := (!i + 1) land mask;
    k := Array.unsafe_get keys !i
  done;
  !i

let[@inline] find d price = Array.unsafe_get d.tapes (slot_in d.dir_keys d.mask price)

(* Like Grow, exempt only geometric growth. Allocate the empty tape
   records in bulk with the directory; all int buffers go through Grow. *)
let[@zero_alloc assume] [@inline never] grow d =
  if d.used = capacity then invalid_arg "Hindsight: too many prices";
  let len = 2 * Array.length d.tapes in
  let mask = len - 1 in
  let dir_keys = Grow.ints_keep [||] len ~fill:min_int in
  let tapes = Array.init len (fun _ -> tape ()) in
  let old_keys = d.dir_keys and old_tapes = d.tapes in
  for j = 0 to Array.length old_tapes - 1 do
    let p = Array.unsafe_get old_keys j in
    if p <> min_int then begin
      let i = slot_in dir_keys mask p in
      Array.unsafe_set dir_keys i p;
      Array.unsafe_set tapes i (Array.unsafe_get old_tapes j)
    end
  done;
  d.dir_keys <- dir_keys;
  d.tapes <- tapes;
  d.mask <- mask

let[@zero_alloc] [@inline never] add d price =
  if 2 * d.used = Array.length d.tapes then grow d;
  let i = slot_in d.dir_keys d.mask price in
  let a = Array.unsafe_get d.tapes i in
  reserve a;
  Array.unsafe_set d.dir_keys i price;
  a.price <- price;
  d.used <- d.used + 1;
  a

let[@zero_alloc] execution s price born event =
  let a = find s.queues price in
  let a = if a.price = min_int then add s.queues price else a in
  let last = a.n - 1 in
  let highest = if last < 0 then born else Int.max born (Array.unsafe_get a.keys last) in
  if last >= 0 && Array.unsafe_get a.values last = event then Array.unsafe_set a.keys last highest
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

let[@zero_alloc] [@inline never] grow_reports s =
  let size = Int.max 8 (2 * s.reports) in
  let thresholds = Grow.ints_keep s.thresholds size ~fill:0
  and births = Grow.ints_keep s.births size ~fill:0
  and lots = Grow.ints_keep s.lots size ~fill:0 in
  s.thresholds <- thresholds;
  s.births <- births;
  s.lots <- lots

let[@zero_alloc] [@inline] reserve_report s =
  if s.reports = Array.length s.thresholds then grow_reports s

(* A negative quantity marks a late allotment. It can only fill at
   equality, so it leaves the minimum reach alone. *)
let[@inline] report s key born lots =
  let r = s.reports in
  Array.unsafe_set s.thresholds r key;
  Array.unsafe_set s.births r born;
  Array.unsafe_set s.lots r lots;
  s.reports <- r + 1;
  if lots > 0 && key < s.pending then s.pending <- key

let[@zero_alloc] [@inline] maker t side price born lots =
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
  report t.buys price 0 max_int;
  report t.sells (lnot price) 0 max_int

let[@zero_alloc] lower s p =
  let prices = s.prices in
  let lo = ref 0 and hi = ref s.levels.used in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Array.unsafe_get prices mid < p then lo := mid + 1 else hi := mid
  done;
  !lo

let[@zero_alloc] [@inline never] add_level s p =
  let n = s.levels.used and i = lower s p in
  if n = Array.length s.prices then s.prices <- Grow.ints_keep s.prices (Int.max 16 (2 * n)) ~fill:0;
  let a = add s.levels p in
  Grow.blit_ints s.prices i s.prices (i + 1) (n - i);
  Array.unsafe_set s.prices i p;
  a

let[@zero_alloc] resized t ~side ~price ~by =
  check_report t price;
  if by <> 0 then begin
    let s = own t side and p = priority side price in
    let a = find s.levels p in
    let last = a.n - 1 in
    let lots = if last < 0 then by else Array.unsafe_get a.values last + by in
    (* Adding to a nonnegative size also goes negative on overflow. *)
    if lots < 0 then invalid_arg "Hindsight: size out of range";
    let a = if last < 0 then add_level s p else a in
    if last >= 0 && Array.unsafe_get a.keys last = t.count then Array.unsafe_set a.values last lots
    else (reserve a; append a t.count lots)
  end

let[@inline] has_reports s = s.reports <> s.row_start
let[@inline] changed a p = a.n = 0 || Array.unsafe_get a.values (a.n - 1) <> p

let[@zero_alloc] [@inline never] grow_rows s =
  let size = Int.max 8 (2 * s.rows) in
  let events = Grow.ints_keep s.events size ~fill:0 and ends = Grow.ints_keep s.ends size ~fill:0
  and tree = Grow.ints_keep s.tree (2 * size) ~fill:0 in
  s.events <- events;
  s.ends <- ends;
  s.tree <- tree

let[@zero_alloc] [@inline never] grow_blocks s block =
  s.blocks <- Grow.ints_keep s.blocks (Int.max 8 (2 * block)) ~fill:0

let[@zero_alloc] [@inline] prepare s p =
  if changed s.touch p then reserve s.touch;
  if has_reports s && s.rows = Array.length s.events then grow_rows s

let[@zero_alloc] [@inline] close s event p =
  if changed s.touch p then append s.touch event p;
  if has_reports s then begin
    (* Sparse records need not allocate an index over empty events. *)
    let block = event lsr 5 in
    if block >= Array.length s.blocks && block <= s.rows then grow_blocks s block;
    let rows = s.rows in
    if block < Array.length s.blocks then Array.unsafe_set s.blocks block (rows + 1);
    Array.unsafe_set s.events rows event;
    Array.unsafe_set s.ends rows s.reports;
    s.row_start <- s.reports;
    let tree = s.tree and v = ref s.pending in
    let pos = ref (rows lsl 1) and step = ref 1 in
    Array.unsafe_set tree !pos !v;
    let next_rows = rows + 1 in
    s.rows <- next_rows;
    (* Every right child completes exactly one more interval. *)
    while next_rows land !step = 0 do
      pos := !pos - !step;
      v := Int.min (Array.unsafe_get tree (!pos - !step)) !v;
      Array.unsafe_set tree !pos !v;
      step := !step lsl 1
    done;
    s.pending <- max_int
  end

let[@zero_alloc] touch t ~bid ~ask =
  if not t.recording || bid >= ask then invalid_arg "Hindsight.touch";
  prepare t.buys ask;
  prepare t.sells (lnot bid);
  let count = t.count in
  close t.buys count ask;
  close t.sells count (lnot bid);
  t.count <- count + 1;
  t.recording <- false

(* Call with start < hi. Skip the left child when it ends before
   the search starts or starts at or after [limit]. Only the two boundary
   paths and the path to the first hit can require descending the tree. *)
let[@zero_alloc] rec first_before s start stop p limit lo hi =
  if lo >= stop || Array.unsafe_get s.events lo >= limit || (hi <= s.rows && Array.unsafe_get s.tree (lo + hi - 1) >= p) then stop
  else if hi - lo = 1 then lo
  else
    let mid = (lo + hi) lsr 1 in
    let i = if start >= mid then stop else first_before s start stop p limit lo mid in
    if i < stop then i else first_before s start stop p limit mid hi

let[@zero_alloc] rec first s start stop p lo hi =
  if lo >= stop || (hi <= s.rows && Array.unsafe_get s.tree (lo + hi - 1) >= p) then stop
  else if hi - lo = 1 then lo
  else
    let mid = (lo + hi) lsr 1 in
    let i = if start >= mid then stop else first s start stop p lo mid in
    if i < stop then i else first s start stop p mid hi

let[@inline] touch_at s at =
  let a = s.touch in
  Array.unsafe_get a.values (upper a.keys a.n at - 1)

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
  if i = 0 then 0 else Array.unsafe_get a.values (i - 1)

let[@zero_alloc] size t ~at ~side ~price =
  check_query t at price;
  shown (find (own t side).levels (priority side price)) at

let[@zero_alloc] fewest t ~from ~until ~side ~price =
  check_query t from price;
  check_at t until;
  if from > until then invalid_arg "Hindsight.fewest";
  let a = find (own t side).levels (priority side price) in
  let keys = a.keys and values = a.values and n = a.n in
  let i = ref (upper keys n from) in
  let least = ref (if !i = 0 then 0 else Array.unsafe_get values (!i - 1)) in
  while !i < n && Array.unsafe_get keys !i <= until do
    least := Int.min !least (Array.unsafe_get values !i);
    incr i
  done;
  !least

let[@zero_alloc] next t ~at ~side ~price =
  check_query t at price;
  let s = own t side in
  let prices = s.prices in
  let i = ref (lower s (priority side price) - 1) in
  while !i >= 0 && shown (find s.levels (Array.unsafe_get prices !i)) at = 0 do decr i done;
  priority side (if !i < 0 then min_int else Array.unsafe_get prices !i)

let[@zero_alloc] sized t =
  check_closed t;
  let valid s levels =
    let p = Array.unsafe_get s.touch.values (s.touch.n - 1) in
    if p = max_int then true
    else
      let a = find levels (lnot p) in
      a.n > 0 && Array.unsafe_get a.values (a.n - 1) > 0
  in
  t.count = 0 || (valid t.buys t.sells.levels && valid t.sells t.buys.levels)

let[@zero_alloc] volume s at event p ~rests =
  let row = after_event s event - 1 in
  if row < 0 || Array.unsafe_get s.events row <> event then 0
  else begin
    let start = if row = 0 then 0 else Array.unsafe_get s.ends (row - 1) in
    let stop = Array.unsafe_get s.ends row in
    let thresholds = s.thresholds and births = s.births and lots_arr = s.lots in
    let sum = ref 0 in
    for i = start to stop - 1 do
      let key = Array.unsafe_get thresholds i and lots = Array.unsafe_get lots_arr i in
      if (p > key && lots > 0 && ((not rests) || Array.unsafe_get births i < 0))
         || (p = key && at < Array.unsafe_get births i) then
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
  if row >= 0 && Array.unsafe_get s.events row = event then begin
    let start = if row = 0 then 0 else Array.unsafe_get s.ends (row - 1) in
    let stop = Array.unsafe_get s.ends row in
    let thresholds = s.thresholds and births = s.births in
    for i = start to stop - 1 do
      if Array.unsafe_get births i >= 0 then worst := Int.min !worst (Array.unsafe_get thresholds i)
    done
  end;
  priority side (if !worst = max_int then min_int else !worst)

(* Start at the first possible row instead of descending from the root
   on every placement. The low bit gives the largest aligned interval
   starting here. Each miss at least doubles the next interval. Stop
   early once [events.(start) >= limit], since nothing there can beat [limit]. *)
let[@zero_alloc] rec next_reach s start p limit =
  if start = s.rows || Array.unsafe_get s.events start >= limit then s.rows
  else
    let width = if start = 0 then Array.length s.events else start land (-start) in
    let stop = start + width in
    if stop <= s.rows && Array.unsafe_get s.tree (start + stop - 1) >= p then next_reach s stop p limit
    else first_before s start s.rows p limit start stop

let[@inline] by_reach s p after by_queue =
  let start = after_event s after in
  let j = next_reach s start p by_queue in
  if j = s.rows then by_queue else Int.min by_queue (Array.unsafe_get s.events j)

let[@zero_alloc] fill_after t ~at ~after ~side ~price =
  check_query t at price;
  if after < at || after >= t.count then invalid_arg "Hindsight.fill_after";
  let s = own t side and p = priority side price in
  let a = find s.queues p in
  let i = ref (upper a.keys a.n at) in
  (* Whoever was born after [at] traded after it too. *)
  if after > at && !i < a.n && Array.unsafe_get a.values !i <= after then
    i := upper_from a.values (!i + 1) a.n after;
  (* Out of order, the running maximum may belong to a previous event.
     A strict reach is always good, even in a broken queue. *)
  if s.ordered then begin
    let by_queue = if !i = a.n then never else Array.unsafe_get a.values !i in
    by_reach s p after by_queue
  end else begin
    let reach = by_reach s p after never in
    while !i < a.n && Array.unsafe_get a.values !i < reach
          && volume s at (Array.unsafe_get a.values !i) p ~rests:false = 0 do
      incr i
    done;
    if !i = a.n then reach else Int.min reach (Array.unsafe_get a.values !i)
  end

(* For the first fill the first qualifying maximum is itself a witness.
   It must be later than placement since birth never exceeds execution. *)
let[@zero_alloc] fill t ~at ~side ~price =
  check_query t at price;
  let s = own t side and p = priority side price in
  if p >= touch_at s at then marketable
  else begin
    let a = find s.queues p in
    let by_queue =
      if a.n = 0 || Array.unsafe_get a.keys (a.n - 1) <= at then never
      else if at < Array.unsafe_get a.keys 0 then Array.unsafe_get a.values 0
      else Array.unsafe_get a.values (upper a.keys a.n at)
    in
    by_reach s p at by_queue
  end

(* Work backwards across columns. Within a column start with the most
   competitive price. Its first hit also fills every price strictly
   above that hit. For the remaining prices resume just past it. *)
let[@zero_alloc] reaches s side low height ats dst =
  let width = Array.length ats and stop = ref s.rows in
  let step = match side with Buy -> -1 | Sell -> 1 in
  let len = Array.length s.events in
  for x = width - 1 downto 0 do
    let start = upper s.events !stop (Array.unsafe_get ats x) in
    let next = ref start and threshold = ref max_int and answer = ref never in
    let y = ref (match side with Buy -> height - 1 | Sell -> 0) in
    for _ = 1 to height do
      let p = priority side (low + !y) and cell = (!y * width) + x in
      if p <= !threshold && !next < !stop then begin
        let hit = first s !next !stop p 0 len in
        if hit = !stop then next := !stop
        else begin
          threshold := Array.unsafe_get s.tree (2 * hit);
          answer := Array.unsafe_get s.events hit;
          next := hit + 1
        end
      end;
      Array.unsafe_set dst cell
        (if p > !threshold then !answer else if x + 1 < width then Array.unsafe_get dst (cell + 1) else never);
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
    let at = Array.unsafe_get ats x in
    check_at t at;
    if x > 0 && at < Array.unsafe_get ats (x - 1) then invalid_arg "Hindsight.raster: backward events"
  done;
  if width > 0 && height > 0 then begin
    let s = own t side in
    reaches s side low height ats dst;
    for y = 0 to height - 1 do
      let a = find s.queues (priority side (low + y)) in
      if a.n > 0 then begin
        let keys = a.keys and values = a.values and n = a.n in
        let i = ref (upper keys n (Array.unsafe_get ats (width - 1))) in
        let row = y * width in
        for x = width - 1 downto 0 do
          let at = Array.unsafe_get ats x in
          while !i > 0 && Array.unsafe_get keys (!i - 1) > at do decr i done;
          let cell = row + x in
          if !i < n then
            Array.unsafe_set dst cell (Int.min (Array.unsafe_get dst cell) (Array.unsafe_get values !i))
        done
      end
    done;
    for x = 0 to width - 1 do
      let p = touch_at s (Array.unsafe_get ats x) in
      for y = 0 to height - 1 do
        if priority side (low + y) >= p then Array.unsafe_set dst (y * width + x) marketable
      done
    done
  end
