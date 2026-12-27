open Pure

(* Linear probing, at most half full. Each bucket holds four consecutive
   ints: id, signed quantity (positive bid, negative ask, zero empty),
   price and birth. A live id has no empty bucket between its home and
   its bucket, wrapping at mask. Depth holds the sum of absolute sizes
   for each (side, price). Only this module writes it. *)

type t = { depth : Depth.t; mutable data : int array; mutable mask : int; mutable count : int }

let create () = { depth = Depth.create_sparse (); data = Array.make 32 0; mask = 7; count = 0 }
let[@zero_alloc] depth t = t.depth
let[@zero_alloc] count t = t.count

let[@inline] hash mask id =
  let x = id * 0x4f6cdd1d in
  (x lxor (x lsr 16) lxor ((x lsr 16) lsr 16)) land mask

let[@zero_alloc] find t id =
  let a = t.data and m = t.mask in
  let i = ref (hash m id) in
  while a.(4 * !i + 1) <> 0 && a.(4 * !i) <> id do i := (!i + 1) land m done;
  4 * !i

let[@zero_alloc] mem t id = t.data.(find t id + 1) <> 0

let[@zero_alloc] live t id =
  let i = find t id in
  if t.data.(i + 1) = 0 then invalid_arg "Orders: unknown id";
  i

let[@inline] direction signed = if signed > 0 then Depth.Bid else Depth.Ask
let[@zero_alloc] side t id = direction t.data.(live t id + 1)
let[@zero_alloc] qty t id = abs t.data.(live t id + 1)
let[@zero_alloc] price t id = t.data.(live t id + 2)
let[@zero_alloc] born t id = t.data.(live t id + 3)

let[@zero_alloc] put t id signed price born =
  let i = find t id and a = t.data in
  a.(i) <- id;
  a.(i + 1) <- signed;
  a.(i + 2) <- price;
  a.(i + 3) <- born

let[@zero_alloc] grow t =
  let a = t.data in
  if Array.length a > Sys.max_array_length / 2 then invalid_arg "Orders: too many live orders";
  t.data <- Grow.ints (2 * Array.length a);
  t.mask <- 2 * t.mask + 1;
  for i = 0 to Array.length a / 4 - 1 do
    let j = 4 * i in
    if a.(j + 1) <> 0 then put t a.(j) a.(j + 1) a.(j + 2) a.(j + 3)
  done

(* Close the hole only with an order that probed through it. *)
let[@zero_alloc] erase t i =
  let a = t.data and m = t.mask in
  let hole = ref (i / 4) and j = ref ((i / 4 + 1) land m) in
  while a.(4 * !j + 1) <> 0 do
    let home = hash m a.(4 * !j) in
    if ((!hole - home) land m) < ((!j - home) land m) then begin
      for k = 0 to 3 do a.(4 * !hole + k) <- a.(4 * !j + k) done;
      hole := !j
    end;
    j := (!j + 1) land m
  done;
  a.(4 * !hole + 1) <- 0

let[@inline] signed side qty = match side with Depth.Bid -> qty | Ask -> -qty

let[@zero_alloc] total t side price qty credit =
  let limit = max_int lsr 2 in
  if price < -limit || price > limit then invalid_arg "Orders: price out of range";
  let rest = Depth.size t.depth side price - credit in
  if qty <= 0 || qty > max_int - rest then invalid_arg "Orders: invalid size or level overflow";
  rest + qty

let[@zero_alloc] add t ~id ~side ~price ~qty ~born =
  if mem t id then invalid_arg "Orders.add: duplicate id";
  let size = total t side price qty 0 in
  if t.count > t.mask / 2 then grow t;
  Depth.set t.depth ~side ~price ~size;
  put t id (signed side qty) price born;
  t.count <- t.count + 1

let[@zero_alloc] subtract t side price qty =
  Depth.set t.depth ~side ~price ~size:(Depth.size t.depth side price - qty)

let[@zero_alloc] take t i qty =
  let q = t.data.(i + 1) in
  if qty <= 0 || qty > abs q then invalid_arg "Orders: invalid reduction";
  let side = direction q and remaining = abs q - qty in
  subtract t side t.data.(i + 2) qty;
  if remaining = 0 then (erase t i; t.count <- t.count - 1)
  else t.data.(i + 1) <- signed side remaining

let[@zero_alloc] reduce t ~id ~qty = take t (live t id) qty
let[@zero_alloc] execute t ~id ~qty = take t (live t id) qty

let[@zero_alloc] remove t ~id =
  let i = live t id in
  take t i (abs t.data.(i + 1))

let[@zero_alloc] replace t ~id ~new_id ~price ~qty ~born =
  let i = live t id in
  if new_id <> id && mem t new_id then invalid_arg "Orders.replace: duplicate id";
  let q = t.data.(i + 1) and old = t.data.(i + 2) in
  let side = direction q in
  let size = total t side price qty (if old = price then abs q else 0) in
  Depth.set t.depth ~side ~price ~size;
  if old <> price then subtract t side old (abs q);
  erase t i;
  put t new_id (signed side qty) price born
