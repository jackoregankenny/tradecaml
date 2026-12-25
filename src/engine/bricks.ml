(* Price-only charts: see the interface. One state machine per kind, fed one
   price at a time by [observe]; Renko and P&F keep their levels in whole
   boxes so long runs don't drift. *)

type kind = Renko | Line_break | Kagi | Point_figure

let reversal = 3

type t = {
  kind : kind;
  mutable src : Bars.t;
  mutable src_org : int;
  mutable src_ver : int;
  mutable next : int;  (* source bars [0, next) are closed and observed *)
  mutable seen_i : int;  (* source bar whose volume is counted up to [seen_v] *)
  mutable seen_v : float;
  mutable out : Bars.t;
  fixed : float;  (* the box asked for, or nan for one from the ATR *)
  mutable box : float;
  mutable time : float;  (* source time of the price being observed *)
  mutable first : float;  (* the first price, before any brick *)
  (* Renko: the last brick's boxes [lo, hi]; P&F: the column's *)
  (* Whole numbers stored exactly even above the JavaScript int limit. *)
  mutable lo : float;
  mutable hi : float;
  mutable up : bool;
  (* Kagi *)
  mutable shoulder : float;
  mutable waist : float;
  mutable yang : bool;
  mutable k_thick : Column.t;
  mutable k_switch : Column.t;
}

let no_bars = Bars.create ()

let create ?(box = nan) kind =
  { kind; fixed = box; src = no_bars; src_org = 0; src_ver = -1; next = 0; seen_i = -1; seen_v = 0.; out = Bars.create ();
    box = 0.; time = 0.; first = nan; lo = 0.; hi = 0.; up = true; shoulder = nan; waist = nan; yang = true;
    k_thick = Column.create (); k_switch = Column.create () }

let kind t = t.kind
let bars t = t.out
let box t = t.box
(* kagi_segment reserves both fields for every emitted segment before
   kagi_switch reads the last one. No other style has these columns. *)
let check_segment t i =
  if t.kind <> Kagi || i < 0 || i >= Bars.length t.out then invalid_arg "Bricks: invalid Kagi segment"

let thick t i = check_segment t i; Column.get t.k_thick i > 0.
let switch t i = check_segment t i; Column.get t.k_switch i

(* ---- Output ---- *)

let emit t ~open_ ~close =
  let n = Bars.length t.out in
  let time = if n > 0 && t.time <= Bars.last_time t.out then Bars.last_time t.out +. 0.001 else t.time in
  Bars.append t.out ~time ~open_ ~high:(Float.max open_ close) ~low:(Float.min open_ close) ~close ~volume:0.

let set_close t close =
  let i = Bars.length t.out - 1 in
  let o = Bars.open_ t.out i in
  Bars.set t.out i ~open_:o ~high:(Float.max o close) ~low:(Float.min o close) ~close ~volume:(Bars.volume t.out i)

let add_volume t dv =
  let i = Bars.length t.out - 1 in
  if i >= 0 && dv <> 0. then
    let b = t.out in
    Bars.set b i ~open_:(Bars.open_ b i) ~high:(Bars.high b i) ~low:(Bars.low b i) ~close:(Bars.close b i)
      ~volume:(Bars.volume b i +. dv)

(* ---- The four machines ---- *)

let price t k = k *. t.box
let boxes_down t p = Float.floor ((p /. t.box) +. 1e-9)
let boxes_up t p = Float.ceil ((p /. t.box) -. 1e-9)

let renko t p =
  if Float.is_nan t.first then begin
    t.first <- p;
    t.lo <- boxes_down t p;
    t.hi <- t.lo
  end;
  let upper = boxes_down t p and lower = boxes_up t p in
  while t.hi < upper do
    emit t ~open_:(price t t.hi) ~close:(price t (t.hi +. 1.));
    t.lo <- t.hi;
    t.hi <- t.hi +. 1.
  done;
  while t.lo > lower do
    emit t ~open_:(price t t.lo) ~close:(price t (t.lo -. 1.));
    t.hi <- t.lo;
    t.lo <- t.lo -. 1.
  done

let line_break t p =
  let b = t.out in
  let n = Bars.length b in
  if n = 0 then begin
    if Float.is_nan t.first then t.first <- p else if p <> t.first then emit t ~open_:t.first ~close:p
  end
  else begin
    let o = Bars.open_ b (n - 1) and c = Bars.close b (n - 1) in
    let lo = ref infinity and hi = ref neg_infinity in
    for i = Int.max 0 (n - 3) to n - 1 do
      lo := Float.min !lo (Bars.low b i);
      hi := Float.max !hi (Bars.high b i)
    done;
    if c > o then (if p > c then emit t ~open_:c ~close:p else if p < !lo then emit t ~open_:o ~close:p)
    else if p < c then emit t ~open_:c ~close:p
    else if p > !hi then emit t ~open_:o ~close:p
  end

let point_figure t p =
  let n = Bars.length t.out in
  if n = 0 then begin
    if Float.is_nan t.first then t.first <- p;
    let a = boxes_down t t.first in
    if boxes_down t p > a then begin
      t.up <- true; t.lo <- a; t.hi <- boxes_down t p;
      emit t ~open_:(price t t.lo) ~close:(price t t.hi)
    end
    else if boxes_up t p < a then begin
      t.up <- false; t.hi <- a; t.lo <- boxes_up t p;
      emit t ~open_:(price t t.hi) ~close:(price t t.lo)
    end
  end
  else if t.up then begin
    if boxes_down t p > t.hi then begin
      t.hi <- boxes_down t p;
      set_close t (price t t.hi)
    end
    else if boxes_up t p <= t.hi -. float_of_int reversal then begin
      t.up <- false; t.hi <- t.hi -. 1.; t.lo <- boxes_up t p;
      emit t ~open_:(price t t.hi) ~close:(price t t.lo)
    end
  end
  else if boxes_up t p < t.lo then begin
    t.lo <- boxes_up t p;
    set_close t (price t t.lo)
  end
  else if boxes_down t p >= t.lo +. float_of_int reversal then begin
    t.up <- true; t.lo <- t.lo +. 1.; t.hi <- boxes_down t p;
    emit t ~open_:(price t t.lo) ~close:(price t t.hi)
  end

(* The last segment's thickness change, once it passes the previous shoulder
   (rising, thin) or waist (falling, thick). *)
let kagi_switch t =
  let i = Bars.length t.out - 1 in
  if Float.is_nan (Column.get t.k_switch i) then begin
    let c = Bars.close t.out i in
    if t.up && (not t.yang) && c > t.shoulder then begin
      Column.set t.k_switch i t.shoulder;
      t.yang <- true
    end
    else if (not t.up) && t.yang && c < t.waist then begin
      Column.set t.k_switch i t.waist;
      t.yang <- false
    end
  end

let kagi_segment t ~open_ ~close =
  emit t ~open_ ~close;
  let i = Bars.length t.out - 1 in
  Column.reserve t.k_thick (i + 1);
  Column.reserve t.k_switch (i + 1);
  Column.set t.k_thick i (if t.yang then 1. else 0.);
  Column.set t.k_switch i nan;
  kagi_switch t

let kagi t p =
  let n = Bars.length t.out in
  if n = 0 then begin
    if Float.is_nan t.first then t.first <- p
    else if Float.abs (p -. t.first) >= t.box then begin
      t.up <- p > t.first;
      t.yang <- t.up;
      t.shoulder <- t.first;
      t.waist <- t.first;
      kagi_segment t ~open_:t.first ~close:p
    end
  end
  else begin
    let e = Bars.close t.out (n - 1) in
    if (t.up && p > e) || ((not t.up) && p < e) then begin
      set_close t p;
      kagi_switch t
    end
    else if Float.abs (p -. e) >= t.box then begin
      if t.up then t.shoulder <- e else t.waist <- e;
      t.up <- not t.up;
      kagi_segment t ~open_:e ~close:p
    end
  end

let observe t p =
  if Float.is_finite p then
  match t.kind with
  | (Renko | Point_figure) when not (Float.abs (p /. t.box) < 0x1p52) -> ()
  | Renko -> renko t p
  | Line_break -> line_break t p
  | Kagi -> kagi t p
  | Point_figure -> point_figure t p

(* ---- Following the source ---- *)

(* Average true range of the last 50 bars. *)
let atr b =
  let n = Bars.length b in
  let k = Int.min 50 (n - 1) in
  if k <= 0 then (if n > 0 then Bars.high b 0 -. Bars.low b 0 else 0.)
  else begin
    let s = ref 0. in
    for i = n - k to n - 1 do
      let pc = Bars.close b (i - 1) in
      s := !s +. Float.max (Bars.high b i -. Bars.low b i)
                   (Float.max (Float.abs (Bars.high b i -. pc)) (Float.abs (Bars.low b i -. pc)))
    done;
    !s /. float_of_int k
  end

let rebuild t b =
  t.src <- b;
  t.next <- 0;
  t.seen_i <- -1;
  t.out <- Bars.create ();
  t.first <- nan;
  t.k_thick <- Column.create ();
  t.k_switch <- Column.create ();
  let a = atr b in
  t.box <-
    (if t.fixed > 0. then t.fixed
     else match t.kind with
    | Renko -> Ticks.nice_step a
    | Point_figure -> Ticks.nice_step (a /. 2.)
    | Kagi -> Ticks.nice_step (2. *. a)
    | Line_break -> 0.)

(* Bar [i]'s volume not yet counted goes to the last brick. *)
let count_volume t b i =
  let v = Bars.volume b i in
  add_volume t (if i = t.seen_i then v -. t.seen_v else v);
  t.seen_i <- i;
  t.seen_v <- v

let sync t b =
  if b != t.src || Bars.origin b <> t.src_org || Bars.min_edit_since b t.src_ver < t.next then rebuild t b;
  let n = Bars.length b in
  for i = t.next to n - 2 do
    t.time <- Bars.time b i;
    observe t (Bars.close b i);
    count_volume t b i
  done;
  t.next <- Int.max t.next (n - 1);
  if n > 0 then begin
    t.time <- Bars.time b (n - 1);
    (* Line Break waits for the bar to close, volume included. *)
    if t.kind <> Line_break then begin
      observe t (Bars.close b (n - 1));
      count_volume t b (n - 1)
    end
  end;
  t.src_org <- Bars.origin b;
  t.src_ver <- Bars.version b
