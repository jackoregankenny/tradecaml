(* Instruments: see the interface. *)

type t = { symbol : string; tick : float; lot : float; decimals : int }

(* Round-trip the label: a tolerance can round a tiny tick to zero
   or hide the fractional part of a large one. *)
let decimals_of step =
  let rec go d scale =
    if d = 12 || Float.round (step *. scale) /. scale = step then d else go (d + 1) (scale *. 10.)
  in
  go 0 1.

let make ?(lot = 1.) ?decimals ~symbol ~tick () =
  if not (tick > 0. && lot > 0. && Float.is_finite tick && Float.is_finite lot) then
    invalid_arg "Instrument.make: tick and lot must be positive and finite";
  { symbol; tick; lot; decimals = Option.value decimals ~default:(decimals_of tick) }

(* Depth's price limit, so anything converted here is a valid Depth price.
   Written [not (_ < limit)] so NaN fails too: int_of_float nan differs
   by architecture. *)
let limit = float_of_int ((max_int lsr 2) + 1)

let[@zero_alloc] [@inline] nearest x =
  let r = Float.round x in
  if not (Float.abs r < limit) then invalid_arg "Instrument: not finite or out of range";
  int_of_float r

let[@zero_alloc] [@inline] to_ticks t p = nearest (p /. t.tick)
let[@zero_alloc] [@inline] to_lots t s = nearest (s /. t.lot)
let[@inline] of_ticks t n = float_of_int n *. t.tick
let[@inline] of_lots t n = float_of_int n *. t.lot
