(* Instruments: see the interface. *)

type t = { symbol : string; tick : float; lot : float; decimals : int; currency : string }

(* Tolerance relative to the scaled step, because 0.1 *. 10. isn't exactly 1. *)
let is_whole x = Float.abs (x -. Float.round x) <= 1e-9 *. Float.max 1. x

let decimals_of step =
  let rec go d s = if d = 12 || is_whole s then d else go (d + 1) (s *. 10.) in
  go 0 step

let make ?(lot = 1.) ?decimals ?(currency = "") ~symbol ~tick () =
  if not (tick > 0. && lot > 0.) then invalid_arg "Instrument.make: tick and lot must be positive";
  { symbol; tick; lot; currency; decimals = Option.value decimals ~default:(decimals_of tick) }

let[@inline] nearest x = int_of_float (Float.round x)
let to_ticks t p = nearest (p /. t.tick)
let of_ticks t n = float_of_int n *. t.tick
let to_lots t s = nearest (s /. t.lot)
let of_lots t n = float_of_int n *. t.lot
