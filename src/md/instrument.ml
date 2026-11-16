(* Instruments: see the interface. *)

type t = { symbol : string; tick : float; lot : float; decimals : int; currency : string }

let decimals_of step =
  let d = ref 0 and s = ref step in
  (* Relative tolerance: 0.1 *. 10. is not exactly 1. *)
  while !d < 12 && Float.abs (!s -. Float.round !s) > 1e-9 *. Float.max 1. !s do
    incr d;
    s := !s *. 10.
  done;
  !d

let make ?(lot = 1.) ?decimals ?(currency = "") ~symbol ~tick () =
  if not (tick > 0.) then invalid_arg "Instrument.make: tick must be positive";
  if not (lot > 0.) then invalid_arg "Instrument.make: lot must be positive";
  let decimals = match decimals with Some d -> d | None -> decimals_of tick in
  { symbol; tick; lot; decimals; currency }

let[@inline] to_ticks t p = int_of_float (Float.round (p /. t.tick))
let[@inline] of_ticks t n = float_of_int n *. t.tick
let[@inline] to_lots t s = int_of_float (Float.round (s /. t.lot))
let[@inline] of_lots t n = float_of_int n *. t.lot
