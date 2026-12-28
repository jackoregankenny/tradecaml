(* Keep each stock's history, newest first. Value every lot separately
   against the prices at entry, at the end of its window and now. *)
type event =
  | Price of float * float
  | Trade of { time : float; lots : float; price : float; fee : float }
  | Carry of float

type t = { worth : float array; after : float; events : event list array }

let create ~after ~worth = { after; worth = Array.copy worth; events = Array.make (Array.length worth) [] }
let add t stock event = t.events.(stock) <- event :: t.events.(stock)

let rec price_at history deadline =
  match history with
  | [] -> 0.
  | Price (time, mid) :: _ when time <= deadline -> mid
  | _ :: rest -> price_at rest deadline

let accounts t stock =
  let history = t.events.(stock) and worth = t.worth.(stock) in
  let now = price_at history infinity in
  let rec first = function
    | [] -> 0.
    | Price (_, mid) :: _ -> mid
    | _ :: rest -> first rest
  in
  let events = List.rev history in
  let mid = ref (first events) and held = ref 0. and cash = ref 0. in
  let edge = ref 0. and after = ref 0. and holding = ref 0. and fees = ref 0. in
  let book lots price fee =
    held := !held +. lots;
    cash := !cash -. lots *. price *. worth -. fee
  in
  List.iter (function
      | Price (_, p) -> mid := p
      | Carry lots ->
        book lots !mid 0.;
        holding := !holding +. lots *. (now -. !mid) *. worth
      | Trade { time; lots; price; fee } ->
        book lots price fee;
        let mark = price_at history (time +. t.after) in
        edge := !edge +. lots *. (!mid -. price) *. worth;
        after := !after +. lots *. (mark -. !mid) *. worth;
        holding := !holding +. lots *. (now -. mark) *. worth;
        fees := !fees -. fee)
    events;
  !held, [| !edge; !after; !holding; !fees |], !cash +. !held *. now *. worth
