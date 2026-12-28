(* Primitives, as in [Cal.Frozen]: linking Stdlib_stable adds 17 KB to the
   browser bundle. Freeze only a fresh copy. *)
external freeze : ('a : value mod separable). 'a array -> 'a iarray @@ portable = "%array_to_iarray"
external get : ('a : value mod separable). 'a iarray -> int -> 'a @@ portable = "%array_safe_get"

type shape =
  | Linear of { lo : float; hi : float }
  | Cuts of float iarray
  | Names of string iarray

type t = { bins : int; shape : shape }

let make bins shape =
  if bins < 1 || bins > 255 then invalid_arg "Axis: need 1 to 255 bars";
  { bins; shape }

let linear ~lo ~hi ~bins =
  if not (Float.is_finite lo && Float.is_finite (hi -. lo) && lo < hi) then invalid_arg "Axis.linear: bad range";
  make bins (Linear { lo; hi })

let cuts edges =
  Array.iteri (fun i edge ->
      if not (Float.is_finite edge && (i = 0 || edges.(i - 1) < edge)) then
        invalid_arg "Axis.cuts: edges must be finite and increasing")
    edges;
  make (Array.length edges + 1) (Cuts (freeze (Array.copy edges)))

let names names = make (Array.length names) (Names (freeze (Array.copy names)))
let bins t = t.bins

let edge ~lo ~hi ~bins i = if i = bins then hi else lo +. ((hi -. lo) *. Float.of_int i /. Float.of_int bins)

(* Bars whose lower edge is at or below [v]. *)
let rec below edges v a b =
  if a = b then a
  else
    let m = (a + b) / 2 in
    if get edges m <= v then below edges v (m + 1) b else below edges v a m

let bin t v =
  if Float.is_nan v then -1
  else
    match t.shape with
    | Cuts edges -> below edges v 0 (t.bins - 1)
    | Names _ -> if Float.is_integer v && v >= 0. && v < Float.of_int t.bins then Float.to_int v else -1
    | Linear { lo; hi } ->
      if v < lo then 0
      else if v >= hi then t.bins - 1
      else begin
        let i = Int.min (t.bins - 1) (Float.to_int ((v -. lo) /. (hi -. lo) *. Float.of_int t.bins)) in
        (* The division can land one bar out at an edge. *)
        if v < edge ~lo ~hi ~bins:t.bins i then i - 1
        else if v >= edge ~lo ~hi ~bins:t.bins (i + 1) then i + 1
        else i
      end

let check t i = if i < 0 || i >= t.bins then invalid_arg "Axis: no such bar"

let low t i =
  check t i;
  match t.shape with
  | Linear { lo; hi } -> edge ~lo ~hi ~bins:t.bins i
  | Cuts edges -> if i = 0 then Float.neg_infinity else get edges (i - 1)
  | Names _ -> Float.of_int i

let high t i =
  check t i;
  match t.shape with
  | Linear { lo; hi } -> edge ~lo ~hi ~bins:t.bins (i + 1)
  | Cuts edges -> if i = t.bins - 1 then Float.infinity else get edges i
  | Names _ -> Float.of_int (i + 1)

(* The fewest decimals that still tell [v] apart, to nine figures or so. *)
let number v =
  let rec go decimals =
    let scale = 10. ** Float.of_int decimals in
    if decimals = 6 || Float.abs ((Float.round (v *. scale) /. scale) -. v) <= 1e-9 *. Float.abs v then
      Scale.Text.fixed decimals v
    else go (decimals + 1)
  in
  go 0

let label t i =
  match t.shape with
  | Names names -> check t i; get names i
  | Linear _ | Cuts _ ->
    let low = low t i and high = high t i in
    if low = Float.neg_infinity && high = Float.infinity then "any"
    else if low = Float.neg_infinity then "under " ^ number high
    else if high = Float.infinity then number low ^ " or more"
    else number low ^ " – " ^ number high
