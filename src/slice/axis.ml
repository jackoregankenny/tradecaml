(* Primitives, as in [Cal.Frozen]: linking Stdlib_stable adds 17 KB to the
   browser bundle. Freeze only a fresh copy. *)
external freeze : ('a : value mod separable). 'a array -> 'a iarray @@ portable = "%array_to_iarray"
external get : ('a : value mod separable). 'a iarray -> int -> 'a @@ portable = "%array_safe_get"

type shape =
  | Linear of { lo : float; hi : float; edges : float iarray }
  | Cuts of float iarray
  | Names of string iarray

(* [gap] is the least distance between two edges, to know how many decimals
   tell them apart. *)
type t = { bins : int; unit : string; gap : float; shape : shape }

let check_bins bins =
  if bins < 1 || bins > 255 then invalid_arg "Axis: need 1 to 255 bars"

let make ?(gap = Float.infinity) bins shape =
  check_bins bins;
  { bins; unit = ""; gap; shape }

let linear ~lo ~hi ~bins =
  check_bins bins;
  if not (Float.is_finite lo && Float.is_finite hi && lo < hi) then invalid_arg "Axis.linear: bad range";
  (* Multiply before dividing where possible, to preserve subnormal spans.
     If even the span overflows, the endpoints have opposite signs. *)
  let span = hi -. lo and n = Float.of_int bins in
  let edge k =
    let i = Float.of_int (k + 1) in
    let part = span *. i in
    if Float.is_finite part then lo +. (part /. n)
    else if Float.is_finite span then lo +. (span *. (i /. n))
    else (lo *. ((n -. i) /. n)) +. (hi *. (i /. n))
  in
  let edges = freeze (Array.init (bins - 1) edge) in
  make bins (Linear { lo; hi; edges }) ~gap:((hi /. n) -. (lo /. n))

let cuts edges =
  Array.iteri (fun i edge ->
      if not (Float.is_finite edge && (i = 0 || edges.(i - 1) < edge)) then
        invalid_arg "Axis.cuts: edges must be finite and increasing")
    edges;
  let gap = ref Float.infinity in
  for i = 1 to Array.length edges - 1 do gap := Float.min !gap (edges.(i) -. edges.(i - 1)) done;
  make (Array.length edges + 1) (Cuts (freeze (Array.copy edges))) ~gap:!gap

let names names = make (Array.length names) (Names (freeze (Array.copy names)))
let with_unit unit t = { t with unit }
let bins t = t.bins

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
    | Linear { lo; hi; edges } ->
      if v < lo then 0
      else if v >= hi then t.bins - 1
      else begin
        let span = hi -. lo in
        let fraction =
          if Float.is_finite span then (v -. lo) /. span
          else ((v *. 0.5) -. (lo *. 0.5)) /. ((hi *. 0.5) -. (lo *. 0.5))
        in
        let i = Int.min (t.bins - 1) (Float.to_int (fraction *. Float.of_int t.bins)) in
        (* Rounding may put several edges at the same float. Resolve ties
           with the very edges returned to callers, in at most eight tests. *)
        if i > 0 && v < get edges (i - 1) then below edges v 0 (i - 1)
        else if i < t.bins - 1 && v >= get edges i then below edges v (i + 1) (t.bins - 1)
        else i
      end

let check t i = if i < 0 || i >= t.bins then invalid_arg "Axis: no such bar"

let low t i =
  check t i;
  match t.shape with
  | Linear { lo; edges; _ } -> if i = 0 then lo else get edges (i - 1)
  | Cuts edges -> if i = 0 then Float.neg_infinity else get edges (i - 1)
  | Names _ -> Float.of_int i

let high t i =
  check t i;
  match t.shape with
  | Linear { hi; edges; _ } -> if i = t.bins - 1 then hi else get edges i
  | Cuts edges -> if i = t.bins - 1 then Float.infinity else get edges i
  | Names _ -> Float.of_int (i + 1)

(* The fewest decimals that give [v] to nine figures or so, and closely
   enough to tell it from the next edge. Without such a number, one third
   say, six decimals will do if the edges are further apart than that.
   Past what [Text.fixed] can write, 1e-12 is easier to read anyway. *)
let number t v =
  let slack = Float.min (1e-9 *. Float.abs v) (0.001 *. t.gap) in
  let rec go decimals scale =
    if Float.abs ((Float.round (v *. scale) /. scale) -. v) <= slack
       || (decimals >= 6 && 1. <= 0.01 *. t.gap *. scale) then Scale.Text.fixed decimals v
    else if decimals = 9 then string_of_float v
    else go (decimals + 1) (scale *. 10.)
  in
  if Float.abs v < 1e15 then go 0 1. else string_of_float v

let span t ~first ~last =
  if last < first then invalid_arg "Axis.span: bad range";
  check t first;
  check t last;
  match t.shape with
  | Names names -> if first = last then get names first else get names first ^ " to " ^ get names last
  | Linear _ | Cuts _ ->
    let low = low t first and high = high t last in
    if low = Float.neg_infinity && high = Float.infinity then "any"
    else if low = Float.neg_infinity then "under " ^ number t high ^ t.unit
    else if high = Float.infinity then number t low ^ t.unit ^ " or more"
    else number t low ^ " to " ^ number t high ^ t.unit

let label t i = span t ~first:i ~last:i

let edge t i =
  if i < 0 || i > t.bins then invalid_arg "Axis: no such edge";
  match t.shape with
  | Names _ -> ""
  | Linear _ | Cuts _ ->
    let v = if i = t.bins then high t (i - 1) else low t i in
    if Float.is_finite v then number t v ^ t.unit else ""
