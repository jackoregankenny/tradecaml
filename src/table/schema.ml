type field = Num of int | Str of int

type kind =
  | Text
  | Number of { decimals : int }
  | Price of { tick : float }
  | Change of { decimals : int }
  | Bar
  | Spark
  | Custom of string

type column = { name : string; kind : kind; field : field; width : int }

type pred =
  | Eq of float
  | Lt of float
  | Gt of float
  | Between of float * float
  | One_of of float array
  | Is of string
  | Any_of of string array
  | Contains of string

type dir = Asc | Desc
type agg = Sum | Mean | Wmean of int | Min | Max | Count | Last
type pin = Unpinned | Left | Right

let is_num c = match c.field with Num _ -> true | Str _ -> false

let pred_fits c = function
  | Eq _ | Lt _ | Gt _ | Between _ | One_of _ -> is_num c
  | Is _ | Any_of _ | Contains _ -> not (is_num c)

let agg_fits cols c = function
  | Count | Last -> true
  | Wmean w -> is_num cols.(c) && w >= 0 && w < Array.length cols && is_num cols.(w)
  | Sum | Mean | Min | Max -> is_num cols.(c)

let column ?(width = 10) name kind field = { name; kind; field; width }

let check ~nums ~texts c =
  let ok_field = match c.field with Num f -> f >= 0 && f < nums | Str f -> f >= 0 && f < texts in
  let ok_kind = match c.kind with Text -> not (is_num c) | Custom _ -> true | _ -> is_num c in
  if not (ok_field && ok_kind) then invalid_arg ("Schema.check: column " ^ c.name)

(* The fewest decimals that write the tick exactly (0.25 -> 2), up to nine. *)
let tick_decimals tick =
  let rec go d =
    let x = tick *. (10. ** Float.of_int d) in
    if d >= 9 || Float.abs (x -. Float.round x) <= 1e-9 *. x then d else go (d + 1)
  in
  if tick > 0. then go 0 else 0

let fixed ~plain d v = if plain then Scale.Text.fixed d v else Scale.Text.number ~decimals:d v

let format ~plain kind v =
  if Float.is_nan v then ""
  else
    match kind with
    | Number { decimals } -> fixed ~plain decimals v
    | Price { tick } -> fixed ~plain (tick_decimals tick) (if tick > 0. then Float.round (v /. tick) *. tick else v)
    | Change { decimals } -> (if v > 0. then "+" else "") ^ fixed ~plain decimals v
    | Text | Bar | Spark | Custom _ -> Scale.Text.exact v
