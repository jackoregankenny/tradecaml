open Pure

(* At [time], weight is the sum of decayed unit weights. The moments
   are normalised by it. Decay changes only the weight, so each update
   combines two populations: the old one and one point of weight 1. *)

type t = {
  half_life : float;
  mutable time : float;
  mutable weight : float;
  mutable x : float;
  mutable y : float;
  mutable xx : float;
  mutable yy : float;
  mutable xy : float;
}

let create ~half_life =
  if not Float.(is_finite half_life && half_life > 0.) then invalid_arg "Ewm.create: half_life";
  { half_life; time = neg_infinity; weight = 0.; x = nan; y = nan; xx = nan; yy = nan; xy = nan }

let[@zero_alloc] add_pair t ~at x y =
  let at = Float_u.to_float at and x = Float_u.to_float x and y = Float_u.to_float y in
  if not Float.(is_finite at && at >= t.time) then invalid_arg "Ewm: non-finite or decreasing time";
  if Float.is_finite x && Float.is_finite y then begin
    let old = t.weight *. exp (-. Float.log 2. *. ((at -. t.time) /. t.half_life)) in
    t.time <- at;
    t.weight <- old +. 1.;
    if Float.(old = 0.) then begin
      t.x <- x; t.y <- y;
      t.xx <- 0.; t.yy <- 0.; t.xy <- 0.
    end else begin
      (* Compute both fractions directly: 1 - a can round to zero. *)
      let a = 1. /. t.weight and b = old /. t.weight in
      let dx = x -. t.x and dy = y -. t.y in
      t.xx <- b *. (t.xx +. a *. dx *. dx);
      t.yy <- b *. (t.yy +. a *. dy *. dy);
      t.xy <- b *. (t.xy +. a *. dx *. dy);
      t.x <- (if Float.(old >= 1.) then t.x +. a *. dx else x -. b *. dx);
      t.y <- (if Float.(old >= 1.) then t.y +. a *. dy else y -. b *. dy)
    end
  end

let[@zero_alloc] add t ~at x = add_pair t ~at x x
let[@zero_alloc] mean t = Float_u.of_float t.x
let[@zero_alloc] mean_y t = Float_u.of_float t.y
let[@zero_alloc] variance t = Float_u.of_float t.xx
let[@zero_alloc] variance_y t = Float_u.of_float t.yy
let[@zero_alloc] covariance t = Float_u.of_float t.xy

let[@zero_alloc] correlation t =
  if Float.(t.xx > 0. && t.yy > 0. && is_finite t.xx && is_finite t.yy && is_finite t.xy) then
    Float_u.of_float (Float.max (-1.) (Float.min 1. (t.xy /. sqrt t.xx /. sqrt t.yy)))
  else Float_u.of_float nan
