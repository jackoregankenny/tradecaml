open Tradecaml
module Ledger = Tradecaml.Profit.Ledger

(* One price a second across three stocks. Prices are in cents, lots
   are 100 shares, so a one-cent move makes a dollar per lot. *)
let session = 6 * 3600
let days = 5
let start = float (Ticks.days_of_civil 2026 3 2) *. 86400. +. 9.5 *. 3600.

let create curve =
  let ledger = Ledger.create ~after:5. ~worth:[| 1.; 1.; 1. |] in
  let prices = [| 12400.; 8300.; 21500. |] and after = Array.make 3 0. in
  let parts = Array.make 4 0. and rng = Gen.rng 708l in
  let chance p = Gen.next rng < p in
  fun rows ->
    let first = Tradecaml.Profit.Curve.length curve in
    for i = first to first + rows - 1 do
      let day = i / session and second = i mod session in
      let time = start +. float (day + 2 * (day / 5)) *. 86400. +. float second in
      let stock = i mod 3 in
      let held = Float_u.to_float (Ledger.position ledger ~stock) in
      (* On Wednesday a large seller trades with us before a slide.
         For the next hour the stock keeps falling while we hold it. *)
      let selling = day = 2 && stock = 0 && second >= 3600 && second < 7800 in
      let move = if chance 0.55 then 0. else if chance 0.5 then 1. else -1. in
      let slide = if selling && chance 0.17 then 1. else 0. in
      let mid = prices.(stock) +. move +. after.(stock) -. slide in
      prices.(stock) <- mid;
      Ledger.price ledger ~time ~stock mid;
      after.(stock) <- 0.;
      if i > 0 && chance 0.12 then begin
        let buy = if selling then true else chance (0.5 -. held /. 120.) in
        let side = if buy then 1. else -1. in
        if held *. side < 50. then begin
          Ledger.trade ledger ~time ~stock ~lots:(5. *. side) ~price:(mid -. side) ~fee:1.;
          if chance 0.42 then after.(stock) <- -.side
        end
      end;
      Ledger.read ledger parts;
      Tradecaml.Profit.Curve.record curve ~time parts
    done
