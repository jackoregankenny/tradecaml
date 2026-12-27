(* Reopenings checked with hindsight of our own. Stock must say what filled as
   the messages arrive. Here the whole day is known, so an order reported sold
   after a print is known to have been sold in it, and answers are checked
   against prices and orders rather than against another follower.

   - Placed in the halt, a ghost better than the clearing price fills by the
     print, and a worse one is still waiting then.
   - Until the last late report, a ghost that fills or could have traded at
     once needs a reason: an ordinary trade on its side at a worse price, or at
     its own by an order entered later, or an order opposite that the auction
     did not take.
   - Once the reports are in and nothing that was priced through the print is
     left, trading is back: a ghost could trade at once exactly if an order
     opposite would meet it.

   It does take from Nasdaq's specification that an auction's executions are
   the non-printable ones at its price. *)

module Ints = Map.Make (Int)

type order = { buy : bool; price : int; qty : int }

type event =
  | Show of int * order
  | Trade of { id : int; at : int; qty : int; bulk : bool }
  | Reduce of int * int
  | Remove of int
  | Replace of int * int * int * int
  | Print of int  (* a halted stock's cross *)
  | Trading of bool  (* by the trading action *)
  | Running of bool  (* by the operational halt *)
  | Other

let read m =
  let open Itch in
  match kind m with
  | 'A' | 'F' -> Show (order_id m, { buy = side m = 'B'; price = price m; qty = qty m })
  | 'E' -> Trade { id = order_id m; at = min_int; qty = qty m; bulk = false }
  | 'C' -> Trade { id = order_id m; at = price m; qty = qty m; bulk = printable m = 'N' }
  | 'X' -> Reduce (order_id m, qty m)
  | 'D' -> Remove (order_id m)
  | 'U' -> Replace (order_id m, new_id m, qty m, price m)
  | 'Q' when cross_type m = 'H' && qty m > 0 -> Print (price m)
  | 'H' -> Trading (trading_state m = 'T')
  | 'h' when halt_market m = 'Q' -> Running (halt_action m = 'T')
  | _ -> Other

let less id qty live =
  Ints.update id (fun o -> let o = Option.get o in if o.qty = qty then None else Some { o with qty = o.qty - qty }) live

let step live = function
  | Show (id, o) -> Ints.add id o live
  | Trade { id; qty; _ } | Reduce (id, qty) -> less id qty live
  | Remove id -> Ints.remove id live
  | Replace (id, id', qty, price) -> Ints.add id' { (Ints.find id live) with qty; price } (Ints.remove id live)
  | Print _ | Trading _ | Running _ | Other -> live

(* How long after the last report to look at trading. *)
let after = 20

(* The number of reopenings checked, and of ghosts that met an order at the
   clearing price before the report that the auction had taken it. Stock cannot
   know: some orders there trade and some do not. *)
let check h ~tick events =
  let n = Array.length events and prints = ref 0 and met = ref 0 in
  if Array.exists (function Print _ -> true | _ -> false) events then begin
    let live = Array.make n Ints.empty and newest = Array.make n min_int and halted = Array.make n true in
    let trading = ref false and running = ref true in
    Array.iteri (fun i e ->
        let before = if i = 0 then Ints.empty else live.(i - 1) in
        live.(i) <- step before e;
        newest.(i) <-
          Int.max (if i = 0 then min_int else newest.(i - 1))
            (match e with Show (id, _) | Replace (_, id, _, _) -> id | _ -> min_int);
        (match e with Trading on -> trading := on | Running on -> running := on | _ -> ());
        halted.(i) <- not (!trading && !running)) events;
    let maker i id = Ints.find id live.(i - 1) in
    let auction q p =
      incr prints;
      let sold = ref Ints.empty and last = ref q and i = ref (q + 1) in
      while !i < n && (match events.(!i) with Print _ | Trading false | Running false -> false | _ -> true) do
        (match events.(!i) with
         | Trade { id; at; bulk = true; _ } when at = p && Ints.mem id live.(q) ->
             let o = maker !i id in
             if o.price = p || o.buy = (o.price > p) then (sold := Ints.add id () !sold; last := !i)
         | _ -> ());
        incr i
      done;
      let start = ref q in
      while !start > 0 && halted.(!start - 1) do decr start done;
      (* Whether a ghost buying or selling at [price] had cause to fill at [e]. *)
      let willing ~buy ~price o = o.buy <> buy && if buy then o.price <= price else o.price >= price in
      let cause e ~placed ~buy ~price =
        let willing = willing ~buy ~price in
        (match events.(e) with
         | Trade { id; at; bulk; _ } when not (bulk && Ints.mem id !sold) ->
             let o = maker e id in
             let at = if at = min_int then o.price else at in
             o.buy = buy && ((if buy then at < price else at > price) || (at = price && o.price = at && id > newest.(placed)))
         | _ -> false)
        || Ints.exists (fun id o -> willing o && not (Ints.mem id !sold)) live.(e)
        || (Ints.exists (fun _ o -> willing o && o.price = p) live.(e) && (incr met; true))
      in
      for at = !start to !last do
        for d = -30 to 30 do
          let ticks = (p / tick) + d in
          List.iter (fun side ->
              let buy = side = Hindsight.Buy and price = ticks * tick in
              let e = Hindsight.fill h ~at ~side ~price:ticks in
              let wrong why =
                failwith (Printf.sprintf "reopening at %d, event %d of %d..%d: a %s at %d after event %d, filled at %d, %s"
                            p q !start !last (if buy then "buy" else "sell") price at e why)
              in
              if at < q && price <> p && (e <= q) <> (buy = (price > p)) then wrong "against the clearing price";
              let now = e = Hindsight.marketable in
              let e = if now then at else e in
              (* At the price itself a late report may fill those ahead. *)
              if (at >= q || price <> p) && (e > q || (now && e = q)) && e <= !last
                 && not (cause e ~placed:at ~buy ~price) then wrong "with nothing there to fill it")
            [ Hindsight.Buy; Sell ]
        done
      done;
      (* The first ordinary message that finds the auction settled. *)
      let left e = Ints.exists (fun id o -> o.price <> p && o.buy = (o.price > p) && Ints.mem id live.(q)) live.(e) in
      let ordinary = function Show _ | Reduce _ | Remove _ | Replace _ | Trade { bulk = false; _ } -> true | _ -> false in
      let open_ e = e < n && not halted.(e) in
      let back = ref (!last + 1) in
      while open_ !back && not (ordinary events.(!back) && not (left !back)) do incr back done;
      let e = ref !back in
      while open_ !e && !e < !back + after do
        for d = -30 to 30 do
          let ticks = (p / tick) + d in
          List.iter (fun side ->
              let now = Hindsight.fill h ~at:!e ~side ~price:ticks = Hindsight.marketable in
              if now <> Ints.exists (fun _ o -> willing ~buy:(side = Hindsight.Buy) ~price:(ticks * tick) o) live.(!e) then
                failwith (Printf.sprintf "reopening at %d, event %d: at event %d a price of %d is %smarketable" p q !e
                            (ticks * tick) (if now then "" else "not ")))
            [ Hindsight.Buy; Sell ]
        done;
        incr e
      done
    in
    Array.iteri (fun q -> function Print p when halted.(q) -> auction q p | _ -> ()) events
  end;
  !prints, !met
