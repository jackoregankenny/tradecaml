(* A Feed.t over Binance's public market data (data-api.binance.vision and
   data-stream.binance.vision): no key, and the browser may call it directly.
   Real data for the demo and gallery only; the libraries don't know about it.

   History is 1,000 candles a request, paged backwards until the session's
   page is full. Live data is the aggregated-trade stream, whose trades carry
   their aggressor side ([on_trade] gets it; the feed's [trade] doesn't). *)

open Tradecaml
open Tradecaml_web

let rest = "https://data-api.binance.vision/api/v3/"
let stream = "wss://data-stream.binance.vision/ws/"

let symbols =
  [ { Feed.name = "BTCUSDT"; description = "Bitcoin / Tether" };
    { name = "ETHUSDT"; description = "Ether / Tether" };
    { name = "SOLUSDT"; description = "Solana / Tether" } ]

let interval_code i =
  match int_of_float (Interval.seconds i) with
  | 60 -> "1m" | 300 -> "5m" | 900 -> "15m" | 1800 -> "30m" | 3600 -> "1h"
  | 14400 -> "4h" | 86400 -> "1d" | 604800 -> "1w"
  | _ -> "1m"

(* Binance sends prices and sizes as strings. *)
let num v = Jsx.to_float (Jsx.fun_call (Jsx.get Jsx.global "Number") [| v |])
let nth a i = Jsx.get a (string_of_int i)

let get_json url k =
  let p = Jsx.call Jsx.window "fetch" [| Jsx.str url |] in
  let p = Jsx.call p "then" [| Jsx.fn2 (fun r _ -> Jsx.call r "json" [||]) |] in
  ignore (Jsx.call p "then" [| Jsx.fn1 k |])

(* Candles [[openTime, open, high, low, close, volume, ...], ...], oldest first. *)
let bars_of rows =
  let n = Jsx.to_int (Jsx.get rows "length") in
  let col k = Float.Array.init n (fun i -> num (nth (nth rows i) k)) in
  Bars.of_arrays
    ~time:(Float.Array.map (fun ms -> ms /. 1000.) (col 0))
    ~open_:(col 1) ~high:(col 2) ~low:(col 3) ~close:(col 4) ~volume:(col 5)

let history ~symbol ~interval ~before ~count k =
  let rec page ~before ~left acc =
    let want = Int.min 1000 left in
    let url =
      rest ^ "klines?symbol=" ^ symbol ^ "&interval=" ^ interval_code interval ^ "&limit="
      ^ string_of_int want
      ^ if before < infinity then "&endTime=" ^ Printf.sprintf "%.0f" ((before *. 1000.) -. 1.) else ""
    in
    get_json url (fun rows ->
        let b = bars_of rows in
        let acc = match acc with None -> b | Some later -> (Bars.prepend later b; later) in
        let got = Bars.length b in
        (* A short page is the start of history. *)
        if got < want || got = left then k acc
        else page ~before:(Bars.first_time b) ~left:(left - got) (Some acc))
  in
  page ~before ~left:count None

let feed ?(on_trade = fun ~time:_ ~price:_ ~qty:_ ~buy:_ -> ()) () =
  let subscribe ~symbol ~interval:_ (live : Feed.live) =
    let ws = Jsx.new_ (Jsx.get Jsx.global "WebSocket")
        [| Jsx.str (stream ^ String.lowercase_ascii symbol ^ "@aggTrade") |] in
    Jsx.set ws "onmessage"
      (Jsx.fn1 (fun e ->
           let m = Jsx.call (Jsx.get Jsx.global "JSON") "parse" [| Jsx.get e "data" |] in
           let time = Jsx.fl m "T" /. 1000. and price = num (Jsx.get m "p") and qty = num (Jsx.get m "q") in
           (* m: the buyer was the resting order, so the seller hit it. *)
           on_trade ~time ~price ~qty ~buy:(not (Jsx.to_bool (Jsx.get m "m")));
           live.trade ~time ~price ~volume:qty));
    fun () -> ignore (Jsx.call ws "close" [||])
  in
  { Feed.symbols; history; subscribe }
