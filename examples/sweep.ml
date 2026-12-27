(* Choose a market maker on the morning of a real day, then test the one chosen
   on the afternoon, once.

     scripts/build.sh ./examples/sweep.exe
     _build/default/examples/sweep.exe data/itch/busy.itch AAPL SPY

   src/itch/README.md says how to get the file. Money is in cents, before fees. *)
type seen = { bid : int; ask : int; bid_size : int; ask_size : int }

let closed = { bid = Blind.no_bid; ask = Blind.no_ask; bid_size = 0; ask_size = 0 }

type rule = { limit : int; back : int; thin : int; lean : int }

(* Rest [back] cents behind the best prices, never holding more than [limit]
   either way. A queue much shorter than the one opposite is about to go, so
   stay out of those under [thin] percent of it, or more by [lean] for each
   share held. *)
let maker { limit; back; thin; lean } =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let open Blind.Past in
    let { bid = best_bid; ask = best_ask; bid_size; ask_size } = seen past in
    let held = position past in
    (* A cancelled order can still trade until the cancel arrives. Count it. *)
    let room held live quoting = held + live + (if quoting then 0 else 1) <= limit in
    let thick size other held = size > 0 && 100 * size >= (thin + (lean * held)) * other in
    let buy = thick bid_size ask_size held && room held (buying past) (bid past <> Blind.no_bid) in
    let sell = thick ask_size bid_size (-held) && room (-held) (selling past) (ask past <> Blind.no_ask) in
    #((if buy then best_bid - back else Blind.no_bid), if sell then best_ask + back else Blind.no_ask))

let rules =
  let ( let* ) xs f = List.concat_map f xs in
  Array.of_list
    (let* limit = [ 1; 3; 10 ] in
     let* back = [ 0; 1; 2 ] in
     let* lean = [ 0; 5; 20 ] in
     let* thin = [ 0; 10; 20; 40; 60; 80; 100; 150; 200; 300 ] in
     [ { limit; back; thin; lean } ])

let minute = 60_000_000_000
let clock h m = ((h * 60) + m) * minute
let opens = clock 9 30
let midday = clock 12 45
let closes = clock 16 0

(* One stock's day: every event, with the best prices and sizes after it. None
   if the file doesn't have the stock. *)
let record data name =
  let hindsight = Hindsight.create () in
  let recorder = Blind.Recorder.create hindsight in
  let stock = Itch.Stock.create ~tick:100 ~hindsight () in
  let look time =
    let book = Md.Orders.depth (Itch.Stock.book stock) in
    let bid = Md.Depth.best_bid book and ask = Md.Depth.best_ask book in
    if Itch.Stock.trading stock && time >= opens && bid > min_int && bid < ask && ask < max_int then
      { bid = bid / 100; ask = (ask + 99) / 100;
        bid_size = Md.Depth.size book Bid bid; ask_size = Md.Depth.size book Ask ask }
    else closed
  in
  let message = Itch.create data in
  let rec read off locate =
    if off = Bigarray.Array1.dim data then locate
    else
      match Itch.decode message ~off with
      | Message when Itch.timestamp message < closes ->
          let here = Itch.locate message in
          let named = Itch.kind message = 'R' && String.trim (String.init 8 (Itch.stock message)) = name in
          if here = locate && Itch.Stock.apply stock message then begin
            let time = Itch.timestamp message in
            Blind.Recorder.see recorder ~time (look time)
          end;
          read (Itch.next message) (if named then here else locate)
      | Message -> locate
      | _ -> failwith "not an ITCH file"
  in
  if read 0 (-1) < 0 then None else Some recorder

let trades (r : Blind.Result.t) = r.bought + r.sold

(* The most profitable of those that traded enough to mean something. *)
let choose results =
  let best = ref None in
  Array.iter (fun ((_, r) as this) ->
    match !best with
    | _ when trades r < 50 -> ()
    | Some (_, b) when Blind.Result.worth b >= Blind.Result.worth r -> ()
    | _ -> best := Some this) results;
  !best

let study name recorder =
  let #(morning, afternoon) = Blind.split recorder ~from:midday in
  let delay = 100_000 (* ns *) and cores = Cores.count () in
  let start = Unix.gettimeofday () in
  let try_out rule : rule * Blind.Result.t = rule, Blind.run morning ~delay ~post_only:true (maker rule) in
  let results = Cores.map ~cores try_out rules in
  Printf.printf "%-5s %d rules over %d events in %.2f s on %d cores\n" name (Array.length rules)
    (Blind.Day.length morning) (Unix.gettimeofday () -. start) cores;
  match choose results with
  | None -> print_endline "      none traded enough, so the afternoon stays sealed"
  | Some (rule, chosen) ->
      let verdict = Blind.test afternoon ~delay ~post_only:true (maker rule) in
      let report part r = Printf.printf "      %-9s %+6d cents on %d trades\n%!" part (Blind.Result.worth r) (trades r) in
      Printf.printf "      chosen: limit %d, back %d, thin %d, lean %d\n" rule.limit rule.back rule.thin rule.lean;
      report "morning" chosen;
      report "afternoon" verdict

let () =
  match Array.to_list Sys.argv with
  | _ :: file :: (_ :: _ as names) ->
      let data =
        In_channel.with_open_bin file (fun ic ->
          Unix.map_file (Unix.descr_of_in_channel ic) Char C_layout false [| -1 |] |> Bigarray.array1_of_genarray)
      in
      List.iter (fun name ->
        match record data name with
        | None -> Printf.printf "%-5s is not in this file\n" name
        | Some recorder -> study name recorder) names
  | _ -> prerr_endline "usage: sweep.exe FILE STOCK..."
