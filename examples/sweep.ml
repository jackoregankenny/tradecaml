(* Choose a market maker on the morning of a real day, then test the one chosen
   on the afternoon, once.

     scripts/build.sh ./examples/sweep.exe
     _build/default/examples/sweep.exe data/itch/busy.itch AAPL SPY

   src/itch/README.md says how to get the file. *)
type seen = { bid : int; ask : int; bid_size : int; ask_size : int }

let closed = { bid = Blind.no_bid; ask = Blind.no_ask; bid_size = 0; ask_size = 0 }

type rule = { levels : int; size : int; limit : int; back : int; thin : int; lean : int }

(* Rest [size] shares at each of [levels] prices a cent apart, the first [back]
   cents behind the best, never holding more than [limit] times that either way.
   A queue much shorter than the one opposite is about to go, so stay out while
   the best is under [thin] percent of it, or more by [lean] for each [size]
   held. *)
let maker { levels; size; limit; back; thin; lean } =
  let open Pure in
  Blind.ladder ~start:(fun () -> ()) (fun () past quotes ->
    let { bid; ask; bid_size; ask_size } = Blind.Past.seen past in
    let held = Blind.Past.position past / size in
    let thick queue other held = queue > 0 && 100 * queue >= (thin + (lean * held)) * other in
    Blind.Quotes.limit quotes (limit * size);
    for i = back to back + levels - 1 do
      if thick bid_size ask_size held then Blind.Quotes.bid quotes ~price:(bid - i) ~lots:size;
      if thick ask_size bid_size (-held) then Blind.Quotes.ask quotes ~price:(ask + i) ~lots:size
    done)

let rules =
  let ( let* ) xs f = List.concat_map f xs in
  Array.of_list
    (let* levels = [ 1; 3 ] in
     let* size = [ 100; 1_000 ] in
     let* limit = [ 1; 3; 10 ] in
     let* back = [ 0; 1; 2 ] in
     let* lean = [ 0; 5; 20 ] in
     let* thin = [ 0; 20; 60; 100; 200 ] in
     [ { levels; size; limit; back; thin; lean } ])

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

(* In cents a share: pay to take, earn a rebate for resting. Yours depend on
   the exchange and on how much you trade. *)
let profit = Blind.(Result.profit ~make:(Fee.per_lot (-0.20)) ~take:(Fee.per_lot 0.30))

(* The most profitable of those that traded enough to mean something. *)
let choose results =
  Array.fold_left (fun best ((_, r) as this) ->
    match best with
    | _ when r.Blind.Result.trades < 50 -> best
    | Some (_, b) when profit b >= profit r -> best
    | _ -> Some this) None results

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
      let report part (r : Blind.Result.t) =
        Printf.printf "      %-9s %+9.2f dollars, %+9.2f before fees, %d shares in %d trades\n%!" part
          (profit r /. 100.) (float_of_int (Blind.Result.worth r) /. 100.) (r.bought + r.sold) r.trades
      in
      Printf.printf "      chosen: levels %d, size %d, limit %d, back %d, thin %d, lean %d\n"
        rule.levels rule.size rule.limit rule.back rule.thin rule.lean;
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
