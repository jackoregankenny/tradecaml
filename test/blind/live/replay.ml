open Scenarios

let check seed ~delay ~post_only =
  let events = Market.generate seed in
  let r, data = Market.replay events in
  let first = 0 and stop = Array.length events in
  let strategy =
    if seed mod 5 = 0 then
      let _, _, steps = Simulator.run events ~first ~stop ~post_only ~delay (decide seed) in
      observer steps []
    else
      let _, _, steps = Simulator.run_ladder events ~first ~stop ~post_only ~delay (random_ladder seed) in
      ladder_observer steps []
  in
  ignore (Wire.read ());
  let result = Blind.run (Blind.finish r) ~delay ~post_only strategy in
  let wire = Wire.read () in
  let orders = Working.create () in
  let live = Blind.Live.start strategy orders ~limit:Working.no_limit in
  let i = ref 0 in
  List.iter (function
    | Wire.Step (position, cash, sent) ->
        assert (Working.unsent orders = 0);
        assert (Working.position orders = position && Working.cash orders = cash);
        let seen = data.(!i) in
        Blind.Live.see live ~time:seen.time seen;
        assert (Working.unsent orders = sent);
        incr i
    | Send (id, action, side, price, total) ->
        let #{ Working.id = who; action = what; side = s; price = p; total = n } = Working.take orders in
        assert ((who, what, s, p, n) = (id, action, side, price, total))
    | Accept (id, price, left) -> Working.accepted orders id ~price ~left
    | Fill (id, price, lots) -> Working.filled orders id ~price ~lots
    | Close id -> Working.closed orders id) wire;
  assert (!i = stop && Working.unsent orders = 0);
  assert (Working.position orders = Blind.Result.position result && Working.cash orders = result.cash)

let () =
  for seed = 1 to 100 do
    List.iter (fun delay ->
        check seed ~delay ~post_only:false;
        check seed ~delay ~post_only:true) [0; 5]
  done
