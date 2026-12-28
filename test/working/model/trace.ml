open Working

let side = function Buy -> "buy" | Sell -> "sell"
let action = function New -> "new" | Move -> "move" | Reduce -> "reduce" | Cancel -> "cancel"

let message (id, a, s, p, n) =
  Printf.sprintf "%s %d %s %d total %d" (action a) id (side s) p n

let run name seed (test : (int -> int) -> (string -> unit) -> unit) =
  let history = Queue.create () and step = ref 0 in
  let log line =
    incr step;
    Queue.add (Printf.sprintf "%d %s" !step line) history;
    if Queue.length history > 32 then ignore (Queue.take history)
  in
  let rng = Random.State.make [| seed |] in
  let draw n = Random.State.int rng n in
  try test draw log with exn ->
    Printf.eprintf "%s seed %d\n" name seed;
    Queue.iter (Printf.eprintf "  %s\n") history;
    raise exn

let equal label expected actual =
  if expected <> actual then
    Printf.ksprintf failwith "%s expected %d, got %d" label expected actual
