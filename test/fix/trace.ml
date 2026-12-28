let run name seed (test : (int -> int) -> (string -> unit) -> unit) =
  let history = Queue.create () and step = ref 0 in
  let log line =
    incr step;
    Queue.add (Printf.sprintf "%d %s" !step line) history;
    if Queue.length history > 20 then ignore (Queue.take history)
  in
  let rng = Random.State.make [|seed|] in
  let draw n = Random.State.int rng n in
  try test draw log with exn ->
    Printf.eprintf "%s seed %d\n" name seed;
    Queue.iter (Printf.eprintf "  %s\n") history;
    raise exn

let equal label wanted got =
  if wanted <> got then
    Printf.ksprintf failwith "%s expected %d, got %d" label wanted got

let text label wanted got =
  if wanted <> got then
    Printf.ksprintf failwith "%s expected %S, got %S" label wanted got
