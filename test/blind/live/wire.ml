open Working

type event =
  | Step of int * int * int
  | Send of int * action * side * int * int
  | Accept of int * int * int
  | Fill of int * int * int
  | Close of int

let events : event list Atomic.t = Atomic.make []
let record event = Atomic.set events (event :: Atomic.get events)
let read () = List.rev (Atomic.exchange events [])

let update w ~limit =
  Working.update w ~limit;
  record (Step (position w, cash w, unsent w))

let take w =
  let #{ id; action; side; price; total } as m = Working.take w in
  record (Send (id, action, side, price, total));
  m

let accepted w id ~price ~left =
  record (Accept (id, price, left));
  Working.accepted w id ~price ~left

let filled w id ~price ~lots =
  record (Fill (id, price, lots));
  Working.filled w id ~price ~lots

let closed w id =
  record (Close id);
  Working.closed w id
