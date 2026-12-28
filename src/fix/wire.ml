type writer = { mutable bytes : bytes; mutable pos : int }
type message = {
  mutable buf : bytes; mutable fields : int array; mutable first : int; mutable stop : int;
  mutable kind : string; mutable seq : int; mutable sent : int; mutable again : bool;
}
