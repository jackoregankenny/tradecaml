type quote = { mutable bid : int; ask : int }

let record r (q : quote) =
  Blind.Recorder.see r ~time:0 q
