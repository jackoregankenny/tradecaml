let record r (book : Md.Depth.t) =
  Blind.Recorder.see r ~time:0 book
