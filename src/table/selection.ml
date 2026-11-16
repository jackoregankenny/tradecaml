type range = { ea : int; eb : int; ca : int; cb : int }
type t = { mutable ranges : range list }

let create () = { ranges = [] }
let add t ea eb ca cb = t.ranges <- { ea; eb; ca; cb } :: t.ranges
let clear t = t.ranges <- []

let span ~find ~shown ~width r =
  let pa = find r.ea and pb = find r.eb in
  let qa, qb = if r.ca < 0 then (0, width - 1) else (shown r.ca, shown r.cb) in
  if pa < 0 || pb < 0 || qa < 0 || qb < 0 then None
  else Some (Int.min pa pb, Int.max pa pb, Int.min qa qb, Int.max qa qb)

let spans t ~find ~shown ~width = List.filter_map (span ~find ~shown ~width) t.ranges
