let compare_delays r strategy =
  let #(_, afternoon) = Blind.split r ~from:0 in
  let run ?(day = afternoon) delay = Blind.test day ~delay ~post_only:true strategy in
  run 0, run 1
