let compare_delays r strategy =
  let #(_, day) = Blind.split r ~from:0 in
  let fast = Blind.test day ~delay:0 ~post_only:true strategy in
  let slow = Blind.test day ~delay:1 ~post_only:true strategy in
  fast, slow
