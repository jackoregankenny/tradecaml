let evaluate r strategy =
  let #(morning, afternoon) = Blind.split r ~from:100 in
  let run delay = Blind.run morning ~delay ~post_only:true strategy in
  let fast = run 0 and slow = run 1 in
  let test = Blind.test afternoon ~delay:1 ~post_only:true in
  fast, slow, test strategy
