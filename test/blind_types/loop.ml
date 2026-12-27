let sweep r strategy =
  let #(_, day) = Blind.split r ~from:0 in
  for delay = 0 to 10 do
    ignore (Blind.test day ~delay ~post_only:true strategy)
  done
