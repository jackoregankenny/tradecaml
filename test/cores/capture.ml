let sum xs =
  let total = ref 0 in
  Cores.map ~cores:2 (fun x -> total := !total + x) xs
