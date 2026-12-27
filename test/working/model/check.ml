let () =
  for seed = 1 to 120 do
    Compare_orders.trial seed;
    Laws.trial ~ladder:true seed;
    Laws.trial ~ladder:false seed
  done
