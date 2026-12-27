(* How often does Stock misplace an order in its queue? It ranks by the numbers
   shown so far, so it misses an order already entered but not yet shown when a
   later one arrives.

     gunzip -c day.gz | unseen.exe SPY TSLA

   Numbers come from sequences shared by many stocks, so other stocks' numbers
   can give such an order away: it is below one shown anywhere before the
   stock's previous event. This says something only for a stock on the
   furthest-ahead sequence. Any other has nearly every number below that. *)

type stock = { name : string; mutable orders : int; mutable own : int; mutable before : int; mutable late : int; mutable unseen : int }

let () =
  let symbols = List.tl (Array.to_list Sys.argv) in
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 65537 and frame = Bytes.create 65537 in
  let m = Itch.create data and stocks = Array.make 65536 None and newest = ref 0 in
  let show s id =
    Option.iter (fun s ->
        s.orders <- s.orders + 1;
        if id < s.own then s.late <- s.late + 1 else if id < s.before then s.unseen <- s.unseen + 1;
        s.own <- Int.max s.own id) s;
    newest := Int.max !newest id
  in
  set_binary_mode_in stdin true;
  (try
     while true do
       really_input stdin frame 0 2;
       let n = 2 + Bytes.get_uint16_be frame 0 in
       really_input stdin frame 2 (n - 2);
       for i = 0 to n - 1 do data.{i} <- Bytes.get frame i done;
       (match Itch.decode m ~off:0 with Message -> () | _ -> failwith "bad message");
       let l = Itch.locate m in
       (match Itch.kind m with
        | 'R' ->
            let name = String.trim (String.init 8 (Itch.stock m)) in
            if List.mem name symbols then
              stocks.(l) <- Some { name; orders = 0; own = 0; before = 0; late = 0; unseen = 0 }
        | 'A' | 'F' -> show stocks.(l) (Itch.order_id m)
        | 'U' -> show stocks.(l) (Itch.new_id m)
        | _ -> ());
       Option.iter (fun s -> s.before <- !newest) stocks.(l)
     done
   with End_of_file -> ());
  Array.iter (Option.iter (fun s ->
      Printf.printf "%-8s %8d orders, %6d shown late and placed by number, %6d late but unseen (%.2f%%)\n" s.name s.orders
        s.late s.unseen (100. *. float s.unseen /. float (Int.max 1 s.orders)))) stocks
