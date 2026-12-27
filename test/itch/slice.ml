(* Keep a few stocks out of a whole day, streamed:

     gunzip -c day.gz | slice.exe out.itch TSLA AAPL SPY

   Keeps every message for those stocks and the system events, in order. *)

let () =
  let out = Sys.argv.(1) and symbols = Array.to_list (Array.sub Sys.argv 2 (Array.length Sys.argv - 2)) in
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 65537 and frame = Bytes.create 65537 in
  let m = Itch.create data and keep = Array.make 65536 false and kept = ref 0 and read = ref 0 in
  set_binary_mode_in stdin true;
  Out_channel.with_open_bin out (fun oc ->
      try
        while true do
          really_input stdin frame 0 2;
          let n = 2 + Bytes.get_uint16_be frame 0 in
          really_input stdin frame 2 (n - 2);
          for i = 0 to n - 1 do data.{i} <- Bytes.get frame i done;
          (match Itch.decode m ~off:0 with Message -> () | _ -> failwith (Printf.sprintf "bad message %d" !read));
          incr read;
          let l = Itch.locate m in
          if Itch.kind m = 'R' then keep.(l) <- List.mem (String.trim (String.init 8 (Itch.stock m))) symbols;
          if Itch.kind m = 'S' || keep.(l) then (output oc frame 0 n; incr kept)
        done
      with End_of_file -> ());
  Printf.printf "kept %d of %d messages, to %.2f h\n" !kept !read (float (Itch.timestamp m) /. 3.6e12)
