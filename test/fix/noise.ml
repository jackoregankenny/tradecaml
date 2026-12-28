open Check
open Peer
open Trace

let trial ((_,v) as version) accepted seed =
  run "noise" seed (fun draw log ->
      let s = ready version accepted in
      for i = 1 to 100 do
        let n = S.expected s in
        let original = message v n "D" [11,"damaged";55,"ABC";38,"100"] in
        let bytes = String.init (draw 250) (fun _ -> Char.chr (draw 256)) in
        let bad = match draw 6 with
          | 0 -> bytes
          | 1 -> wire "8=FIX.4.4|9=90000|35=D|" ^ bytes
          | 2 -> String.sub original 0 (draw (String.length original - 1))
          | 3 -> frame ~length:(200 + draw 900000) v (fields (header n "D"))
          | _ ->
              let pos = draw (String.length original) in
              let mask = 1 + draw 255 in
              String.mapi (fun j c -> if j = pos then Char.chr (Char.code c lxor mask) else c) original
        in
        let id = string_of_int i in
        let good = message v n "D" [11,id] in
        let count = ref 0 in
        log (Printf.sprintf "%d %S" n (show bad));
        feed ~chunk:(1 + draw 90) s (bad ^ "\001" ^ good) (fun m ->
            incr count;
            text "following" id (M.string m 11));
        equal "deliveries" 1 !count;
        equal "expected" (n+1) (S.expected s);
        assert (S.state s = Ready && S.unsent s = 0)
      done)
