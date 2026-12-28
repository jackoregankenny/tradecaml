open Check
open Peer
open Trace

(* Whether what comes after might still be inside a data field. *)
let has_data s =
  let tags = List.concat_map (fun (length, data) -> [length; data]) Peer.data in
  String.split_on_char '\001' s |> List.exists (fun field ->
    match String.index_opt field '=' with
    | None -> false
    | Some i ->
        match decimal (String.sub field 0 i) with
        | exception Failure _ -> false
        | tag -> List.mem tag tags)

let trial ((_,v) as version) accepted seed =
  run "noise" seed (fun draw log ->
      let s = ref (ready version accepted) in
      for i = 1 to 100 do
        let n = S.expected !s in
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
        feed ~chunk:(1 + draw 90) !s (bad ^ "\001" ^ good) (fun m ->
            incr count;
            text "following" id (M.string m 11));
        if has_data bad then begin
          equal "deliveries" 0 !count;
          equal "expected" n (S.expected !s);
          check_stop !s (one !s);
          s := ready version accepted
        end else begin
          equal "deliveries" 1 !count;
          equal "expected" (n+1) (S.expected !s);
          assert (S.state !s = Ready && S.unsent !s = 0)
        end
      done)
