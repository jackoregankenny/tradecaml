type fields = (int * string) list

let data =
  [90,91; 93,89; 95,96; 212,213; 348,349; 350,351; 352,353; 354,355;
   356,357; 358,359; 360,361; 362,363; 364,365; 445,446; 618,619; 621,622;
   1184,1185; 1397,1398; 1468,1469; 1525,1527; 1578,1579; 1664,1665;
   1678,1697; 1734,1735; 1736,1737; 1749,1750; 2070,2071; 2072,2073;
   2074,2075; 2076,2077; 2111,2112]

let number tag n = tag, string_of_int n
let get m tag = List.assoc tag m
let int m tag = int_of_string (get m tag)
let yes m tag = List.assoc_opt tag m = Some "Y"
let show = String.map (function '\001' -> '|' | c -> c)
let wire = String.map (function '|' -> '\001' | c -> c)
let fields m = String.concat "" (List.map (fun (t, v) -> Printf.sprintf "%d=%s\001" t v) m)

let checksum s =
  String.fold_left (fun sum byte -> sum + Char.code byte) 0 s mod 256

let seal s = s ^ Printf.sprintf "10=%03d\001" (checksum s)
let frame ?length version body =
  let n = Option.value length ~default:(String.length body) in
  seal (fields [8,version; number 9 n] ^ body)
let encode version m = frame version (fields m)

let decimal s =
  if s = "" || not (String.for_all (function '0'..'9' -> true | _ -> false) s)
  then failwith ("bad number " ^ s);
  int_of_string s

(* Read the fields first. Only then consult BodyLength. *)
let decode s =
  let field pos count =
    let eq = String.index_from s pos '=' in
    let tag = decimal (String.sub s pos (eq - pos)) in
    let start = eq + 1 in
    let stop = match count with
      | Some (t, n) when t = tag -> start + n
      | _ -> String.index_from s start '\001'
    in
    if tag = 0 || stop = start || s.[stop] <> '\001' then failwith "bad field";
    (tag, String.sub s start (stop - start)), stop + 1
  in
  let rec messages start acc =
    if start = String.length s then List.rev acc
    else
      let (a, version), p = field start None in
      let (b, len), body = field p None in
      let rec read pos count acc =
        let ((tag, value) as f), after = field pos count in
        if tag = 10 then begin
          if pos - body <> decimal len || String.length value <> 3 ||
             checksum (String.sub s start (pos - start)) <> decimal value
          then failwith ("bad length or checksum " ^ show s);
          List.rev acc, after
        end else
          let count = Option.map (fun t -> t, decimal value) (List.assoc_opt tag data) in
          read after count (f :: acc)
      in
      let m, after = read body None [] in
      if a <> 8 || b <> 9 || fst (List.hd m) <> 35 then failwith "bad header";
      messages after ((version,m) :: acc)
  in
  messages 0 []

let second = 1_000_000_000
let stamp = "19700101-00:00:00.000"
let logon ?(reset=false) version seconds =
  [98,"0"; number 108 seconds] @ (if reset then [141,"Y"] else []) @
  (if version = "FIXT.1.1" then [1137,"9"] else [])

let header ?(time=stamp) n kind =
  [35,kind; 49,"VENUE"; 56,"DESK"; number 34 n; 52,time]

let message version n kind body = encode version (header n kind @ body)
let dup = [43,"Y"; 122,stamp]
let request first last = [number 7 first; number 16 last]
let gap n = dup @ [123,"Y"; number 36 n]

let change s i =
  String.mapi (fun j c -> if i = j then Char.chr (Char.code c lxor 1) else c) s
