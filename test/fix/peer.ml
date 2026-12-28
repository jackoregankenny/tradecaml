type fields = (int * string) list

(* From the field types in QuickFIX's FIX50SP2.xml, FIX44.xml and FIX42.xml. *)
let data =
  [90,91; 93,89; 95,96; 212,213; 348,349; 350,351; 352,353; 354,355; 356,357; 358,359;
   360,361; 362,363; 364,365; 445,446; 618,619; 621,622; 1184,1185; 1277,1278;
   1280,1281; 1282,1283; 1397,1398; 1401,1402; 1403,1404; 1468,1469; 1525,1527;
   1578,1579; 1620,1621; 1664,1665; 1678,1697; 1733,1734; 1871,1872; 1874,1875;
   2072,2073; 2074,2075; 2111,2112; 2179,2180; 2287,2288; 2351,2352; 2372,2371;
   2481,2482; 2494,2493; 2522,2521; 2637,2638; 2651,2652; 2665,2666; 2715,2716;
   2718,2719; 2721,2722; 2797,2798; 2802,2801; 2809,2808; 2815,2814; 40004,40005;
   40008,40009; 40978,40979; 40980,40981; 40982,40983; 40984,40985; 40986,40987;
   40988,40989; 41083,41084; 41101,41102; 41107,41108; 41256,41257; 41320,41321;
   41324,41325; 41458,41459; 41476,41477; 41482,41483; 41653,41654; 41710,41711;
   41806,41807; 41811,41812; 41873,41874; 41969,41970; 42025,42026; 42171,42172;
   42451,42452; 42652,42653; 42947,42948; 43109,42684; 43110,42486; 43111,42982]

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
