open Working
open Trace
module N = Naive

type pair = {
  n : N.t;
  w : Working.t;
  mutable ids : (int * int) list;
  mutable peak : int;
  slots : (int, int * int) Hashtbl.t;
}

let create () =
  { n = N.create (); w = Working.create (); ids = []; peak = 0; slots = Hashtbl.create 8 }

let result f = try Some (f ()) with Invalid_argument _ -> None
let both label a b =
  match result a, result b with
  | None, None -> None
  | Some x, Some y -> Some (x, y)
  | None, Some _ -> failwith (label ^ " should raise Invalid_argument")
  | Some _, None -> failwith (label ^ " raised Invalid_argument")

let actual t id = if id = max_int then max_int else List.assoc id t.ids
let ids w =
  let all = ref [] in
  iter w (fun id -> all := id :: !all);
  List.rev !all

(* Pair fresh ids by birth, without assuming the first id or the gaps. *)
let births t =
  let fresh = List.filter (fun id -> not (List.mem_assoc id t.ids)) t.n.ids |> List.rev in
  let old = List.map snd t.ids in
  let new_ids = List.filter (fun id -> not (List.mem id old)) (ids t.w) in
  equal "new ids" (List.length fresh) (List.length new_ids);
  List.iter2 (fun i j ->
      (match t.ids with
       | (_, last) :: _ when j <= last -> failwith "ids did not increase"
       | _ -> ());
      t.ids <- (i, j) :: t.ids) fresh new_ids

let verify t =
  let n = t.n and w = t.w in
  equal "no_limit" (-1) no_limit;
  equal "bought" (N.bought n) (bought w);
  equal "sold" (N.sold n) (sold w);
  equal "cash" (N.cash n) (cash w);
  equal "position" (N.position n) (position w);
  equal "could_buy" (N.could_buy n) (could_buy w);
  equal "could_sell" (N.could_sell n) (could_sell w);
  equal "unsent" (N.unsent n) (unsent w);
  equal "count" (N.count n) (count w);
  List.iter (fun s ->
      equal "best" (N.best n s) (best w s);
      equal "wanted" (N.wanted n s) (wanted w s);
      List.iter (fun price ->
          equal "wanted_at" (N.wanted_at n s ~price) (wanted_at w s ~price))
        [min_int; -3; -2; -1; 0; 1; 2; 3; max_int]) [Buy; Sell];
  let expected = ref [] in
  N.iter n (fun i -> expected := actual t i :: !expected);
  if List.rev !expected <> ids w then failwith "iter order";
  t.peak <- max t.peak (count w);
  let seen = ref [] in
  List.iter (fun (i, j) ->
      if i <> max_int && N.side i <> Working.side j then failwith "side";
      let alive = N.live n i in
      if live w j <> alive then failwith "live";
      let read label f g =
        let check = both label (fun () -> f n i) (fun () -> g w j) in
        if Option.is_some check <> alive then failwith (label ^ " lifetime");
        check
      in
      let compare label f g =
        match read label f g with
        | Some (a, b) when a <> b -> equal (Printf.sprintf "%s id %d" label i) a b
        | _ -> ()
      in
      compare "price" N.price price;
      compare "left" N.left left;
      compare "traded" N.traded traded;
      compare "could_trade" N.could_trade could_trade;
      compare "unanswered" N.unanswered unanswered;
      match read "slot" N.slot slot with
      | None -> ()
      | Some (a, b) as slots ->
          if List.exists (fun (x, y) -> a = x || b = y) !seen then failwith "shared slot";
          if min a b < 0 || max a b >= t.peak then failwith "slot out of bounds";
          seen := (a, b) :: !seen;
          match Hashtbl.find_opt t.slots i with
          | None -> Hashtbl.add t.slots i (a, b)
          | old when old <> slots -> failwith "slot changed"
          | _ -> ()) ((max_int, max_int) :: t.ids)

let box (#{ id; action; side; price; total } : message) = id, action, side, price, total

let send t =
  match both "take" (fun () -> box (N.take t.n)) (fun () -> box (take t.w)) with
  | None -> ()
  | Some ((id, a, s, p, q), got) ->
      let expected = actual t id, a, s, p, q in
      if expected <> got then
        Printf.ksprintf failwith "expected %s, got %s" (message expected) (message got)

let replay ~checking steps =
  let t = create () in
  List.iter (fun (_, op) ->
      op t;
      if checking then verify t) steps;
  for _ = 1 to N.unsent t.n do send t done

(* Drop irrelevant calls from a failing run. Keep a deletion only if the
   same error survives, including any ids and quantities in the error. *)
let shorten steps exn =
  let same xs =
    try replay ~checking:true xs; false with e -> Printexc.to_string e = Printexc.to_string exn
  in
  let rec trim kept = function
    | [] -> List.rev kept
    | op :: rest ->
        if same (List.rev_append kept rest) then trim kept rest
        else trim (op :: kept) rest
  in
  if same steps then trim [] steps else steps

let trial seed =
  run "comparison" seed (fun draw log ->
      let t = create () and history = ref [] in
      let n = t.n in
      let step line f =
        log line;
        history := (line, f) :: !history;
        let previous = t.ids in
        try
          f t;
          if previous != t.ids then
            List.iter (fun (i, j) ->
                if not (List.mem_assoc i previous) then log (Printf.sprintf "id %d (Working %d)" i j))
              (List.rev t.ids);
          verify t;
          (* Inspect even messages later lost to found or closure, without
             taking them early in the run under test. *)
          if N.unsent n > 0 then replay ~checking:false (List.rev !history)
        with exn ->
          let short = shorten (List.rev !history) exn in
          if List.length short < List.length !history then begin
            log "shorter replay (model ids)";
            List.iter (fun (line, _) -> log line) short
          end;
          raise exn
      in
      let call line a b =
        step line (fun t ->
            ignore (both line (fun () -> a t.n) (fun () -> b t));
            births t)
      in
      let place s price lots =
        let line = Printf.sprintf "place %s %d %d" (side s) price lots in
        step line (fun t ->
            let result = both line (fun () -> N.place t.n s ~price ~lots)
                (fun () -> place t.w s ~price ~lots) in
            births t;
            Option.iter (fun (i, j) -> equal "place" (actual t i) j) result)
      and change i price lots =
        call (Printf.sprintf "change %d %d %d" i price lots)
          (fun n -> N.change n i ~price ~lots)
          (fun t -> change t.w (actual t i) ~price ~lots)
      and want s price lots =
        call (Printf.sprintf "want %s %d %d" (side s) price lots)
          (fun n -> N.want n s ~price ~lots) (fun t -> want t.w s ~price ~lots)
      and discard () = call "discard" (fun n -> N.discard n) (fun t -> discard t.w)
      and update limit =
        call (Printf.sprintf "update %d" limit)
          (fun n -> N.update n ~limit) (fun t -> update t.w ~limit)
      and take () = step "take" send in
      let report i fmt a b =
        call (Printf.sprintf "%s %d" fmt i) (fun n -> a n i) (fun t -> b t.w (actual t i))
      in
      let accepted_at i price left =
        report i (Printf.sprintf "accepted %d left=%d" price left)
          (fun w id -> N.accepted w id ~price ~left) (fun w id -> accepted w id ~price ~left)
      in
      let asked i = match N.lookup n i with
        | Some { pending = m :: _; _ } -> m.price
        | Some o -> o.price
        | None -> 0
      in
      let accepted i left = accepted_at i (asked i) left
      and filled i price lots =
        report i (Printf.sprintf "filled %d lots=%d" price lots)
          (fun w id -> N.filled w id ~price ~lots) (fun w id -> filled w id ~price ~lots)
      in
      let drain () = for _ = 1 to N.unsent n do take () done in
      let pick xs = List.nth xs (draw (List.length xs)) in
      let anchor = seed mod 8 = 0 in
      let ladder = not anchor && seed mod 2 = 1 in
      if anchor then begin place Buy (-3) 2; take (); accepted 0 2 end;
      let random_price () = match draw 25 with 0 -> min_int | 1 -> max_int | _ -> draw 7 - 3 in
      let random_lots () = draw 9 - 1 in
      (* Working takes a shortcut when a ladder is the same as the last one, so
         ask for the same again more often than not. *)
      let levels = ref [] and limit = ref no_limit in
      let quote () =
        if draw 5 < 2 then
          levels := List.init (draw 8) (fun _ ->
              let s = if draw 2 = 0 then Buy else Sell in
              let price = if draw 12 = 0 then random_price ()
                else if s = Buy then - draw 3 else 1 + draw 3 in
              s, price, random_lots ());
        if draw 3 = 0 then
          limit := (match draw 12 with 0 -> -2 | 1 | 2 | 3 -> -1 | _ -> draw 12);
        let ask () = List.iter (fun (s, price, lots) -> want s price lots) !levels in
        if draw 12 = 0 then begin ask (); discard () end;
        ask ();
        update !limit
      in
      verify t;
      (match seed with
       | 1 ->
           want Buy 0 3; update 10; drain (); accepted 0 3;
           want Buy 0 5; update 10; drain (); accepted 2 2;
           want Buy 0 4; update 10; drain (); report 2 "rejected" N.rejected rejected;
           want Buy 0 4; update 10; drain (); accepted 2 1;
           want Buy 0 4; want Buy 1 4; update 2
       | 2 ->
           place Buy 1 5; change 0 2 9; change 0 3 6; change 0 3 0; drain ();
           filled 0 1 2; report 0 "rejected" N.rejected rejected;
           accepted 0 4; filled 0 3 1; accepted 0 0;
           report 0 "rejected" N.rejected rejected; filled 0 3 1
       | 3 ->
           want Buy 1 4; update 6; drain (); accepted 0 4;
           want Buy 2 4; update 6; drain (); report 0 "rejected" N.rejected rejected;
           want Buy 2 4; update 6; drain (); accepted 0 4;
           want Buy 2 1; want Buy 1 6; update 6
       | 4 ->
           place Sell 1 3; take (); filled 1 1 1;
           change 1 2 max_int; change 1 2 1; change 1 1 0;
           report 1 "closed" N.closed closed
       | 5 ->
           want Buy 1 4; want Sell 1 1; update 6; update 6;
           want Buy 0 2; update (-2); update 6
       | 6 ->
           place Buy 0 3; take (); accepted 0 3;
           change 0 1 4; change 0 1 2; take (); report 0 "rejected" N.rejected rejected;
           report 0 "rejected" N.rejected rejected;
           call "found 0 2 left=3" (fun n -> N.found n 0 ~price:2 ~left:3)
             (fun t -> found t.w (actual t 0) ~price:2 ~left:3)
       | 7 ->
           want Buy 0 max_int; want Buy 0 1; update 3; drain ()
       | _ -> ());
      for _ = 1 to (if anchor then 130 else 48) do
        let selectable id = not anchor || id <> 0 in
        let orders = List.filter (fun (o : N.order) -> selectable o.id) n.orders in
        let known = List.filter selectable n.ids in
        let awaiting = List.filter (fun (o : N.order) ->
            match o.pending with m :: _ -> m.sent <= n.taken | [] -> false) orders in
        let i =
          if known = [] || draw 20 = 0 then max_int
          else if orders = [] || draw 8 = 0 then pick known
          else if awaiting <> [] && draw 3 <> 0 then (pick awaiting).id
          else (pick orders).id
        in
        let price = random_price () and lots = random_lots () in
        let old = N.lookup n i in
        let current = match old with None -> 0 | Some o -> o.price in
        match draw 31 with
        | 30 ->
            let s = if draw 2 = 0 then Buy else Sell in
            call (Printf.sprintf "adjust %s %d %d" (side s) current lots)
              (fun n -> N.adjust n s ~price:current ~lots) (fun t -> adjust t.w s ~price:current ~lots)
        | k when k < 7 || orders = [] && k < 20 ->
            if ladder then quote ()
            else place (if draw 2 = 0 then Buy else Sell) price lots
        | 7 | 8 | 9 | 10 | 11 | 12 when not ladder ->
            change i (if draw 2 = 0 then current else price) lots
        | 7 | 8 | 9 | 10 | 11 | 12 | 13 -> take ()
        | 14 | 15 -> drain ()
        | 16 | 17 | 18 -> report i "rejected" N.rejected rejected
        | 19 | 20 | 21 ->
            let left = match old with
              | Some { pending = m :: _; traded; _ } when draw 5 <> 0 -> max 0 (m.total - traded)
              | _ -> lots
            in
            accepted_at i (match draw 6 with 0 -> price | 1 -> current | _ -> asked i) left
        | 22 | 23 | 24 -> filled i current lots
        | 25 | 26 ->
            report i (Printf.sprintf "dropped lots=%d" lots)
              (fun w id -> N.dropped w id ~lots) (fun w id -> dropped w id ~lots)
        | 27 | 28 ->
            report i (Printf.sprintf "found %d left=%d" price lots)
              (fun w id -> N.found w id ~price ~left:lots)
              (fun w id -> found w id ~price ~left:lots)
        | _ -> report i "closed" N.closed closed
      done;
      drain ();
      take ();
      if anchor && not (N.live n 0) then failwith "lost long-lived order";
      call "iter closing alternate orders"
        (fun n -> N.iter n (fun i -> if i mod 4 < 2 then N.closed n i))
        (fun t -> iter t.w (fun j ->
             let i, _ = List.find (fun (_, id) -> id = j) t.ids in
             if i mod 4 < 2 then closed t.w j)))
