open Engine
open Market
open Colstore

let append b time =
  Bars.append b ~time ~open_:10. ~high:11. ~low:9. ~close:10. ~volume:3.

let rects a n b m =
  assert (n = m);
  for i = 0 to Candles.stride * n - 1 do
    assert (Float.equal (Float.Array.get a i) (Float.Array.get b i))
  done

let frames () =
  let rng = Random.State.make [| 921 |] in
  let candles = Candles.out () and sessions = Sessions.out () and profile = Profile.out () in
  let derived = Style.derived () in
  let r = Scale.View.{ left = 0.; top = 0.; width = 300.; height = 200. } in
  let v = Scale.View.{ x0 = -0.5; x1 = 1.; y0 = -20.; y1 = 20. } in
  let check b =
    let n = Bars.length b and org = Bars.origin b in
    v.x0 <- float_of_int (Random.State.int rng (n / 2 + 1)) -. 0.5;
    v.x1 <- float_of_int n +. 0.5;
    let min_px = float_of_int (1 + Random.State.int rng 40) in
    let draw o = Candles.compute b v ~price:r ~volume:r ~min_px ~wick:1. o in
    let fresh = Candles.out () in
    draw candles;
    draw fresh;
    let count o = Candles.candle_rects o + Candles.volume_rects o in
    rects (Candles.rects candles) (count candles) (Candles.rects fresh) (count fresh);
    let g = Candles.group candles and s = Style.closes derived b in
    assert (Series.length s = n && g = Candles.group fresh);
    for i = 0 to n - 1 do
      assert (Series.y s i = Bars.close b i);
      let a = ((i + org) land (-g)) - org in
      let z = Int.min n (a + g) and a = Int.max 0 a in
      let lo = ref infinity and hi = ref neg_infinity and vol = ref 0. in
      for j = a to z - 1 do
        lo := Float.min !lo (Bars.low b j);
        hi := Float.max !hi (Bars.high b j);
        vol := !vol +. Bars.volume b j
      done;
      assert (Candles.group_low candles i = !lo && Candles.group_high candles i = !hi);
      assert (Candles.group_open candles i = Bars.open_ b a && Candles.group_close candles i = Bars.close b (z - 1));
      assert (Candles.group_volume candles i = !vol)
    done;
    let mode = if Random.State.bool rng then Sessions.Volume else Sessions.Tpo in
    let draw o = Sessions.compute b v r ~mode ~log:false ~row_px:10. ~min_px:1. ~line:1. o in
    let fresh = Sessions.out () in
    draw sessions;
    draw fresh;
    rects (Sessions.rects sessions) (Sessions.length sessions) (Sessions.rects fresh) (Sessions.length fresh);
    let draw o = Profile.compute b v r ~log:false ~row_px:10. ~width:80. ~line:1. o in
    let fresh = Profile.out () in
    draw profile;
    draw fresh;
    for k = -12 to 12 do
      List.iter (fun row -> assert (Float.abs (row fresh k -. row profile k) < 1e-8)) Profile.[ row_up; row_down ]
    done
  in
  let b = Bars.create () and other = Bars.create () in
  check b;
  let start = 2_200_000_000. in
  append b start;
  check b;
  Bars.append other ~time:start ~open_:2. ~high:2. ~low:2. ~close:2. ~volume:5.;
  check other;
  check b;
  for i = 1 to 380 do
    let p = float_of_int (Random.State.int rng 31 - 15) in
    (match Random.State.int rng 5 with
    | 0 -> Bars.tick b ~price:p ~volume:1.
    | 1 ->
        let older = Bars.create () in
        append older (Bars.first_time b -. 3600.);
        Bars.prepend b older
    | 2 -> Bars.set b (Random.State.int rng (Bars.length b)) ~open_:p ~high:p ~low:p ~close:p ~volume:0.
    | _ -> append b (Bars.last_time b +. 3600.));
    if i > 65 && Random.State.bool rng then check b
  done;
  check b

let () = frames ()

(* Forming prices are observations, even if a later tick undoes the
   movement. Replay them as successive closes with only the new volume. *)
let brick_frames () =
  let rng = Random.State.make [| 111 |] in
  let b = Bars.create () and replay = Bars.create () in
  let make kind = Bricks.create ~box:2. kind in
  let machines = List.map make Bricks.[ Renko; Kagi; Point_figure; Line_break ] in
  let check () =
    List.iter (fun t ->
      let kind = Bricks.kind t in
      let fresh = make kind in
      Bricks.sync fresh (if kind = Line_break then b else replay);
      Bricks.sync t b;
      let a = Bricks.bars t and z = Bricks.bars fresh in
      assert (Bars.length a = Bars.length z);
      for j = 0 to Bars.length a - 1 do
        List.iter (fun get -> assert (get a j = get z j)) Bars.[ open_; high; low; close; volume ];
        if kind = Kagi then begin
          assert (Bricks.thick t j = Bricks.thick fresh j);
          assert (Float.equal (Bricks.switch t j) (Bricks.switch fresh j))
        end
      done) machines
  in
  check ();
  let last = ref (-1) and volume = ref 0. in
  for i = 0 to 99 do
    let p = float_of_int (Random.State.int rng 19 - 9) in
    if i = 0 || Random.State.bool rng then append b (float_of_int i);
    Bars.tick b ~price:p ~volume:2.;
    if Random.State.bool rng || i = 99 then begin
      for j = Int.max 0 !last to Bars.length b - 1 do
        let close = Bars.close b j and time = float_of_int (Bars.length replay) in
        let dv = Bars.volume b j -. (if j = !last then !volume else 0.) in
        Bars.append replay ~time ~open_:close ~high:close ~low:close ~close ~volume:dv
      done;
      last := Bars.length b - 1;
      volume := Bars.volume b !last;
      check ()
    end
  done;
  Bars.set b 0 ~open_:2. ~high:2. ~low:2. ~close:2. ~volume:4.;
  let older = Bars.create () in
  append older (-1.);
  Bars.prepend b older;
  List.iter (fun t ->
    let fresh = make (Bricks.kind t) in
    Bricks.sync fresh b;
    Bricks.sync t b;
    let a = Bricks.bars t and z = Bricks.bars fresh in
    assert (Bars.length a = Bars.length z);
    for i = 0 to Bars.length a - 1 do assert (Bars.close a i = Bars.close z i) done) machines

let () = brick_frames ()

let sample_capacity () =
  List.iter (fun cap ->
    match Frame_stats.create cap with
    | exception Invalid_argument _ -> ()
    | _ -> failwith "accepted a sample ring without a writable slot") [0; -1; min_int];
  let rng = Random.State.make [| 10 |] in
  for cap = 1 to 12 do
    let s = Frame_stats.create cap and samples = ref [] in
    for _ = 1 to 100 do
      if Random.State.int rng 12 = 0 then (Frame_stats.clear s; samples := [])
      else begin
        let v = Random.State.float rng 100. in
        Frame_stats.add s v;
        samples := List.filteri (fun i _ -> i < cap) (v :: !samples)
      end;
      assert (Frame_stats.count s = List.length !samples);
      assert (Frame_stats.count_above s 50. = List.length (List.filter (fun v -> v > 50.) !samples))
    done
  done

let () = sample_capacity ()

let profile_frames () =
  let out = Profile.out () and b = Bars.create () in
  let r = Scale.View.{ left = 0.; top = 0.; width = 300.; height = 200. } in
  let v = Scale.View.{ x0 = 0.; x1 = 1.; y0 = 0.; y1 = 20. } in
  let check bars =
    Profile.compute bars v r ~log:false ~row_px:10. ~width:80. ~line:1. out;
    let total = ref 0. in
    for i = 0 to Bars.length bars - 1 do
      if float_of_int i +. 0.5 > v.x0 && float_of_int i -. 0.5 < v.x1 then
        total := !total +. Bars.volume bars i
    done;
    assert (Float.abs (Profile.total out -. !total) < 1e-8);
    if !total = 0. then begin
      assert (Profile.poc out = min_int && Profile.va_hi out < Profile.va_lo out);
      assert (Profile.length out = 0)
    end
  in
  append b 0.;
  check b;
  check (Bars.create ());
  let rng = Random.State.make [| 17 |] in
  for i = 1 to 200 do
    (match Random.State.int rng 4 with
    | 0 -> append b (float_of_int i)
    | 1 -> Bars.tick b ~price:10. ~volume:1.
    | 2 ->
        let older = Bars.create () in
        append older (Bars.first_time b -. 1.);
        Bars.prepend b older
    | _ -> Bars.set b (Random.State.int rng (Bars.length b)) ~open_:10. ~high:11. ~low:9. ~close:10. ~volume:0.);
    v.x0 <- float_of_int (Random.State.int rng (Bars.length b + 10) - 5);
    v.x1 <- v.x0 +. float_of_int (1 + Random.State.int rng 20);
    if Random.State.bool rng then check b
  done

let () = profile_frames ()

let track_intervals () =
  let tr = Track.create ~name:"fills" ~overlay:true Track.Step in
  let b = Bars.create () and times = ref [] in
  let add time =
    times := time :: !times;
    Track.add tr ~time time
  in
  let check interval =
    Track.sync tr b ~interval;
    let s = Track.placed tr and n = Bars.length b in
    let placed = ref 0 in
    List.iter (fun time ->
      let bar = ref (-1) in
      for i = 0 to n - 1 do if Bars.time b i <= time then bar := i done;
      let fraction = if !bar < 0 then 1. else (time -. Bars.time b !bar) /. interval in
      if !bar < n - 1 || fraction < 1. then begin
        let x = float_of_int !bar -. 0.5 +. Float.min fraction 1. in
        assert (!placed < Series.length s);
        assert (Series.x s !placed = x && Series.y s !placed = time);
        incr placed
      end) (List.rev !times);
    assert (Series.length s = !placed)
  in
  let start = 2_200_000_000. in
  add (start +. 30.);
  check 60.;
  append b start;
  check 60.;
  check 120.;
  check 15.;
  let rng = Random.State.make [| 47 |] in
  for _ = 1 to 160 do
    (match Random.State.int rng 4 with
    | 0 -> append b (Bars.last_time b +. 120.)
    | 1 ->
        let older = Bars.create () in
        append older (Bars.first_time b -. 120.);
        Bars.prepend b older
    | _ -> add (List.hd !times +. float_of_int (Random.State.int rng 150)));
    if Random.State.bool rng then check (15. *. float_of_int (1 + Random.State.int rng 8))
  done;
  check 60.

let () = track_intervals ()

(* Querying cached coarse intervals between ticks must give exactly the
   history obtained by aggregating the minute bars at that moment. *)
let synthetic_history () =
  let callback = ref ignore in
  let every _ f = callback := f; ignore in
  let feed = Feed.synthetic ~minutes:20 ~now:2_200_000_000. ~defer:(fun f -> f ()) ~every Feed.samples in
  let symbol = "DAP" in
  let history interval =
    let page = ref (Bars.create ()) in
    feed.history ~symbol ~interval ~before:infinity ~count:1000 (fun b -> page := b);
    !page
  in
  let live = Feed.{ trade_with_side = (fun ~side:_ ~time:_ ~price:_ ~volume:_ -> assert false);
                    trade = (fun ~time:_ ~price:_ ~volume:_ -> ());
                    bar = (fun ~time:_ ~open_:_ ~high:_ ~low:_ ~close:_ ~volume:_ -> ()) } in
  let cancel = feed.subscribe ~symbol ~interval:Interval.Day live in
  let check interval =
    let expected = Interval.resample interval (history (Interval.Minutes 1)) in
    let actual = history interval in
    assert (Bars.length actual = Bars.length expected);
    for i = 0 to Bars.length expected - 1 do
      List.iter (fun field -> assert (field expected i = field actual i))
        Bars.[ time; open_; high; low; close; volume ]
    done
  in
  let rng = Random.State.make [| 91 |] in
  check Interval.Day;
  !callback ();
  check Interval.Day;
  for _ = 1 to 100 do
    if Random.State.bool rng then !callback ()
    else check (if Random.State.bool rng then Interval.Day else Interval.Minutes 5)
  done;
  cancel ()

let () = synthetic_history ()

(* A scheduler can have already queued one callback when cancelled. *)
let cancelled_trade () =
  let callback = ref ignore and calls = ref 0 in
  let every _ f = callback := f; ignore in
  let feed = Feed.synthetic ~minutes:2 ~now:2_200_000_000. ~defer:(fun f -> f ()) ~every Feed.samples in
  let interval = Interval.Minutes 1 and symbol = "DAP" in
  let live = Feed.{ trade_with_side = (fun ~side:_ ~time:_ ~price:_ ~volume:_ -> assert false);
                    trade = (fun ~time:_ ~price:_ ~volume:_ -> incr calls);
                    bar = (fun ~time:_ ~open_:_ ~high:_ ~low:_ ~close:_ ~volume:_ -> ()) } in
  let volume () =
    let v = ref 0. in
    feed.history ~symbol ~interval ~before:infinity ~count:1 (fun b -> v := Bars.volume b 0);
    !v
  in
  let cancel = feed.subscribe ~symbol ~interval live in
  !callback ();
  let before = volume () in
  cancel ();
  !callback ();
  assert (!calls = 1 && volume () = before)

let () = cancelled_trade ()

let live_bars () =
  let callback = ref None in
  let feed = Feed.{
    symbols = [];
    history = (fun ~symbol:_ ~interval:_ ~before:_ ~count:_ k -> k (Bars.create ()));
    subscribe = (fun ~symbol:_ ~interval:_ live -> callback := Some live; ignore)
  } in
  let model = Model.create_data (Model.Bars (Bars.create ())) in
  let session = Feed.session feed model in
  Feed.load session ~symbol:"X" ~interval:(Minutes 1);
  let live = Option.get !callback in
  let send time p = live.bar ~time ~open_:p ~high:p ~low:p ~close:p ~volume:1. in
  send 60. 3.;
  send 60. 4.;
  send 0. 5.;
  Feed.close session;
  send 120. 6.;
  live.trade ~time:180. ~price:7. ~volume:2.;
  let b = Model.bars model in
  assert (Bars.length b = 1 && Bars.close b 0 = 4.)

let () = live_bars ()

(* A new listing has no history. Its first trade opens its first bar. *)
let first_trade () =
  let callback = ref None in
  let feed = Feed.{
    symbols = [];
    history = (fun ~symbol:_ ~interval:_ ~before:_ ~count:_ k -> k (Bars.create ()));
    subscribe = (fun ~symbol:_ ~interval:_ live -> callback := Some live; ignore)
  } in
  let model = Model.create_data (Model.Bars (Bars.create ())) in
  let tape = Md.Trades.create () in
  let on_trade ~side ~time ~price ~volume = Md.Trades.append tape ~time ~price ~size:volume ~side in
  let session = Feed.session ~on_trade feed model in
  Feed.load session ~symbol:"X" ~interval:(Minutes 1);
  let live = Option.get !callback in
  live.trade ~time:61. ~price:7. ~volume:2.;
  live.trade_with_side ~side:Sell ~time:119. ~price:9. ~volume:1.;
  live.trade ~time:0. ~price:8. ~volume:999.;
  assert (Md.Trades.length tape = 2 && Md.Trades.side tape 0 = Unknown && Md.Trades.side tape 1 = Sell);
  let b = Model.bars model in
  assert (Bars.length b = 1 && Bars.time b 0 = 60. && Bars.open_ b 0 = 7. && Bars.close b 0 = 9. && Bars.volume b 0 = 3.)

let () = first_trade ()

(* [on_trade] may move on to another symbol. The trade it was told about
   must not reach the new one's bars. *)
let moved_on () =
  let bar price =
    let b = Bars.create () in
    Bars.append b ~time:0. ~open_:price ~high:price ~low:price ~close:price ~volume:1.;
    b
  in
  let callback = ref None and act = ref ignore in
  let feed = Feed.{
    symbols = [];
    history = (fun ~symbol ~interval:_ ~before:_ ~count:_ k -> k (bar (if String.equal symbol "A" then 1. else 2.)));
    subscribe = (fun ~symbol ~interval:_ live -> if String.equal symbol "A" then callback := Some live; ignore)
  } in
  let model = Model.create_data (Model.Bars (Bars.create ())) in
  let session = Feed.session ~on_trade:(fun ~side:_ ~time:_ ~price:_ ~volume:_ -> !act ()) feed model in
  List.iter (fun time ->
    act := ignore;
    Feed.load session ~symbol:"A" ~interval:(Minutes 1);
    act := (fun () -> Feed.load session ~symbol:"B" ~interval:(Minutes 1));
    (Option.get !callback).trade ~time ~price:9. ~volume:3.;
    let b = Model.bars model in
    assert (String.equal (Feed.symbol session) "B");
    assert (Bars.length b = 1 && Bars.close b 0 = 2. && Bars.volume b 0 = 1.)) [5.; 65.]

let () = moved_on ()

(* However the callbacks re-enter the session, it holds one subscription at
   most, for the symbol it shows, and none once closed. *)
let subscriptions () =
  let held = ref [] and waiting = Queue.create () in
  let run ~delayed ~on_event ~on_subscribe =
    held := [];
    Queue.clear waiting;
    let opened = ref None in
    let feed = Feed.{
      symbols = [];
      history = (fun ~symbol:_ ~interval:_ ~before:_ ~count:_ k ->
        let answer () = k (Gen.bars 5) in
        if delayed then Queue.push answer waiting else answer ());
      subscribe = (fun ~symbol ~interval:_ live ->
        held := symbol :: !held;
        on_subscribe (Option.get !opened) symbol live;
        fun () -> held := List.filter (fun s -> not (String.equal s symbol)) !held)
    } in
    let s = Feed.session feed (Model.create_data (Model.Bars (Bars.create ()))) in
    opened := Some s;
    Feed.set_on_event s (on_event s);
    Feed.load s ~symbol:"A" ~interval:(Minutes 1);
    while not (Queue.is_empty waiting) do (Queue.pop waiting) () done;
    s
  in
  let nothing _ _ = () and no_subscribe _ _ _ = () in
  List.iter (fun delayed ->
    let holds expected = assert (List.equal String.equal !held expected) in
    let s = run ~delayed ~on_event:nothing ~on_subscribe:no_subscribe in
    holds ["A"];
    Feed.load s ~symbol:"B" ~interval:(Minutes 1);
    while not (Queue.is_empty waiting) do (Queue.pop waiting) () done;
    holds ["B"];
    Feed.close s;
    holds [];
    let on event act s e = if e = event && String.equal (Feed.symbol s) "A" then act s in
    let switch s = Feed.load s ~symbol:"B" ~interval:(Minutes 1) in
    List.iter (fun event ->
      ignore (run ~delayed ~on_event:(on event Feed.close) ~on_subscribe:no_subscribe : Feed.session);
      holds [];
      let s = run ~delayed ~on_event:(on event switch) ~on_subscribe:no_subscribe in
      holds ["B"];
      assert (String.equal (Feed.symbol s) "B" && not (Feed.loading s))) [Feed.Loading; Loaded];
    (* A feed may send a trade before [subscribe] returns. *)
    let trade act s symbol (live : Feed.live) =
      if String.equal symbol "A" then begin
        Feed.set_on_event s (fun e -> if e = Live && String.equal (Feed.symbol s) "A" then act s);
        live.trade ~time:1e10 ~price:1. ~volume:1.
      end
    in
    ignore (run ~delayed ~on_event:nothing ~on_subscribe:(trade Feed.close) : Feed.session);
    holds [];
    ignore (run ~delayed ~on_event:nothing ~on_subscribe:(trade switch) : Feed.session);
    holds ["B"]) [false; true]

let () = subscriptions ()

let invalid f =
  match f () with exception Invalid_argument _ -> () | _ -> failwith "expected Invalid_argument"

let () =
  let o = Candles.out () and b = Gen.bars 50 in
  invalid (fun () -> Candles.group_open o 0);
  let r = Scale.View.{ left = 0.; top = 0.; width = 10.; height = 100. } in
  let v = Scale.View.{ x0 = 0.; x1 = 50.; y0 = 90.; y1 = 110. } in
  let draw b = Candles.compute b v ~price:r ~volume:r ~min_px:5. ~wick:1. o in
  draw b;
  assert (Candles.group o > 1);
  List.iter (fun f ->
    invalid (fun () -> f o (-1)); invalid (fun () -> f o 50))
    Candles.[ group_open; group_high; group_low; group_close; group_volume ];
  r.width <- 0.;
  let one = Gen.bars ~p0:2. 1 in
  draw one;
  assert (Candles.group_close o 0 = Bars.close one 0);
  Candles.warm (Bars.create ()) o;
  invalid (fun () -> Candles.group_close o 0)

let () =
  let t = Bricks.create ~box:1. Kagi and other = Bricks.create ~box:1. Renko in
  let b = Bars.create () in
  append b 0.;
  append b 1.;
  Bars.tick b ~price:12. ~volume:1.;
  Bricks.sync t b;
  Bricks.sync other b;
  assert (Bricks.thick t 0);
  List.iter (fun (t,i) ->
    invalid (fun () -> Bricks.thick t i);
    invalid (fun () -> Bricks.switch t i)) [t,-1; t,1; other,0]

let () =
  let u = Float.Array.make 3 2. and d = Float.Array.make 3 0. in
  List.iter (fun n -> invalid (fun () -> Profile.value_area u d n)) [-1; 4; max_int];
  invalid (fun () -> Profile.value_area u (Float.Array.create 0) 1);
  Profile.value_area u d 0;
  assert (Profile.va.poc = -1);
  Profile.value_area u d 3;
  assert (Profile.va.lo = 0 && Profile.va.hi = 2);
  Float.Array.set u 1 nan;
  Profile.value_area u d 3;
  assert (Profile.va.lo = 0 && Profile.va.hi <= 2)

let () =
  let h = Histogram.out () and s = Series.indexed () in
  let r = Scale.View.{ left = 0.; top = 0.; width = 500.; height = 100. } in
  let v = Scale.View.{ x0 = -0.5; x1 = 499.5; y0 = -1.; y1 = 1. } in
  let draw group = Histogram.compute s v r ~group ~origin:0 h in
  List.iter (fun g -> invalid (fun () -> draw g)) [0; -1; 3; max_int];
  Series.reserve s 500;
  for i = 0 to 499 do Column.set (Series.unsafe_ys s) i 0.5 done;
  Series.commit s ~from:0 ~len:500;
  draw 1;
  assert (Histogram.length h = 500 && Float.Array.length (Histogram.rects h) >= 500 * Candles.stride)

let () =
  List.iter (fun day ->
    let b = Bars.create () in
    let midnight = day *. 86400. in
    List.iter (append b) [midnight -. 60.; midnight; midnight +. 60.];
    assert (Sessions.session_bounds b 0 = (0,1));
    assert (Sessions.session_bounds b 1 = (1,3));
    let _, counts = Sessions.tpo_rows b ~step:1. 1 3 in
    assert (counts = [|1; 1; 1|])) [-1.; 24_856.; 2_147_483_648.]

let () =
  let b = Bars.create () in
  assert (Sessions.tpo_rows b ~step:1. 0 0 = (0,[||]));
  assert (Sessions.volume_rows b ~step:1. 0 0 = (0,[||]));
  Bars.append b ~time:0. ~open_:nan ~high:nan ~low:nan ~close:nan ~volume:nan;
  append b 1800.;
  assert (snd (Sessions.tpo_rows b ~step:1. 0 2) = [|1;1;1|]);
  assert (snd (Sessions.volume_rows b ~step:1. 0 2) = [|1.5;1.5;0.|]);
  List.iter (fun (step,i,j) ->
    invalid (fun () -> Sessions.volume_rows b ~step i j);
    invalid (fun () -> Sessions.tpo_rows b ~step i j))
    [1.,-1,2; 1.,0,3; 1.,2,1; nan,0,2; infinity,0,2; 0.,0,2; 1e-20,0,2]

let () =
  let b = Bars.create () in
  Bars.append b ~time:0. ~open_:1e9 ~low:1e9 ~high:1e9 ~close:1e9 ~volume:1.;
  assert (Sessions.volume_rows b ~step:1. 0 1 = (1_000_000_000, [|1.|]))

let () =
  List.iter (fun kind ->
    let t = Bricks.create ~box:1. kind and b = Bars.create () in
    List.iteri (fun i p ->
      Bars.append b ~time:(2_200_000_000. +. float_of_int i) ~open_:p ~high:p ~low:p ~close:p ~volume:1.)
      [2_147_483_646.; infinity; nan; 1e100; 2_147_483_649.];
    Bricks.sync t b;
    let out = Bricks.bars t in
    assert (Bars.length out = (if kind = Renko then 3 else 1));
    assert (Bars.open_ out 0 = 2_147_483_646. && Bars.last_close out = 2_147_483_649.))
    Bricks.[ Renko; Point_figure ]

let () =
  let r = Scale.View.{ left = 0.; top = 0.; width = 300.; height = 200. } in
  let v = Scale.View.{ x0 = -0.5; x1 = 0.5; y0 = -1e101; y1 = 1e101 } in
  let b = Bars.create () and out = Profile.out () in
  Bars.append b ~time:0. ~open_:0. ~high:1e100 ~low:(-1e100) ~close:1. ~volume:100.;
  let draw () = Profile.compute b v r ~log:false ~row_px:10. ~width:80. ~line:1. out in
  draw ();
  assert (Float.abs (Profile.total out -. 100.) < 1e-8);
  v.y0 <- -1.;
  v.y1 <- 1.;
  invalid draw;
  assert (Float.abs (Profile.total out -. 100.) < 1e-8)

let () =
  let t = Track.create ~name:"trades" ~overlay:true Track.Step and b = Bars.create () in
  List.iter (fun time -> invalid (fun () -> Track.add t ~time 0.)) [nan; infinity; neg_infinity];
  append b 0.;
  Track.add t ~time:45. 1.;
  Track.sync t b ~interval:60.;
  assert (Series.x (Track.placed t) 0 = 0.25);
  append b 30.;
  Track.sync t b ~interval:60.;
  assert (Series.x (Track.placed t) 0 = 0.75)

let () =
  let d = Style.derived () and b = Gen.bars 4097 in
  for i = 1 to 70 do
    Bars.prepend b (Gen.bars ~start:(-.float_of_int i) 1);
    let s = Style.closes d b in
    List.iter (fun j -> assert (Series.y s j = Bars.close b j)) [0; i; i + 4095; i + 4096]
  done

(* Hourly bars across the night New York's clocks went forward, 10 March 2024.
   Labels must read as a wall clock there: no 02:00, and midnight is the day. *)
let () =
  let utc day hour = (float_of_int (Cal.Civil.days 2024 3 day) *. 86400.) +. (float_of_int hour *. 3600.) in
  let labels m =
    let v = Model.view m in
    v.x0 <- 0.;
    v.x1 <- 23.;
    Array.to_list (Array.map (fun (k : Scale.Ticks.time_tick) -> int_of_float k.t, k.label) (Model.x_ticks m ~px_per_x:100. ~min_px:90.))
  in
  let b = Bars.create () in
  for hour = 0 to 23 do append b (utc 10 hour) done;
  let m = Model.create_data (Bars b) in
  assert (List.assoc 0 (labels m) = "10" && List.assoc 5 (labels m) = "05:00");
  assert (Model.time_label m 0 = "Sun 10 Mar '24  00:00");
  Model.set_time_zone m Cal.Zone.new_york;
  let l = labels m in
  assert (List.assoc 0 l = "19:00" && List.assoc 5 l = "10");
  assert (List.assoc 6 l = "01:00" && List.assoc 7 l = "03:00");
  assert (not (List.exists (fun (_, label) -> String.equal label "02:00") l));
  assert (Model.time_label m 0 = "Sat 9 Mar '24  19:00");
  (* The same hours as a line, where x is the time itself. *)
  let line = Series.create () in
  for hour = 0 to 23 do Series.append line (utc 10 hour) 1. done;
  let m = Model.create ~series:line () in
  Model.set_time_zone m Cal.Zone.new_york;
  let v = Model.view m in
  v.x0 <- utc 10 0;
  v.x1 <- utc 10 23;
  let ticks = Model.x_ticks m ~px_per_x:(100. /. 3600.) ~min_px:90. in
  let at t = Array.find_map (fun (k : Scale.Ticks.time_tick) -> if k.t = t then Some k.label else None) ticks in
  assert (at (utc 10 5) = Some "10" && at (utc 10 7) = Some "03:00");
  Array.iteri (fun i (k : Scale.Ticks.time_tick) -> assert (i = 0 || k.t > ticks.(i - 1).t)) ticks;
  (* A daily bar keeps its date, and a weekend before the last bar isn't an interval. *)
  let daily = Bars.create () in
  List.iter (fun day -> append daily (utc day 0)) [ 7; 8; 11 ];
  let m = Model.create_data (Bars daily) in
  Model.set_time_zone m Cal.Zone.new_york;
  assert (Model.time_label m 2 = "Mon 11 Mar '24");
  let gap = Bars.create () in
  List.iter (fun t -> append gap t) [ utc 8 19; utc 8 20; utc 11 13 ];
  assert (Model.time_label (Model.create_data (Bars gap)) 2 = "Mon 11 Mar '24  13:00")
