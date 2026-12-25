open Ta
open Colstore
open Market

let near x y =
  Float.equal x y || Float.abs (x -. y) <= 1e-10 *. Float.max 1. (Float.abs y)

let windows = Kernel.[ sma; ema; rma; wma; stdev; highest; lowest ]

let incremental () =
  let rng = Random.State.make [| 189 |] in
  let specs = Indicator.[ Sma 1; Sma 13; Bollinger (7, 2.); Rsi 1; Rsi 14; Ema 5; Macd (3, 10, 4); Vwap ] in
  let indicators = List.map Indicator.create specs in
  let kernels = List.map (fun f -> f, Column.create ()) windows in
  let ver = ref 0 and org = ref 0 in
  let check b =
    let n = Bars.length b in
    List.iter2 (fun spec ind ->
      let fresh = Indicator.create spec in
      Indicator.update fresh b;
      Indicator.update ind b;
      Array.iteri (fun k s ->
        assert (Series.length s = n);
        for i = 0 to n - 1 do
          let x = Series.y s i and y = Indicator.value fresh k i in
          if not (near x y) then failwith (Printf.sprintf "%s output %d bar %d: %.15g vs %.15g" (Indicator.name ind) k i x y)
        done) (Indicator.outputs ind)) specs indicators;
    let src = Bars.unsafe_close b in
    let from = if !org <> Bars.origin b then 0 else Int.min n (Bars.min_edit_since b !ver) in
    List.iter (fun (f, dst) ->
      let fresh = Column.create () in
      Column.reserve fresh n;
      Column.reserve dst n;
      f ~src ~dst:fresh ~first:1 ~p:7 ~from:0 ~n;
      f ~src ~dst ~first:1 ~p:7 ~from ~n;
      for i = 0 to n - 1 do assert (near (Column.get fresh i) (Column.get dst i)) done) kernels;
    ver := Bars.version b;
    org := Bars.origin b
  in
  let append b time p =
    Bars.append b ~time ~open_:p ~high:p ~low:p ~close:p ~volume:0.
  in
  let b = Bars.create () in
  check b;
  append b 0. 4.;
  check b;
  let other = Bars.create () in
  append other 0. 5.;
  ver := 0;
  check other;
  ver := 0;
  check b;
  for i = 1 to 320 do
    let p = float_of_int (Random.State.int rng 21 - 10) and time = float_of_int i *. 3600. in
    (match Random.State.int rng 5 with
    | 0 -> Bars.tick b ~price:p ~volume:2.
    | 1 -> Bars.set b (Random.State.int rng (Bars.length b)) ~open_:p ~high:p ~low:p ~close:p ~volume:1.
    | 2 ->
        let older = Bars.create () in
        append older (-.time) p;
        Bars.prepend b older
    | _ -> append b time p);
    if i > 70 && Random.State.bool rng then check b
  done;
  check b

let () = incremental ()
