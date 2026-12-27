open Tradecaml
open Tradecaml_web
module Market = Blind_market

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let content el s = Jsx.set el "textContent" (Jsx.str s)
let text id s = content (element id) s
let attr el name s = ignore (Jsx.meth el "setAttribute" [| Jsx.str name; Jsx.str s |])
let pressed el on = attr el "aria-pressed" (string_of_bool on)
let disable el on = Jsx.set el "disabled" (Jsx.bool on)
let click el f = Jsx.listen el "click" (fun _ -> f ())
let append parent tag s =
  let el = Jsx.el tag in
  content el s;
  Jsx.append_child parent el;
  el

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && Jsx.to_string name = "light" then Theme.light else Theme.dark

let seed () =
  let x = Jsx.meth (Jsx.get Jsx.global "Math") "random" [||] in
  Int32.of_float (Jsx.to_float x *. 2147483647.)

let signed x = (if x > 0 then "+" else "") ^ string_of_int x

(* Call [step] until it has a result, for a few milliseconds a frame. *)
let drive frame ~ms step finish =
  Frame.set_draw frame (fun _ _ ->
      let deadline = Jsx.now () +. ms in
      let rec advance () =
        match step () with
        | Some result -> finish result; false
        | None -> if Jsx.now () < deadline then advance () else true
      in
      advance ());
  Frame.request frame

let record frame finish = drive frame ~ms:5. (Market.record (seed ())) finish

let mistakes =
  let open Blind_cases in
  [| "Read the next price", ahead,
     "The maker could cancel a bid just before the price falls and dodge a real loss.";
     "Record the live book", live_book,
     "Every snapshot would show the closing book, even at the open.";
     "Remember the last run", remembered,
     "The opening quote would depend on what the strategy learned by the last close.";
     "Keep a view of the past", save_past,
     "The saved view moves with the market, so an earlier quote would silently change.";
     "Use random numbers", random_bid,
     "Replaying the same day could give different bids and a different profit.";
     "Ask another run", nested_run,
     "A second backtest could tell the strategy how much it will make before it trades.";
     "Test the afternoon twice", twice,
     "Choosing the better of two delays would turn the afternoon into another tuning session." |]

let examples () =
  let buttons = Array.map (fun (title, _, _) -> append (element "mistakes") "button" title) mistakes in
  let show i =
    let _, source, why = mistakes.(i) in
    Array.iteri (fun j button -> pressed button (i = j)) buttons;
    text "file" source.file;
    text "before" source.before;
    text "marked" source.marked;
    text "after" source.after;
    text "message" source.message;
    text "why" why
  in
  Array.iteri (fun i button -> click button (fun () -> show i)) buttons;
  show 0;
  let plot = Blind_plot.create ~theme (element "comparison") in
  record (Frame.create ()) (fun data ->
      let honest, ahead = Market.comparison data in
      text "honest" (signed (Blind_plot.last honest));
      text "ahead" (signed (Blind_plot.last ahead));
      plot (Compare (honest, ahead)))

let columns = 10
let rows = 8
let count = columns * rows
let rule lean i : Market.rule = { limit = 1 + i mod columns; thin = 20 * (i / columns); lean }
let settings (r : Market.rule) =
  "Limit " ^ string_of_int r.limit ^ " · " ^ string_of_int r.thin ^ "% queue"

let grid () =
  let heat = element "heat" in
  let label s = ignore (append heat "span" s) in
  label "";
  for i = 1 to columns do label (string_of_int i) done;
  Array.init count (fun i ->
      if i mod columns = 0 then label (string_of_int (rule 0 i).thin ^ "%");
      append heat "button" "")

let tab_stop cells i =
  Array.iteri (fun j button -> Jsx.set button "tabIndex" (Jsx.int (if i = j then 0 else -1))) cells

let navigate cells i event =
  let target = match Jsx.to_string (Jsx.get event "key") with
    | "ArrowLeft" when i mod columns > 0 -> i - 1
    | "ArrowRight" when i mod columns < columns - 1 -> i + 1
    | "ArrowUp" when i >= columns -> i - columns
    | "ArrowDown" when i < count - columns -> i + columns
    | _ -> i
  in
  if target <> i then begin
    ignore (Jsx.meth event "preventDefault" [||]);
    ignore (Jsx.meth cells.(target) "focus" [||])
  end

let colour scale profit =
  let intensity = sqrt (float (abs profit) /. float scale) in
  let base = if profit < 0 then theme.down else theme.up in
  Theme.css (Theme.with_alpha base (0.08 +. 0.92 *. intensity))

(* Running totals of each day's chosen morning and the afternoon it led to,
   whether picked by hand above or by the button here. *)
let totals () =
  let plot = Blind_plot.create ~theme (element "totals") in
  let mornings = ref [| 0 |] and afternoons = ref [| 0 |] in
  let extend sums profit = sums := Array.append !sums [| Blind_plot.last !sums + profit |] in
  let draw () = plot (Days (!mornings, !afternoons)) in
  let add am pm =
    extend mornings am;
    extend afternoons pm;
    text "days" (Blind_plot.days (Array.length !mornings - 1));
    text "mornings" (signed (Blind_plot.last !mornings));
    text "afternoons" (signed (Blind_plot.last !afternoons));
    draw ()
  in
  let more = 50 and rules = Array.init count (rule 0) in
  let repeat = element "repeat" and frame = Frame.create () in
  let rec run day =
    if day > more then begin
      content repeat ("Run " ^ string_of_int more ^ " more days");
      disable repeat false
    end else begin
      content repeat ("Day " ^ string_of_int day ^ " of " ^ string_of_int more);
      drive frame ~ms:10. (Market.trial (seed ()) rules) (fun (am, pm) -> add am pm; run (day + 1))
    end
  in
  click repeat (fun () -> disable repeat true; run 1);
  draw ();
  add

(* Starting another sweep replaces the draw callback, including all of
   its counters. At most four runs share a frame, fewer on a slow device. *)
let fill frame cells labels day adjustment ~finish =
  let completed = ref 0 and best = ref 0 and scale = ref 1 in
  let profits = Array.make count 0 in
  let evaluate i =
    let rule = rule adjustment i in
    let result = Market.run day rule in
    let profit = Blind.Result.worth result in
    profits.(i) <- profit;
    if profit > profits.(!best) then best := i;
    scale := max !scale (abs profit);
    let trades = string_of_int (result.bought + result.sold) in
    labels.(i) <- settings rule ^ " · " ^ trades ^ " trades · " ^ signed profit ^ " ticks";
    attr cells.(i) "aria-label" labels.(i)
  in
  Frame.set_draw frame (fun _ _ ->
      let start = !completed and previous = !scale and deadline = Jsx.now () +. 8. in
      while !completed < min count (start + 4) && (!completed = start || Jsx.now () < deadline) do
        evaluate !completed;
        incr completed
      done;
      let first = if previous = !scale then start else 0 in
      for i = first to !completed - 1 do
        Jsx.style cells.(i) "backgroundColor" (colour !scale profits.(i))
      done;
      text "progress" (string_of_int !completed ^ " / " ^ string_of_int count ^ " runs");
      if !completed < count then true
      else begin
        Array.iter (fun cell -> disable cell false) cells;
        finish !best;
        false
      end);
  Frame.request frame

let study first =
  let cells = grid () and labels = Array.make count "" and frame = Frame.create () in
  let plot = Blind_plot.create ~theme (element "profit") and add = totals () in
  let test = element "test" and flat = element "flat" and lean = element "lean" in
  let day = ref (Market.create first) and adjustment = ref 0 in
  let selected = ref None and used = ref false in
  let show i = text "inspect" labels.(i) in
  let choose i =
    let setting = rule !adjustment i in
    let am = Market.morning !day setting in
    selected := Some (i, setting, am);
    Array.iteri (fun j cell -> pressed cell (i = j)) cells;
    tab_stop cells i;
    show i;
    text "choice" (settings setting);
    text "am" (signed (Blind_plot.last am));
    plot (Test (am, None))
  in
  Array.iteri (fun i cell ->
      Jsx.listen cell "pointerenter" (fun _ -> show i);
      Jsx.listen cell "focus" (fun _ -> tab_stop cells i; show i);
      Jsx.listen ~passive:false cell "keydown" (navigate cells i);
      click cell (fun () -> if not !used && Option.is_some !selected then choose i)) cells;
  Jsx.listen (element "heat") "pointerleave" (fun _ ->
      Option.iter (fun (i, _, _) -> show i) !selected);
  let reset () =
    selected := None;
    text "progress" "";
    text "inspect" "";
    text "am" "—";
    text "pm" "Sealed";
    plot (Test ([| 0 |], None));
    disable test true;
    text "test" "Test it on the afternoon";
    Array.iteri (fun i cell ->
        labels.(i) <- "";
        attr cell "aria-disabled" "false";
        disable cell true;
        pressed cell false;
        Jsx.style cell "backgroundColor" "") cells
  in
  let sweep n =
    reset ();
    adjustment := n;
    pressed flat (n = 0);
    pressed lean (n <> 0);
    text "choice" "Running the morning…";
    text "progress" ("0 / " ^ string_of_int count ^ " runs");
    fill frame cells labels !day n ~finish:(fun best -> choose best; disable test false)
  in
  let toggle n = if not !used && n <> !adjustment then sweep n in
  click flat (fun () -> toggle 0);
  click lean (fun () -> toggle 20);
  let verdict (_, setting, am) =
    match Market.test !day setting with
    | None -> ()
    | Some (result, pm) ->
        used := true;
        Array.iter (fun cell -> attr cell "aria-disabled" "true") cells;
        let profit = Blind.Result.worth result in
        add (Blind_plot.last am) profit;
        plot (Test (am, Some pm));
        text "pm" (signed profit);
        List.iter (fun el -> disable el true) [test; flat; lean];
        text "test" "Afternoon used up · A second test wouldn’t compile"
  in
  click test (fun () -> Option.iter verdict !selected);
  let fresh = element "new" in
  let start data =
    day := data;
    used := false;
    List.iter (fun el -> disable el false) [flat; lean; fresh];
    sweep !adjustment
  in
  click fresh (fun () ->
      reset ();
      List.iter (fun el -> disable el true) [flat; lean; fresh];
      text "choice" "Recording a new day…";
      record frame (fun data -> start (Market.create data)));
  start !day

let () =
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
  examples ();
  record (Frame.create ()) study
