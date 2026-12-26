open Tradecaml
open Tradecaml_web
open Table

let export name f = Jsx.set Jsx.global name (Jsx.fn0 f)
let parent = Jsx.get Jsx.document "body"
let book = Depth.create ()
let () = Depth.set book ~side:Bid ~price:100 ~size:20
let ladder = Ladder.create book
let on_click side price =
  Jsx.set Jsx.global "clicked" (Jsx.int (match side with Depth.Bid -> price | Ask -> -price))
let depth = Ladder_view.create ~parent ~on_click ladder

let src = Source.log ~nums:1 ~texts:1 ()
let add symbol n =
  let row = Source.add_row src in
  Source.set_text src ~row ~field:0 symbol;
  Source.set_num src ~row ~field:0 (float_of_int n)
let () = add "Long€Symbol" 10; add "B" 20; add "B" 30
let data = Datatable.create Schema.[|column ~width:6 "Symbol" Text (Str 0); column "Qty" (Number {decimals=0}) (Num 0)|] src
let () = Datatable.set_agg data ~col:1 (Some Sum)
let table = Table_view.create ~parent ~flash:true ~totals:true data

let keys = Keymap.create ~platform:Other ~timeout:1000. ()
let registry = Command.create ~keymap:keys ()
let () =
  Command.register registry (Command.make ~title:"Open orders" ~chords:[Keymap.parse_exn "F4"] "orders"
    (fun _ -> Jsx.set Jsx.global "ran" (Jsx.bool true)));
  Command.register registry (Command.make ~args:[{name="n"; kind=Int; default=None}] "size" ignore)
let palette = Palette_view.create ~parent registry

let () =
  export "light" (fun () ->
      Ladder_view.set_theme depth Theme.light;
      Table_view.set_theme table Theme.light;
      Palette_view.set_theme palette Theme.light);
  export "idle" (fun () -> Ladder_view.changed depth; Table_view.changed table);
  export "own" (fun () -> Ladder.set_own ladder ~side:Ask ~price:101 ~size:2; Ladder_view.changed depth);
  export "scaleBook" (fun () -> Depth.set book ~side:Bid ~price:100 ~size:30; Ladder_view.changed depth);
  export "edit" (fun () -> Datatable.set_num data ~row:1 ~col:1 #21.; Table_view.changed table);
  export "group" (fun () -> Datatable.set_group data [0]; Table_view.changed table);
  export "follow" (fun () -> Table_view.set_follow table true);
  export "append" (fun () -> add "Z" 45; Datatable.appended data; Table_view.changed table);
  export "checkSort" (fun () -> match (Datatable.view data).sort with
    | [1, Asc; 0, Asc] -> () | _ -> failwith "shift sort");
  export "checkMove" (fun () ->
      let l = Table_view.layout table in
      assert (Layout.width l 0 = 8 && Layout.shown l 0 = 1));
  export "destroy" (fun () -> Ladder_view.destroy depth; Table_view.destroy table; Palette_view.destroy palette)
