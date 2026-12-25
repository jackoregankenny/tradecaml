open Colstore
open Scale
open Downsample

let () =
  let s = Series.indexed () and o = Lod.out () and v = View.create () and r = View.rect () in
  for i = 0 to 4 do Series.append s (float_of_int i) (float_of_int i) done;
  v.x0 <- -1e20;
  v.x1 <- 1e20;
  r.width <- 100.;
  r.height <- 100.;
  Lod.compute_grouped s v r ~group:1 ~origin:0 o;
  assert (Lod.length o = 5);
  assert (Lod.visible o = 5)

let () =
  let s = Series.indexed () and o = Lod.out () and v = View.create () and r = View.rect () in
  for i = 0 to 4 do Series.append s (float_of_int i) (float_of_int i) done;
  r.width <- 100.;
  r.height <- 100.;
  v.x1 <- 5.;
  Lod.compute_grouped s v r ~group:2 ~origin:max_int o;
  assert (Lod.length o = 12);
  List.iter (fun group ->
      match Lod.compute_grouped s v r ~group ~origin:0 o with
      | exception Invalid_argument _ -> assert (Lod.length o = 12)
      | () -> assert false) [0; -1; 3; max_int]
