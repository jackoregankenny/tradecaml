(* One requestAnimationFrame loop for the page. Widgets wait in [queue],
   each at most once, and are drawn in the order they asked. *)

type t = {
  mutable draw : float -> int -> bool;
  mutable queued : bool;
  mutable live : bool;  (* false once cancelled *)
  mutable dirty : int;
  mutable drivers : (float -> bool) list;  (* newest first *)
}

let create () = { draw = (fun _ _ -> false); queued = false; live = true; dirty = 0; drivers = [] }
let set_draw f draw = f.draw <- draw

(* Fills free queue slots, so they don't hold on to destroyed widgets. *)
let idle = create ()

(* While a frame draws, requests go to the other array: a widget that asks
   again is drawn next frame, as with its own rAF callback. *)
let queue = ref (Array.make 8 idle)
let spare = ref (Array.make 8 idle)
let n_queued = ref 0
let pending = ref false

let push f =
  let q = !queue and n = !n_queued in
  if n = Array.length q then begin
    queue := Array.make (2 * n) idle;
    Array.blit q 0 !queue 0 n
  end;
  !queue.(n) <- f;
  n_queued := n + 1

let run_drivers f ts =
  match f.drivers with
  | [] -> false
  | ds ->
      let keep = ref false in
      f.drivers <- List.filter (fun d -> let k = d ts in keep := !keep || k; k) ds;
      !keep

(* [run], wrapped for JS once (see below) rather than every frame. *)
let run_js = ref Jsx.null

(* Drivers first, so what they change is in this frame's dirty bits; the
   bits are cleared before drawing, so a draw that marks more gets another
   frame rather than losing them. *)
let rec draw_now f ts =
  if f.live then begin
    let driven = run_drivers f ts in
    let dirty = f.dirty in
    f.dirty <- 0;
    if f.draw ts dirty || driven then request f
  end

and request f =
  if f.live && not f.queued then begin
    f.queued <- true;
    push f;
    if not !pending then begin
      pending := true;
      ignore (Jsx.meth Jsx.global "requestAnimationFrame" [| !run_js |])
    end
  end

(* A widget's exception doesn't stop the others: the first is re-raised
   once they have drawn, so it still reaches the console. It may have stopped
   halfway, so that widget's next frame draws everything. *)
and run ts =
  pending := false;
  let q = !queue and n = !n_queued in
  queue := !spare;
  spare := q;
  n_queued := 0;
  let failed = ref None in
  for i = 0 to n - 1 do
    let f = q.(i) in
    q.(i) <- idle;
    f.queued <- false;
    try draw_now f ts with e ->
      f.dirty <- -1;
      if Option.is_none !failed then failed := Some e
  done;
  Option.iter raise !failed

let () = run_js := Jsx.fn1 (fun ts -> run (Jsx.to_float ts))

let mark f bits = f.dirty <- f.dirty lor bits

let invalidate f bits =
  mark f bits;
  request f

let add_driver f d =
  if f.live then begin
    f.drivers <- d :: f.drivers;
    request f
  end

let driving f = match f.drivers with [] -> false | _ :: _ -> true

let cancel f =
  f.live <- false;
  f.drivers <- []
