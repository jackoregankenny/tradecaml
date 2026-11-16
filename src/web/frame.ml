(* One requestAnimationFrame loop for the page. Clients that asked for a
   frame wait in [queue] (each at most once) and are drawn in the order
   they asked. A client that asks again while being drawn goes into the
   next frame, as a separate rAF callback would. *)

type t = {
  mutable draw : float -> bool;
  mutable queued : bool;
  mutable dirty : int;
  mutable drivers : (float -> bool) list;  (* newest first *)
}

let create () = { draw = (fun _ -> false); queued = false; dirty = 0; drivers = [] }
let set_draw f draw = f.draw <- draw

(* Fills the queue's free slots, so they don't keep destroyed widgets. *)
let idle = create ()

(* The page's queue, and the spare that becomes the next one while a
   frame is drawn. *)
let queue = ref (Array.make 8 idle)
let n_queued = ref 0
let spare = ref (Array.make 8 idle)
let pending = ref false

let rec request f =
  if not f.queued then begin
    f.queued <- true;
    let q = !queue in
    if !n_queued = Array.length q then begin
      let g = Array.make (2 * !n_queued) f in
      Array.blit q 0 g 0 !n_queued;
      queue := g
    end;
    !queue.(!n_queued) <- f;
    incr n_queued;
    if not !pending then begin
      pending := true;
      Jsx.raf run
    end
  end

and run ts =
  pending := false;
  let q = !queue and n = !n_queued in
  queue := !spare;
  spare := q;
  n_queued := 0;
  (* One widget's exception doesn't stop the others; the first is
     re-raised afterwards, so it still reaches the console. *)
  let failed = ref None in
  for i = 0 to n - 1 do
    let f = q.(i) in
    q.(i) <- idle;
    f.queued <- false;
    match f.draw ts with
    | true -> request f
    | false -> ()
    | exception e -> if Option.is_none !failed then failed := Some e
  done;
  Option.iter raise !failed

let draw_now f ts = if f.draw ts then request f
let mark f bits = f.dirty <- f.dirty lor bits

let invalidate f bits =
  mark f bits;
  request f

let dirty f = f.dirty
let is_dirty f bits = f.dirty land bits <> 0
let clear f = f.dirty <- 0

let add_driver f d =
  f.drivers <- d :: f.drivers;
  request f

let run_drivers f ts =
  let keep = ref false in
  f.drivers <- List.filter (fun d -> let k = d ts in keep := !keep || k; k) f.drivers;
  !keep

let clear_drivers f = f.drivers <- []
