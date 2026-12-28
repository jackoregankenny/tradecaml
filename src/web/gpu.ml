(* WebGPU series renderer.

   The CPU hands over a small LOD polyline in device pixels. Lines are drawn
   as one instanced quad per segment, coverage computed from the distance to
   the segment (a capsule), which gives round joins and analytic
   anti-aliasing at any width. Line coverage is combined with MAX blending
   so overlapping capsules never double-darken; the area fill is then drawn
   underneath with destination-over blending.

   Candles, volume and histograms arrive as pixel-snapped rectangles (see
   Candles), one instanced quad each, coloured by kind from a small uniform
   palette. A frame is one render pass: [begin_frame], any number of
   [rects] batches and [line]s, each clipped to its pane, then [end_frame].
   The WGSL is in Shaders. *)

module View = Tradecaml.View
module Theme = Tradecaml.Theme
module Book = Tradecaml.Book

let o = Jsx.obj
let s = Jsx.str
let i = Jsx.int
let free x = ignore (Jsx.call x "destroy" [||])

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

(* GPUBufferUsage and GPUTextureUsage bits. *)
let uniform_usage = 0x40 lor 0x8 (* UNIFORM | COPY_DST *)
let storage_usage = 0x80 lor 0x8 (* STORAGE | COPY_DST *)
let texture_usage = 0x2 lor 0x4 (* COPY_DST | TEXTURE_BINDING *)

(* A storage buffer with its uniform block and bind group, regrown on
   demand. Every draw in a frame needs its own: buffer writes all land
   before the frame's single submit, so a shared buffer would end up
   holding only the last draw's data. *)
type stream = {
  ubuf : Jsx.t;
  uni : Jsx.t;  (* Float32Array(84), the uniform block *)
  mutable sbuf : Jsx.t;
  mutable scap : int;  (* floats *)
  mutable sbind : Jsx.t;
  mutable stage : Jsx.t;  (* Float32Array(scap) *)
}

(* The heatmap's texture: a ring of depth columns, one row per slot. *)
type heat = {
  hbuf : Jsx.t;
  huni : Jsx.t;  (* Float32Array(44) *)
  mutable tex : Jsx.t;
  mutable hbind : Jsx.t;
  mutable rows : int;  (* texture width; 0 before the first use *)
  slot : int array;  (* group held by each slot, or min_int *)
  mutable level : int;
  mutable book : Book.t option;
  versions : int array;
  mutable hstage : Jsx.t;  (* Uint8Array staging for uploads *)
}

(* The frame being drawn: one record per canvas, refilled each frame. *)
type frame = {
  mutable enc : Jsx.t;
  mutable pass : Jsx.t;
  mutable w : float;  (* the canvas, device px *)
  mutable h : float;
  mutable next_line : int;
}

(* One device and one set of pipelines for the page; a context and buffers
   per canvas. *)
type device = {
  gpu : Jsx.t;  (* GPUDevice *)
  queue : Jsx.t;
  format : Jsx.t;
  storage : Jsx.t;  (* bind group layout: uniforms and a storage buffer *)
  texture : Jsx.t;  (* uniforms and a texture *)
  line : Jsx.t;  (* pipelines *)
  fill : Jsx.t;
  rect : Jsx.t;
  bubble : Jsx.t;
  heat_pipe : Jsx.t;
  mutable users : t list;  (* canvases to tell when the device is lost *)
}

and t = {
  canvas : Jsx.t;
  d : device;
  ctx : Jsx.t;
  mutable on_lost : unit -> unit;
  mutable lines : stream array;  (* one per line drawn in a frame *)
  rects : stream;
  rects_top : stream;  (* rectangles over the lines (markers) *)
  bubbles : stream;
  heat : heat;
  f : frame;
}

let heat_slots = 2048

let available () =
  let nav = Jsx.get Jsx.global "navigator" in
  not (Jsx.is_nullish (Jsx.get nav "gpu"))

(* ---- Building the device's pipelines ---- *)

let shader_module dev code = Jsx.call dev "createShaderModule" [| o [| ("code", s code) |] |]
let entry binding visibility kind = o [| ("binding", i binding); ("visibility", i visibility); kind |]

(* Binding 0 is the uniform block, for both stages. *)
let bind_layout dev second =
  Jsx.call dev "createBindGroupLayout"
    [| o [| ("entries", Jsx.arr [| entry 0 3 ("buffer", o [| ("type", s "uniform") |]); second |]) |] |]

let blend src dst op =
  let c = o [| ("srcFactor", s src); ("dstFactor", s dst); ("operation", s op) |] in
  o [| ("color", c); ("alpha", c) |]

(* Entry points [vs_<name>] and [fs_<name>]. *)
let pipeline dev ~format layout modul name topology blend =
  let stage entry rest = o (Array.append [| ("module", modul); ("entryPoint", s entry) |] rest) in
  let targets = Jsx.arr [| o [| ("format", format); ("blend", blend) |] |] in
  Jsx.call dev "createRenderPipeline"
    [| o [| ("layout", Jsx.call dev "createPipelineLayout" [| o [| ("bindGroupLayouts", Jsx.arr [| layout |]) |] |]);
            ("vertex", stage ("vs_" ^ name) [||]);
            ("fragment", stage ("fs_" ^ name) [| ("targets", targets) |]);
            ("primitive", o [| ("topology", s topology) |]) |] |]

(* One row per pipeline: bind group layout, shader, entry points,
   topology, blending. *)
let build_device gpu dev =
  let format = Jsx.call gpu "getPreferredCanvasFormat" [||] in
  let storage = bind_layout dev (entry 1 1 ("buffer", o [| ("type", s "read-only-storage") |])) in
  let texture = bind_layout dev (entry 1 2 ("texture", o [| ("sampleType", s "float") |])) in
  let lines = shader_module dev Shaders.lines and pipe = pipeline dev ~format in
  let max = blend "one" "one" "max" and under = blend "one-minus-dst-alpha" "one" "add"
  and over = blend "one" "one-minus-src-alpha" "add" in
  { gpu = dev; queue = Jsx.get dev "queue"; format; storage; texture; users = [];
    line = pipe storage lines "line" "triangle-list" max;
    fill = pipe storage lines "fill" "triangle-strip" under;
    rect = pipe storage (shader_module dev Shaders.rects) "rect" "triangle-list" over;
    bubble = pipe storage (shader_module dev Shaders.bubbles) "bubble" "triangle-list" over;
    heat_pipe = pipe texture (shader_module dev Shaders.heat) "heat" "triangle-list" over }

(* ---- The page's device ----

   One adapter and device for every WebGPU canvas on the page, with the
   shaders and pipelines built once: browsers limit how many devices a page
   may hold, and pipelines are the slow part to create. *)

type shared = Idle | Requesting of ((device, string) result -> unit) list | Ready of device

let shared = ref Idle

(* Run [f] on each of [xs]; one that raises doesn't stop the rest, and the
   first exception is re-raised after them. *)
let each f xs =
  let failed = ref None in
  List.iter (fun x -> try f x with e -> if Option.is_none !failed then failed := Some e) xs;
  Option.iter raise !failed

(* The device is forgotten, so the next [create] requests a new one, and
   every canvas on it is told: their buffers and context died with it. *)
let lose d =
  (match !shared with Ready d' when d' == d -> shared := Idle | _ -> ());
  let users = d.users in
  d.users <- [];
  each (fun t -> t.on_lost ()) users

let finish r =
  let ks = match !shared with Requesting ks -> List.rev ks | Idle | Ready _ -> [] in
  shared := (match r with Ok d -> Ready d | Error _ -> Idle);
  each (fun k -> k r) ks

(* Pipelines built, or the device given back: a throw while building
   would otherwise leave every waiting canvas hanging. *)
let ready gpu dev =
  match build_device gpu dev with
  | exception _ ->
      free dev;
      finish (Error "could not build the WebGPU pipelines")
  | d ->
      ignore (Jsx.call (Jsx.get dev "lost") "then" [| Jsx.fn1 (fun _ -> lose d) |]);
      finish (Ok d)

let request () =
  let gpu = Jsx.get (Jsx.get Jsx.global "navigator") "gpu" in
  let fail e = finish (Error (Jsx.to_string (Jsx.call e "toString" [||]))) in
  let then_ p f = ignore (Jsx.call p "then" [| Jsx.fn1 f; Jsx.fn1 fail |]) in
  then_
    (Jsx.call gpu "requestAdapter" [| o [| ("powerPreference", s "high-performance") |] |])
    (fun adapter ->
      if Jsx.is_nullish adapter then finish (Error "no WebGPU adapter")
      else then_ (Jsx.call adapter "requestDevice" [||]) (ready gpu))

(* The device, once: callers while it is being requested wait for the same
   one. A failure is reported to them all and the next call tries again. *)
let with_device (k : (device, string) result -> unit) =
  match !shared with
  | Ready d ->
      (* Stay asynchronous, as when the device had to be requested. *)
      ignore (Jsx.call Jsx.global "queueMicrotask" [| Jsx.fn0 (fun () -> k (Ok d)) |])
  | Requesting ks -> shared := Requesting (k :: ks)
  | Idle ->
      shared := Requesting [ k ];
      if available () then request () else finish (Error "navigator.gpu is not available")

(* ---- A canvas's buffers ---- *)

let uniform_buffer d bytes = Jsx.call d.gpu "createBuffer" [| o [| ("size", i bytes); ("usage", i uniform_usage) |] |]

let bind_group d layout ubuf resource =
  Jsx.call d.gpu "createBindGroup"
    [| o [| ("layout", layout);
            ("entries", Jsx.arr [|
               o [| ("binding", i 0); ("resource", o [| ("buffer", ubuf) |]) |];
               o [| ("binding", i 1); ("resource", resource) |] |]) |] |]

let new_stream d =
  { ubuf = uniform_buffer d 336; uni = Jsx.float32_array 84; sbuf = Jsx.null; scap = 0; sbind = Jsx.null;
    stage = Jsx.float32_array 0 }

let new_heat d =
  { hbuf = uniform_buffer d 176; huni = Jsx.float32_array 44; tex = Jsx.null; hbind = Jsx.null; rows = 0;
    slot = Array.make heat_slots min_int; level = -1; book = None; versions = Array.make heat_slots 0; hstage = Jsx.uint8_array 0 }

(* Room for [floats], at least doubling. *)
let grow d (st : stream) floats =
  if floats > st.scap then begin
    let cap = Int.max (Int.max floats 64) (2 * st.scap) in
    if st.scap > 0 then free st.sbuf;
    st.sbuf <- Jsx.call d.gpu "createBuffer" [| o [| ("size", i (cap * 4)); ("usage", i storage_usage) |] |];
    st.stage <- Jsx.float32_array cap;
    st.scap <- cap;
    st.sbind <- bind_group d d.storage st.ubuf (o [| ("buffer", st.sbuf) |])
  end

let configure ctx d =
  ignore (Jsx.call ctx "configure" [| o [| ("device", d.gpu); ("format", d.format); ("alphaMode", s "premultiplied") |] |])

let create canvas (k : (t, string) result -> unit) =
  with_device (function
    | Error e -> k (Error e)
    | Ok d ->
        let ctx = Jsx.call canvas "getContext" [| s "webgpu" |] in
        configure ctx d;
        let t =
          { canvas; d; ctx; on_lost = ignore; lines = [||]; rects = new_stream d; rects_top = new_stream d;
            bubbles = new_stream d; heat = new_heat d;
            f = { enc = Jsx.null; pass = Jsx.null; w = 0.; h = 0.; next_line = 0 } }
        in
        grow d t.rects 4096;
        d.users <- t :: d.users;
        k (Ok t))

let on_lost t f = t.on_lost <- f

(* Free this canvas's buffers and texture; the shared device stays. *)
let destroy t =
  t.d.users <- List.filter (fun u -> u != t) t.d.users;
  let free_stream (st : stream) =
    free st.ubuf;
    if st.scap > 0 then free st.sbuf
  in
  List.iter free_stream (t.rects :: t.rects_top :: t.bubbles :: Array.to_list t.lines);
  free t.heat.hbuf;
  if t.heat.rows > 0 then free t.heat.tex;
  ignore (Jsx.call t.ctx "unconfigure" [||])

(* ---- Uploads ---- *)

let set_color (a : Jsx.t) off (c : Theme.rgba) =
  fset a off c.r;
  fset a (off + 1) c.g;
  fset a (off + 2) c.b;
  fset a (off + 3) c.a

let write_uniforms t (st : stream) = ignore (Jsx.call t.d.queue "writeBuffer" [| st.ubuf; i 0; st.uni |])

(* [n] floats of [src] from [from] into the staging array at [at]. *)
let stage (st : stream) ~at src ~from n =
  for k = 0 to n - 1 do
    fset st.stage (at + k) (Float.Array.unsafe_get src (from + k))
  done

let write_storage t (st : stream) n =
  ignore (Jsx.call t.d.queue "writeBuffer" [| st.sbuf; i 0; st.stage; i 0; i n |])

(* The first [n] floats of [src], as the stream's storage. *)
let upload t st src n =
  grow t.d st n;
  stage st ~at:0 src ~from:0 n;
  write_storage t st n

(* The uniform block of rects and bubbles: frame size and the colours by
   kind, at most 20. *)
let write_palette t (st : stream) f (colors : Theme.rgba array) =
  fset st.uni 0 f.w;
  fset st.uni 1 f.h;
  for k = 0 to Int.min 20 (Array.length colors) - 1 do
    set_color st.uni (4 + (4 * k)) colors.(k)
  done;
  write_uniforms t st

(* ---- Frames ---- *)

let begin_frame t =
  let f = t.f in
  let view = Jsx.call (Jsx.call t.ctx "getCurrentTexture" [||]) "createView" [||] in
  f.enc <- Jsx.call t.d.gpu "createCommandEncoder" [||];
  f.pass <-
    Jsx.call f.enc "beginRenderPass"
      [| o [| ("colorAttachments", Jsx.arr [|
           o [| ("view", view); ("loadOp", s "clear"); ("storeOp", s "store");
                ("clearValue", o [| ("r", i 0); ("g", i 0); ("b", i 0); ("a", i 0) |]) |] |]) |] |];
  f.w <- Jsx.fl t.canvas "width";
  f.h <- Jsx.fl t.canvas "height";
  f.next_line <- 0

let end_frame t =
  ignore (Jsx.call t.f.pass "end" [||]);
  ignore (Jsx.call t.d.queue "submit" [| Jsx.arr [| Jsx.call t.f.enc "finish" [||] |] |])

(* Restrict drawing to [r] (device px); false when it is empty on screen. *)
let scissor f (r : View.rect) =
  let x0 = Float.max 0. (Float.floor r.left) and y0 = Float.max 0. (Float.floor r.top) in
  let x1 = Float.min f.w (Float.ceil (r.left +. r.width))
  and y1 = Float.min f.h (Float.ceil (r.top +. r.height)) in
  x1 > x0 && y1 > y0
  && begin
    ignore
      (Jsx.call f.pass "setScissorRect" [| Jsx.num x0; Jsx.num y0; Jsx.num (x1 -. x0); Jsx.num (y1 -. y0) |]);
    true
  end

let use f bind pipe =
  ignore (Jsx.call f.pass "setBindGroup" [| i 0; bind |]);
  ignore (Jsx.call f.pass "setPipeline" [| pipe |])

let draw f ~vertices ~instances ~first =
  ignore (Jsx.call f.pass "draw" [| i vertices; i instances; i 0; i first |])

(* ---- Rectangles ---- *)

(* Rectangle batches arrive through an iterator, [batches emit] calling
   [emit rects first count clip] once per batch: the chart's batches
   change every frame and an iterator needs no list to hold them. *)
type batches = (Float.Array.t -> int -> int -> View.rect -> unit) -> unit

let batch_total (batches : batches) =
  let n = ref 0 in
  batches (fun _ _ count _ -> n := !n + count);
  !n

(* Every batch's rectangles, end to end, into the stream's staging array. *)
let stage_batches (st : stream) (batches : batches) =
  let stride = Tradecaml.Candles.stride and at = ref 0 in
  batches (fun rs first count _ ->
      stage st ~at:(!at * stride) rs ~from:(first * stride) (count * stride);
      at := !at + count)

let draw_batches f (batches : batches) =
  let first = ref 0 in
  batches (fun _ _ count clip ->
      if count > 0 && scissor f clip then draw f ~vertices:6 ~instances:count ~first:!first;
      first := !first + count)

let rects ?(top = false) t ~colors (batches : batches) =
  let f = t.f and st = if top then t.rects_top else t.rects in
  let n = batch_total batches * Tradecaml.Candles.stride in
  if n > 0 then begin
    write_palette t st f colors;
    grow t.d st n;
    stage_batches st batches;
    write_storage t st n;
    use f st.sbind t.d.rect;
    draw_batches f batches
  end

(* ---- Lines ---- *)

let transparent = Theme.rgb ~a:0. 0

(* The frame's next line stream, made on first use. *)
let line_stream t f =
  let slot = f.next_line in
  f.next_line <- slot + 1;
  if slot >= Array.length t.lines then
    t.lines <- Array.append t.lines (Array.init (slot + 1 - Array.length t.lines) (fun _ -> new_stream t.d));
  t.lines.(slot)

let line_uniforms u f ~color ~width ~top ~bottom ~base (clip : View.rect) =
  fset u 0 f.w;
  fset u 1 f.h;
  fset u 2 (width *. 0.5);
  fset u 3 base;
  set_color u 4 color;
  set_color u 8 top;
  set_color u 12 bottom;
  fset u 16 clip.left;
  fset u 17 clip.top;
  fset u 18 (clip.left +. clip.width);
  fset u 19 (clip.top +. clip.height)

let line t ~color ~width ?fill ?base ~(clip : View.rect) pts n =
  if n >= 2 then begin
    let f = t.f in
    let st = line_stream t f in
    let top, bottom = match fill with Some (a, b) -> (a, b) | None -> (transparent, transparent) in
    let base = match base with Some b -> b | None -> clip.top +. clip.height in
    line_uniforms st.uni f ~color ~width ~top ~bottom ~base clip;
    write_uniforms t st;
    upload t st pts (2 * n);
    if scissor f clip then begin
      use f st.sbind t.d.line;
      draw f ~vertices:6 ~instances:(n - 1) ~first:0;
      if top.a > 0. || bottom.a > 0. then begin
        ignore (Jsx.call f.pass "setPipeline" [| t.d.fill |]);
        draw f ~vertices:(2 * n) ~instances:1 ~first:0
      end
    end
  end

(* ---- Bubbles ---- *)

let bubbles t ~colors bs ~count ~clip =
  if count > 0 then begin
    let f = t.f and st = t.bubbles in
    write_palette t st f colors;
    upload t st bs (count * 4);
    if scissor f clip then begin
      use f st.sbind t.d.bubble;
      draw f ~vertices:6 ~instances:count ~first:0
    end
  end

(* ---- Liquidity heatmap ---- *)

let forget_book t = t.heat.book <- None

let pmod a b = ((a mod b) + b) mod b

(* [rows] texels wide, one row per slot; a new width empties the ring. *)
let heat_texture t rows =
  let h = t.heat in
  if rows <> h.rows then begin
    if h.rows > 0 then free h.tex;
    h.tex <-
      Jsx.call t.d.gpu "createTexture"
        [| o [| ("size", o [| ("width", i rows); ("height", i heat_slots) |]); ("format", s "r8unorm");
                ("usage", i texture_usage) |] |];
    h.hbind <- bind_group t.d t.d.texture h.hbuf (Jsx.call h.tex "createView" [||]);
    h.rows <- rows;
    Array.fill h.slot 0 heat_slots min_int
  end

(* Each slot remembers the revision it actually uploaded. This also
   handles multiple snapshots between frames and charts sharing a book. *)
let resident h book j =
  let sl = pmod j heat_slots in
  h.slot.(sl) = j && h.versions.(sl) = Book.version book ~k:h.level ~j

(* The end of the run of missing groups from [start], not past [j1] and
   not wrapping around the ring. *)
let run_end h book ~start ~j1 =
  let slot0 = pmod start heat_slots and j = ref start in
  while !j <= j1 && (not (resident h book !j)) && pmod !j heat_slots >= slot0 && !j - start < heat_slots do
    incr j
  done;
  !j

(* Groups [start, start + count) of level [k] into consecutive slots. *)
let write_columns t book ~k ~start ~count =
  let h = t.heat and rows = Book.rows book in
  let need = count * rows in
  if Jsx.fl h.hstage "length" < float_of_int need then h.hstage <- Jsx.uint8_array (need + (need / 2));
  for c = 0 to count - 1 do
    let bytes = Book.column book ~k ~j:(start + c) in
    for r = 0 to rows - 1 do
      fset h.hstage ((c * rows) + r) (float_of_int (Char.code (Bytes.get bytes r)))
    done;
    let sl = pmod (start + c) heat_slots in
    h.slot.(sl) <- start + c;
    h.versions.(sl) <- Book.version book ~k ~j:(start + c)
  done;
  ignore
    (Jsx.call t.d.queue "writeTexture"
       [| o [| ("texture", h.tex); ("origin", o [| ("x", i 0); ("y", i (pmod start heat_slots)) |]) |];
          h.hstage; o [| ("offset", i 0); ("bytesPerRow", i rows) |]; o [| ("width", i rows); ("height", i count) |] |])

(* Make groups [j0, j1] of level [k] resident, uploading the missing or
   changed ones in runs of consecutive slots. *)
let heat_upload t book ~k ~j0 ~j1 =
  heat_texture t (Book.rows book);
  let h = t.heat in
  if k <> h.level || (match h.book with Some b -> b != book | None -> true) then begin
    Array.fill h.slot 0 heat_slots min_int;
    h.level <- k;
    h.book <- Some book
  end;
  let a, b = Book.entries book k in
  let j1 = Int.min j1 (b - 1) and j = ref (Int.max j0 a) in
  while !j <= j1 do
    if resident t.heat book !j then incr j
    else begin
      let start = !j in
      j := run_end t.heat book ~start ~j1;
      write_columns t book ~k ~start ~count:(!j - start)
    end
  done

(* Shaders.heat's uniform block, field by field. Shaders have 24-bit floats,
   too coarse for bar or row numbers in the millions. So bars count from the
   first group on screen, and rows are measured from the plot's top edge. *)
let heat_uniforms u f book (v : View.t) (plot : View.rect) ~k ~j0 ~log ~stops ~bright =
  let set n x = fset u n x and int n x = fset u n (float_of_int x) in
  let bar0 = (j0 lsl k) - Book.origin book and tick = Book.tick book in
  let high = (if log then exp v.y1 else v.y1) /. tick and px = (v.y1 -. v.y0) /. plot.height in
  set 0 f.w; set 1 f.h; set 2 (v.x0 -. float_of_int bar0); set 3 (plot.width /. (v.x1 -. v.x0));
  set 4 plot.left; set 5 plot.top; set 6 (plot.left +. plot.width); set 7 (plot.top +. plot.height);
  set 8 (high -. float_of_int (Book.row0 book)); set 9 (if log then px else px /. tick);
  int 10 (Book.length book - bar0); int 11 (pmod j0 heat_slots); int 12 (1 lsl k);
  int 13 (Book.first book - bar0); set 14 high; int 15 (Book.rows book);
  set 16 (if log then 1. else 0.); int 17 heat_slots; int 18 bright;
  Array.iteri (fun m c -> set_color u (20 + (4 * m)) c) stops

let heatmap t book (v : View.t) (plot : View.rect) ~k ~log ~stops =
  let f = t.f in
  let j0, j1 = Book.visible book ~k ~x0:v.x0 ~x1:v.x1 in
  if j0 <= j1 then begin
    let bright = Book.brightest book ~k ~j0 ~j1 in
    heat_upload t book ~k ~j0 ~j1;
    heat_uniforms t.heat.huni f book v plot ~k ~j0 ~log ~stops ~bright;
    ignore (Jsx.call t.d.queue "writeBuffer" [| t.heat.hbuf; i 0; t.heat.huni |]);
    if scissor f plot then begin
      use f t.heat.hbind t.d.heat_pipe;
      draw f ~vertices:6 ~instances:1 ~first:0
    end
  end
