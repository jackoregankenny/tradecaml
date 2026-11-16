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
   [rects] batches and [line]s, each clipped to its pane, then [end_frame]. *)

let shader =
  {|
struct U {
  size : vec2f,
  half_w : f32,
  base : f32,  // the fill runs from the line to this y
  color : vec4f,
  fill_top : vec4f,
  fill_bot : vec4f,
  plot : vec4f,
};
@group(0) @binding(0) var<uniform> u : U;
@group(0) @binding(1) var<storage, read> pts : array<vec2f>;

const BREAK : f32 = 1e29;

fn clip(p : vec2f) -> vec4f {
  return vec4f(p.x / u.size.x * 2.0 - 1.0, 1.0 - p.y / u.size.y * 2.0, 0.0, 1.0);
}

struct LineOut {
  @builtin(position) pos : vec4f,
  @location(0) p : vec2f,
  @location(1) @interpolate(flat) a : vec2f,
  @location(2) @interpolate(flat) b : vec2f,
};

@vertex fn vs_line(@builtin(vertex_index) vi : u32,
                   @builtin(instance_index) ii : u32) -> LineOut {
  let a = pts[ii];
  let b = pts[ii + 1u];
  var o : LineOut;
  o.a = a;
  o.b = b;
  if (a.x > BREAK || b.x > BREAK) {
    o.pos = vec4f(2.0, 2.0, 2.0, 1.0);
    o.p = a;
    return o;
  }
  let d = b - a;
  let len = length(d);
  var dir = vec2f(1.0, 0.0);
  if (len > 1e-4) { dir = d / len; }
  let n = vec2f(-dir.y, dir.x);
  let r = u.half_w + 1.0;
  var corner = array<vec2f, 6>(
    vec2f(0.0, -1.0), vec2f(1.0, -1.0), vec2f(0.0, 1.0),
    vec2f(0.0, 1.0), vec2f(1.0, -1.0), vec2f(1.0, 1.0));
  let c = corner[vi];
  let p = mix(a - dir * r, b + dir * r, c.x) + n * (c.y * r);
  o.pos = clip(p);
  o.p = p;
  return o;
}

@fragment fn fs_line(i : LineOut) -> @location(0) vec4f {
  let pa = i.p - i.a;
  let ba = i.b - i.a;
  let h = clamp(dot(pa, ba) / max(dot(ba, ba), 1e-8), 0.0, 1.0);
  let dist = length(pa - ba * h);
  let cov = clamp(u.half_w + 0.5 - dist, 0.0, 1.0);
  if (cov <= 0.0) { discard; }
  let a = u.color.a * cov;
  return vec4f(u.color.rgb * a, a);
}

struct FillOut {
  @builtin(position) pos : vec4f,
  @location(0) y : f32,
};

@vertex fn vs_fill(@builtin(vertex_index) vi : u32) -> FillOut {
  let i = vi / 2u;
  var p = pts[i];
  if (p.x > BREAK) {
    // Collapse onto a neighbour at the baseline.
    let q = select(pts[i + 1u], pts[max(i, 1u) - 1u], i > 0u);
    p = vec2f(q.x, u.base);
  }
  if ((vi & 1u) == 1u) { p.y = u.base; }
  var o : FillOut;
  o.pos = clip(p);
  o.y = p.y;
  return o;
}

@fragment fn fs_fill(i : FillOut) -> @location(0) vec4f {
  let t = clamp((i.y - u.plot.y) / max(u.plot.w - u.plot.y, 1.0), 0.0, 1.0);
  let c = mix(u.fill_top, u.fill_bot, t);
  return vec4f(c.rgb * c.a, c.a);
}
|}

let rect_shader =
  {|
struct R {
  size : vec2f,
  _pad : vec2f,
  colors : array<vec4f, 20>,
};
@group(0) @binding(0) var<uniform> u : R;
@group(0) @binding(1) var<storage, read> rs : array<f32>;

struct RectOut {
  @builtin(position) pos : vec4f,
  @location(0) @interpolate(flat) c : vec4f,
};

@vertex fn vs_rect(@builtin(vertex_index) vi : u32,
                   @builtin(instance_index) ii : u32) -> RectOut {
  let b = ii * 5u;
  var corner = array<vec2f, 6>(
    vec2f(0.0, 0.0), vec2f(1.0, 0.0), vec2f(0.0, 1.0),
    vec2f(0.0, 1.0), vec2f(1.0, 0.0), vec2f(1.0, 1.0));
  let c = corner[vi];
  let p = vec2f(mix(rs[b], rs[b + 2u], c.x), mix(rs[b + 1u], rs[b + 3u], c.y));
  let k = rs[b + 4u];
  var col : vec4f;
  if (k >= 100.0) {
    // Gradient kinds: 100 * family + level, 32 levels; families set opacity.
    let fam = floor(k / 100.0);
    let t = (k - fam * 100.0) / 31.0;
    var alpha = array<f32, 4>(0.85, 0.32, 0.42, 0.15);
    let rgb = select(mix(u.colors[14].rgb, u.colors[15].rgb, t * 2.0 - 1.0),
                     mix(u.colors[13].rgb, u.colors[14].rgb, t * 2.0), t < 0.5);
    col = vec4f(rgb, alpha[u32(fam) - 1u]);
  } else {
    col = u.colors[u32(k)];
  }
  var o : RectOut;
  o.pos = vec4f(p.x / u.size.x * 2.0 - 1.0, 1.0 - p.y / u.size.y * 2.0, 0.0, 1.0);
  o.c = vec4f(col.rgb * col.a, col.a);
  return o;
}

@fragment fn fs_rect(i : RectOut) -> @location(0) vec4f {
  return i.c;
}
|}

(* Liquidity heatmap: one quad over the plot. Each pixel finds its bar and
   price row and reads that depth column from a ring of columns in a
   texture (row r, slot j mod slots), then maps the size through a
   six-stop colour ramp. *)
let heat_shader =
  {|
struct H {
  size : vec2f,
  x0 : f32,  // bar = x0 + (px - left) / sx
  sx : f32,
  plot : vec4f,  // left, top, right, bottom
  y1 : f32,  // view y = y1 - (py - top) / sy
  sy : f32,
  n : f32,  // bars
  org : f32,  // their origin: group j holds physical positions [j g, (j + 1) g)
  g : f32,  // bars per group
  first : f32,  // first bar with depth
  tick : f32,
  row0 : f32,
  rows : f32,
  lg : f32,  // 1: the view's y is log price
  slots : f32,
  _pad : f32,
  stops : array<vec4f, 6>,
};
@group(0) @binding(0) var<uniform> h : H;
@group(0) @binding(1) var tex : texture_2d<f32>;

@vertex fn vs_heat(@builtin(vertex_index) vi : u32) -> @builtin(position) vec4f {
  var c = array<vec2f, 6>(vec2f(0.0, 0.0), vec2f(1.0, 0.0), vec2f(0.0, 1.0),
                          vec2f(0.0, 1.0), vec2f(1.0, 0.0), vec2f(1.0, 1.0));
  let p = mix(h.plot.xy, h.plot.zw, c[vi]);
  return vec4f(p.x / h.size.x * 2.0 - 1.0, 1.0 - p.y / h.size.y * 2.0, 0.0, 1.0);
}

fn ramp(v : f32) -> vec4f {
  let at = array<f32, 6>(0.0, 0.1, 0.32, 0.58, 0.82, 1.0);
  var c = h.stops[5];
  for (var k = 1; k < 6; k++) {
    if (v <= at[k]) {
      c = mix(h.stops[k - 1], h.stops[k], (v - at[k - 1]) / (at[k] - at[k - 1]));
      break;
    }
  }
  return c;
}

@fragment fn fs_heat(@builtin(position) p : vec4f) -> @location(0) vec4f {
  let i = floor(h.x0 + (p.x - h.plot.x) / h.sx + 0.5);
  if (i < h.first || i >= h.n) { discard; }
  let j = floor((i + h.org) / h.g);
  let slot = j - floor(j / h.slots) * h.slots;
  var y = h.y1 - (p.y - h.plot.y) / h.sy;
  if (h.lg > 0.5) { y = exp(y); }
  let r = floor(y / h.tick) - h.row0;
  if (r < 0.0 || r >= h.rows) { discard; }
  let v = textureLoad(tex, vec2i(i32(r), i32(slot)), 0).r;
  if (v <= 0.0) { discard; }
  let c = ramp(v);
  return vec4f(c.rgb * c.a, c.a);
}
|}

(* Trade bubbles: discs with a soft edge and a brighter rim, [x y r kind]
   each, coloured by kind from the rect palette. *)
let bubble_shader =
  {|
struct R {
  size : vec2f,
  _pad : vec2f,
  colors : array<vec4f, 20>,
};
@group(0) @binding(0) var<uniform> u : R;
@group(0) @binding(1) var<storage, read> bs : array<f32>;

struct BOut {
  @builtin(position) pos : vec4f,
  @location(0) p : vec2f,
  @location(1) @interpolate(flat) c : vec2f,
  @location(2) @interpolate(flat) r : f32,
  @location(3) @interpolate(flat) col : vec4f,
};

@vertex fn vs_bubble(@builtin(vertex_index) vi : u32,
                     @builtin(instance_index) ii : u32) -> BOut {
  let b = ii * 4u;
  let c = vec2f(bs[b], bs[b + 1u]);
  let r = bs[b + 2u];
  var corner = array<vec2f, 6>(
    vec2f(-1.0, -1.0), vec2f(1.0, -1.0), vec2f(-1.0, 1.0),
    vec2f(-1.0, 1.0), vec2f(1.0, -1.0), vec2f(1.0, 1.0));
  let p = c + corner[vi] * (r + 1.5);
  var o : BOut;
  o.pos = vec4f(p.x / u.size.x * 2.0 - 1.0, 1.0 - p.y / u.size.y * 2.0, 0.0, 1.0);
  o.p = p;
  o.c = c;
  o.r = r;
  o.col = u.colors[u32(bs[b + 3u])];
  return o;
}

@fragment fn fs_bubble(i : BOut) -> @location(0) vec4f {
  let d = length(i.p - i.c);
  let inside = clamp(i.r - d + 0.5, 0.0, 1.0);
  let rim = clamp(1.25 - abs(d - (i.r - 0.75)), 0.0, 1.0);
  let a = max(inside * 0.42, rim * 0.95) * i.col.a;
  return vec4f(i.col.rgb * a, a);
}
|}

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

type t = {
  canvas : Jsx.t;
  device : Jsx.t;
  mutable on_lost : unit -> unit;
  queue : Jsx.t;
  ctx : Jsx.t;
  line_pipe : Jsx.t;
  fill_pipe : Jsx.t;
  rect_pipe : Jsx.t;
  layout : Jsx.t;
  mutable lines : stream array;  (* one per line drawn in a frame *)
  rects : stream;
  rects_top : stream;  (* rectangles over the lines (markers) *)
  bubbles : stream;
  bubble_pipe : Jsx.t;
  heat_pipe : Jsx.t;
  heat_layout : Jsx.t;
  heat_ubuf : Jsx.t;
  heat_uni : Jsx.t;  (* Float32Array(44) *)
  mutable heat_tex : Jsx.t;
  mutable heat_bind : Jsx.t;
  mutable heat_rows : int;  (* texture width; 0 before the first use *)
  heat_slot : int array;  (* group held by each slot, or min_int *)
  mutable heat_level : int;
  mutable heat_epoch : int;
  mutable heat_stage : Jsx.t;  (* Uint8Array staging for uploads *)
  home : device;
}

and device = {
  dev : Jsx.t;
  dqueue : Jsx.t;
  format : Jsx.t;
  dlayout : Jsx.t;
  dheat_layout : Jsx.t;
  dline_pipe : Jsx.t;
  dfill_pipe : Jsx.t;
  drect_pipe : Jsx.t;
  dbubble_pipe : Jsx.t;
  dheat_pipe : Jsx.t;
  mutable users : t list;  (* canvases to tell when the device is lost *)
}

type frame = { enc : Jsx.t; pass : Jsx.t; w : float; h : float; mutable next_line : int }

let heat_slots = 2048

let available () =
  let nav = Jsx.get Jsx.global "navigator" in
  not (Jsx.is_nullish (Jsx.get nav "gpu"))

let o = Jsx.obj
let s = Jsx.str
let i = Jsx.int

let new_stream device =
  { ubuf =
      Jsx.call device "createBuffer"
        [| o [| ("size", i 336); ("usage", i (0x40 lor 0x8)) (* UNIFORM|COPY_DST *) |] |];
    uni = Jsx.float32_array 84; sbuf = Jsx.null; scap = 0; sbind = Jsx.null;
    stage = Jsx.float32_array 0 }

let ensure_stream t (st : stream) floats =
  if floats > st.scap then begin
    let cap = Int.max (Int.max floats 64) (2 * st.scap) in
    if st.scap > 0 then ignore (Jsx.call st.sbuf "destroy" [||]);
    st.sbuf <-
      Jsx.call t.device "createBuffer"
        [| o [| ("size", i (cap * 4)); ("usage", i (0x80 lor 0x8)) (* STORAGE|COPY_DST *) |] |];
    st.stage <- Jsx.float32_array cap;
    st.scap <- cap;
    st.sbind <-
      Jsx.call t.device "createBindGroup"
        [| o [| ("layout", t.layout);
                ("entries", Jsx.arr [|
                   o [| ("binding", i 0); ("resource", o [| ("buffer", st.ubuf) |]) |];
                   o [| ("binding", i 1); ("resource", o [| ("buffer", st.sbuf) |]) |] |]) |] |]
  end

(* ---- The page's device ----

   One adapter and device for every WebGPU canvas on the page, with the
   shaders and pipelines built once: browsers limit how many devices a page
   may hold, and pipelines are the slow part to create. Each canvas gets its
   own context, buffers and heatmap texture (see [create]). *)

let build_device gpu device =
  let format = Jsx.call gpu "getPreferredCanvasFormat" [||] in
  let module_ code = Jsx.call device "createShaderModule" [| o [| ("code", s code) |] |] in
  let lines_module = module_ shader and rect_module = module_ rect_shader in
  let heat_module = module_ heat_shader and bubble_module = module_ bubble_shader in
  let layout =
    Jsx.call device "createBindGroupLayout"
      [| o [| ("entries", Jsx.arr [|
         o [| ("binding", i 0); ("visibility", i 3);
              ("buffer", o [| ("type", s "uniform") |]) |];
         o [| ("binding", i 1); ("visibility", i 1);
              ("buffer", o [| ("type", s "read-only-storage") |]) |] |]) |] |]
  in
  let playout =
    Jsx.call device "createPipelineLayout"
      [| o [| ("bindGroupLayouts", Jsx.arr [| layout |]) |] |]
  in
  let comp src dst op =
    o [| ("srcFactor", s src); ("dstFactor", s dst); ("operation", s op) |]
  in
  let pipeline modul vs fs topology blend =
    Jsx.call device "createRenderPipeline"
      [| o [| ("layout", playout);
              ("vertex", o [| ("module", modul); ("entryPoint", s vs) |]);
              ("fragment", o [|
                 ("module", modul); ("entryPoint", s fs);
                 ("targets", Jsx.arr [| o [| ("format", format); ("blend", blend) |] |]) |]);
              ("primitive", o [| ("topology", s topology) |]) |] |]
  in
  let blend c a = o [| ("color", c); ("alpha", a) |] in
  let max_blend = blend (comp "one" "one" "max") (comp "one" "one" "max") in
  let under =
    blend (comp "one-minus-dst-alpha" "one" "add") (comp "one-minus-dst-alpha" "one" "add")
  in
  let over =
    blend (comp "one" "one-minus-src-alpha" "add") (comp "one" "one-minus-src-alpha" "add")
  in
  let heat_layout =
    Jsx.call device "createBindGroupLayout"
      [| o [| ("entries", Jsx.arr [|
         o [| ("binding", i 0); ("visibility", i 3);
              ("buffer", o [| ("type", s "uniform") |]) |];
         o [| ("binding", i 1); ("visibility", i 2);
              ("texture", o [| ("sampleType", s "float") |]) |] |]) |] |]
  in
  let heat_pipe =
    Jsx.call device "createRenderPipeline"
      [| o [| ("layout", Jsx.call device "createPipelineLayout"
                           [| o [| ("bindGroupLayouts", Jsx.arr [| heat_layout |]) |] |]);
              ("vertex", o [| ("module", heat_module); ("entryPoint", s "vs_heat") |]);
              ("fragment", o [|
                 ("module", heat_module); ("entryPoint", s "fs_heat");
                 ("targets", Jsx.arr [| o [| ("format", format); ("blend", over) |] |]) |]);
              ("primitive", o [| ("topology", s "triangle-list") |]) |] |]
  in
  { dev = device; dqueue = Jsx.get device "queue"; format; dlayout = layout; dheat_layout = heat_layout;
    dbubble_pipe = pipeline bubble_module "vs_bubble" "fs_bubble" "triangle-list" over;
    dheat_pipe = heat_pipe;
    dline_pipe = pipeline lines_module "vs_line" "fs_line" "triangle-list" max_blend;
    dfill_pipe = pipeline lines_module "vs_fill" "fs_fill" "triangle-strip" under;
    drect_pipe = pipeline rect_module "vs_rect" "fs_rect" "triangle-list" over; users = [] }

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
let ready gpu device =
  match build_device gpu device with
  | exception _ ->
      ignore (Jsx.call device "destroy" [||]);
      finish (Error "could not build the WebGPU pipelines")
  | d ->
      ignore (Jsx.call (Jsx.get device "lost") "then" [| Jsx.fn1 (fun _ -> lose d) |]);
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

let create canvas (k : (t, string) result -> unit) =
  with_device (function
    | Error e -> k (Error e)
    | Ok d ->
        let device = d.dev in
        let ctx = Jsx.call canvas "getContext" [| s "webgpu" |] in
        ignore
          (Jsx.call ctx "configure"
             [| o [| ("device", device); ("format", d.format); ("alphaMode", s "premultiplied") |] |]);
        let t =
          {
            canvas; device; queue = d.dqueue; ctx; on_lost = ignore; home = d;
            bubbles = new_stream device;
            bubble_pipe = d.dbubble_pipe;
            heat_pipe = d.dheat_pipe; heat_layout = d.dheat_layout;
            heat_ubuf =
              Jsx.call device "createBuffer"
                [| o [| ("size", i 176); ("usage", i (0x40 lor 0x8)) |] |];
            heat_uni = Jsx.float32_array 44; heat_tex = Jsx.null; heat_bind = Jsx.null;
            heat_rows = 0; heat_slot = Array.make heat_slots min_int; heat_level = -1;
            heat_epoch = -1; heat_stage = Jsx.uint8_array 0;
            line_pipe = d.dline_pipe; fill_pipe = d.dfill_pipe; rect_pipe = d.drect_pipe;
            layout = d.dlayout; lines = [||]; rects = new_stream device; rects_top = new_stream device;
          }
        in
        ensure_stream t t.rects 4096;
        d.users <- t :: d.users;
        k (Ok t))

let on_lost t f = t.on_lost <- f

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

let set_color (a : Jsx.t) off (c : Tradecaml.Theme.rgba) =
  fset a off (c.r);
  fset a (off + 1) (c.g);
  fset a (off + 2) (c.b);
  fset a (off + 3) (c.a)

(* ---- Frames ---- *)

let begin_frame t =
  let enc = Jsx.call t.device "createCommandEncoder" [||] in
  let view = Jsx.call (Jsx.call t.ctx "getCurrentTexture" [||]) "createView" [||] in
  let pass =
    Jsx.call enc "beginRenderPass"
      [| o [| ("colorAttachments", Jsx.arr [|
           o [| ("view", view); ("loadOp", s "clear"); ("storeOp", s "store");
                ("clearValue", o [| ("r", i 0); ("g", i 0); ("b", i 0); ("a", i 0) |]) |] |]) |] |]
  in
  { enc; pass; w = Jsx.fl t.canvas "width"; h = Jsx.fl t.canvas "height"; next_line = 0 }

let end_frame t f =
  ignore (Jsx.call f.pass "end" [||]);
  ignore (Jsx.call t.queue "submit" [| Jsx.arr [| Jsx.call f.enc "finish" [||] |] |])

(* Restrict drawing to [r] (device px); false when it is empty on screen. *)
let scissor f (r : Tradecaml.View.rect) =
  let x0 = Float.max 0. (Float.floor r.left) and y0 = Float.max 0. (Float.floor r.top) in
  let x1 = Float.min f.w (Float.ceil (r.left +. r.width))
  and y1 = Float.min f.h (Float.ceil (r.top +. r.height)) in
  x1 > x0 && y1 > y0
  && begin
    ignore
      (Jsx.call f.pass "setScissorRect"
         [| Jsx.num x0; Jsx.num y0; Jsx.num (x1 -. x0); Jsx.num (y1 -. y0) |]);
    true
  end

(* Rectangles [first, first + count) of [rs], clipped to [clip]. *)
(* Rectangle batches arrive through an iterator, [batches emit] calling
   [emit rects first count clip] once per batch: the chart's batches
   change every frame and an iterator needs no list to hold them. *)
type batches = (Float.Array.t -> int -> int -> Tradecaml.View.rect -> unit) -> unit

let batch_total (batches : batches) =
  let n = ref 0 in
  batches (fun _ _ count _ -> n := !n + count);
  !n

(* Every batch's rectangles, end to end, into the stream's staging array. *)
let stage_batches (st : stream) (batches : batches) =
  let stride = Tradecaml.Candles.stride and at = ref 0 in
  batches (fun rs first count _ ->
      let base = !at * stride and src = first * stride in
      for k = 0 to (count * stride) - 1 do
        fset st.stage (base + k) (Float.Array.unsafe_get rs (src + k))
      done;
      at := !at + count)

let draw_batches f (batches : batches) =
  let first = ref 0 in
  batches (fun _ _ count clip ->
      if count > 0 && scissor f clip then
        ignore (Jsx.call f.pass "draw" [| Jsx.int 6; Jsx.int count; Jsx.int 0; Jsx.int !first |]);
      first := !first + count)

(* Every rectangle batch of the frame (candles, volume, histograms) in one
   buffer: call once per frame, plus once with [~top:true] for rectangles
   drawn over the lines. [colors] is indexed by Candles kind. *)
let rects ?(top = false) t f ~(colors : Tradecaml.Theme.rgba array) (batches : batches) =
  let st = if top then t.rects_top else t.rects in
  let total = batch_total batches in
  if total > 0 then begin
    let u = st.uni in
    fset u 0 f.w;
    fset u 1 f.h;
    for k = 0 to Int.min 20 (Array.length colors) - 1 do
      set_color u (4 + (4 * k)) colors.(k)
    done;
    ignore (Jsx.call t.queue "writeBuffer" [| st.ubuf; Jsx.int 0; u |]);
    ensure_stream t st (total * Tradecaml.Candles.stride);
    stage_batches st batches;
    ignore
      (Jsx.call t.queue "writeBuffer"
         [| st.sbuf; Jsx.int 0; st.stage; Jsx.int 0; Jsx.int (total * Tradecaml.Candles.stride) |]);
    ignore (Jsx.call f.pass "setBindGroup" [| Jsx.int 0; st.sbind |]);
    ignore (Jsx.call f.pass "setPipeline" [| t.rect_pipe |]);
    draw_batches f batches
  end

let transparent = Tradecaml.Theme.rgb ~a:0. 0

(* One polyline ([pts]/[n] in device px, see Lod), [width] device px wide,
   with an optional gradient fill from the line to y = [base] (default the
   bottom of [clip]); the gradient runs top to bottom of [clip]. *)
let line t f ~(color : Tradecaml.Theme.rgba) ~width ?fill ?base ~(clip : Tradecaml.View.rect) pts n =
  if n >= 2 then begin
    let slot = f.next_line in
    f.next_line <- slot + 1;
    if slot >= Array.length t.lines then
      t.lines <- Array.append t.lines (Array.init (slot + 1 - Array.length t.lines) (fun _ -> new_stream t.device));
    let st = t.lines.(slot) in
    let u = st.uni in
    let top, bottom = match fill with Some (a, b) -> (a, b) | None -> (transparent, transparent) in
    fset u 0 f.w;
    fset u 1 f.h;
    fset u 2 (width *. 0.5);
    fset u 3 (match base with Some b -> b | None -> clip.top +. clip.height);
    set_color u 4 color;
    set_color u 8 top;
    set_color u 12 bottom;
    fset u 16 clip.left;
    fset u 17 clip.top;
    fset u 18 (clip.left +. clip.width);
    fset u 19 (clip.top +. clip.height);
    ignore (Jsx.call t.queue "writeBuffer" [| st.ubuf; Jsx.int 0; u |]);
    ensure_stream t st (2 * n);
    let stage = st.stage in
    for k = 0 to (2 * n) - 1 do
      fset stage k (Float.Array.unsafe_get pts k)
    done;
    ignore (Jsx.call t.queue "writeBuffer" [| st.sbuf; Jsx.int 0; stage; Jsx.int 0; Jsx.int (2 * n) |]);
    if scissor f clip then begin
      ignore (Jsx.call f.pass "setBindGroup" [| Jsx.int 0; st.sbind |]);
      ignore (Jsx.call f.pass "setPipeline" [| t.line_pipe |]);
      ignore (Jsx.call f.pass "draw" [| Jsx.int 6; Jsx.int (n - 1) |]);
      if top.a > 0. || bottom.a > 0. then begin
        ignore (Jsx.call f.pass "setPipeline" [| t.fill_pipe |]);
        ignore (Jsx.call f.pass "draw" [| Jsx.int (2 * n) |])
      end
    end
  end

(* ---- Liquidity heatmap ---- *)

module Book = Tradecaml.Book

(* The texture: [rows] texels wide, one row per slot. *)
let heat_texture t rows =
  if rows <> t.heat_rows then begin
    if t.heat_rows > 0 then ignore (Jsx.call t.heat_tex "destroy" [||]);
    t.heat_tex <-
      Jsx.call t.device "createTexture"
        [| o [| ("size", o [| ("width", i rows); ("height", i heat_slots) |]);
                ("format", s "r8unorm"); ("usage", i (0x2 lor 0x4)) (* COPY_DST|TEXTURE_BINDING *) |] |];
    t.heat_bind <-
      Jsx.call t.device "createBindGroup"
        [| o [| ("layout", t.heat_layout);
                ("entries", Jsx.arr [|
                   o [| ("binding", i 0); ("resource", o [| ("buffer", t.heat_ubuf) |]) |];
                   o [| ("binding", i 1); ("resource", Jsx.call t.heat_tex "createView" [||]) |] |]) |] |];
    t.heat_rows <- rows;
    Array.fill t.heat_slot 0 heat_slots min_int
  end

let pmod a b = ((a mod b) + b) mod b

(* Make groups [j0, j1] of level [k] resident, uploading the missing or
   changed ones in runs of consecutive slots. *)
let heat_upload t book ~k ~j0 ~j1 =
  let rows = Book.rows book in
  heat_texture t rows;
  if k <> t.heat_level || Book.epoch book <> t.heat_epoch then begin
    Array.fill t.heat_slot 0 heat_slots min_int;
    t.heat_level <- k;
    t.heat_epoch <- Book.epoch book
  end;
  (* Groups touched by the last sync are stale. *)
  let fr = Book.front book in
  if fr < max_int then begin
    let jf = fr asr k in
    Array.iteri (fun sl j -> if j = jf then t.heat_slot.(sl) <- min_int) t.heat_slot
  end;
  let ch = Book.changed book in
  if ch < max_int then begin
    let from = (ch + Book.origin book) asr k in
    Array.iteri (fun sl j -> if j >= from then t.heat_slot.(sl) <- min_int) t.heat_slot
  end;
  Book.prepare book k;
  let a, b = Book.entries book k in
  let j0 = Int.max j0 a and j1 = Int.min j1 (b - 1) in
  let j = ref j0 in
  while !j <= j1 do
    if t.heat_slot.(pmod !j heat_slots) = !j then incr j
    else begin
      (* A run of missing groups that doesn't wrap around the ring. *)
      let start = !j in
      let slot0 = pmod start heat_slots in
      while !j <= j1 && t.heat_slot.(pmod !j heat_slots) <> !j && pmod !j heat_slots >= slot0
            && !j - start < heat_slots do
        incr j
      done;
      let count = !j - start in
      let need = count * rows in
      if Jsx.fl t.heat_stage "length" < float_of_int need then t.heat_stage <- Jsx.uint8_array (need + (need / 2));
      let st = t.heat_stage in
      for c = 0 to count - 1 do
        let bytes, off = Book.column book ~k ~j:(start + c) in
        let base = c * rows in
        for r = 0 to rows - 1 do
          fset st (base + r) (float_of_int (Char.code (Bytes.unsafe_get bytes (off + r))))
        done;
        t.heat_slot.(pmod (start + c) heat_slots) <- start + c
      done;
      ignore
        (Jsx.call t.queue "writeTexture"
           [| o [| ("texture", t.heat_tex); ("origin", o [| ("x", i 0); ("y", i slot0) |]) |];
              st; o [| ("offset", i 0); ("bytesPerRow", i rows) |];
              o [| ("width", i rows); ("height", i count) |] |])
    end
  done

(* Draw the heatmap over [plot] for view [v] (bars on x), groups of
   [2^k] bars; [stops] are the six colours of the ramp. *)
let heatmap t f book (v : Tradecaml.View.t) (plot : Tradecaml.View.rect) ~k ~log
    ~(stops : Tradecaml.Theme.rgba array) =
  let n = Book.length book in
  if n > Book.first book && Book.rows book > 0 then begin
    let sx = plot.width /. (v.x1 -. v.x0) in
    let org = Book.origin book in
    let i0 = Int.max (Book.first book) (int_of_float (Float.floor v.x0)) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil v.x1)) in
    if i0 <= i1 then begin
      heat_upload t book ~k ~j0:((i0 + org) asr k) ~j1:((i1 + org) asr k);
      let u = t.heat_uni in
      fset u 0 f.w; fset u 1 f.h; fset u 2 v.x0; fset u 3 sx;
      fset u 4 plot.left; fset u 5 plot.top; fset u 6 (plot.left +. plot.width); fset u 7 (plot.top +. plot.height);
      fset u 8 v.y1; fset u 9 (plot.height /. (v.y1 -. v.y0)); fset u 10 (float_of_int n);
      fset u 11 (float_of_int org); fset u 12 (float_of_int (1 lsl k)); fset u 13 (float_of_int (Book.first book));
      fset u 14 (Book.tick book); fset u 15 (float_of_int (Book.row0 book)); fset u 16 (float_of_int (Book.rows book));
      fset u 17 (if log then 1. else 0.); fset u 18 (float_of_int heat_slots); fset u 19 0.;
      Array.iteri (fun m c -> set_color u (20 + (4 * m)) c) stops;
      ignore (Jsx.call t.queue "writeBuffer" [| t.heat_ubuf; Jsx.int 0; u |]);
      if scissor f plot then begin
        ignore (Jsx.call f.pass "setPipeline" [| t.heat_pipe |]);
        ignore (Jsx.call f.pass "setBindGroup" [| Jsx.int 0; t.heat_bind |]);
        ignore (Jsx.call f.pass "draw" [| Jsx.int 6 |])
      end
    end
  end

(* Bubbles [x y r kind] x [count], clipped to [clip]. *)
let bubbles t f ~(colors : Tradecaml.Theme.rgba array) bs ~count ~(clip : Tradecaml.View.rect) =
  if count > 0 then begin
    let st = t.bubbles in
    let u = st.uni in
    fset u 0 f.w;
    fset u 1 f.h;
    for k = 0 to Int.min 20 (Array.length colors) - 1 do
      set_color u (4 + (4 * k)) colors.(k)
    done;
    ignore (Jsx.call t.queue "writeBuffer" [| st.ubuf; Jsx.int 0; u |]);
    ensure_stream t st (count * 4);
    for k = 0 to (count * 4) - 1 do
      fset st.stage k (Float.Array.unsafe_get bs k)
    done;
    ignore (Jsx.call t.queue "writeBuffer" [| st.sbuf; Jsx.int 0; st.stage; Jsx.int 0; Jsx.int (count * 4) |]);
    if scissor f clip then begin
      ignore (Jsx.call f.pass "setBindGroup" [| Jsx.int 0; st.sbind |]);
      ignore (Jsx.call f.pass "setPipeline" [| t.bubble_pipe |]);
      ignore (Jsx.call f.pass "draw" [| Jsx.int 6; Jsx.int count |])
    end
  end

(* Free this canvas's buffers and texture; the shared device stays. *)
let destroy t =
  t.home.users <- List.filter (fun u -> u != t) t.home.users;
  let free (st : stream) =
    ignore (Jsx.call st.ubuf "destroy" [||]);
    if st.scap > 0 then ignore (Jsx.call st.sbuf "destroy" [||])
  in
  List.iter free (t.rects :: t.rects_top :: t.bubbles :: Array.to_list t.lines);
  ignore (Jsx.call t.heat_ubuf "destroy" [||]);
  if t.heat_rows > 0 then ignore (Jsx.call t.heat_tex "destroy" [||]);
  ignore (Jsx.call t.ctx "unconfigure" [||])
