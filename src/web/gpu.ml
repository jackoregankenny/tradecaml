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
  queue : Jsx.t;
  ctx : Jsx.t;
  line_pipe : Jsx.t;
  fill_pipe : Jsx.t;
  rect_pipe : Jsx.t;
  layout : Jsx.t;
  mutable lines : stream array;  (* one per line drawn in a frame *)
  rects : stream;
  rects_top : stream;  (* rectangles over the lines (markers) *)
}

type frame = { enc : Jsx.t; pass : Jsx.t; w : float; h : float; mutable next_line : int }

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

let create canvas (k : (t, string) result -> unit) =
  if not (available ()) then k (Error "navigator.gpu is not available")
  else begin
    let gpu = Jsx.get (Jsx.get Jsx.global "navigator") "gpu" in
    let fail e = k (Error (Jsx.to_string (Jsx.call e "toString" [||]))) in
    let then_ p f = ignore (Jsx.call p "then" [| Jsx.fn1 f; Jsx.fn1 fail |]) in
    then_
      (Jsx.call gpu "requestAdapter" [| o [| ("powerPreference", s "high-performance") |] |])
      (fun adapter ->
        if Jsx.is_nullish adapter then k (Error "no WebGPU adapter")
        else
          then_ (Jsx.call adapter "requestDevice" [||]) (fun device ->
              let ctx = Jsx.call canvas "getContext" [| s "webgpu" |] in
              let format = Jsx.call gpu "getPreferredCanvasFormat" [||] in
              ignore
                (Jsx.call ctx "configure"
                   [| o [| ("device", device); ("format", format);
                           ("alphaMode", s "premultiplied") |] |]);
              let module_ code = Jsx.call device "createShaderModule" [| o [| ("code", s code) |] |] in
              let lines_module = module_ shader and rect_module = module_ rect_shader in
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
              let t =
                {
                  canvas; device; queue = Jsx.get device "queue"; ctx;
                  line_pipe = pipeline lines_module "vs_line" "fs_line" "triangle-list" max_blend;
                  fill_pipe = pipeline lines_module "vs_fill" "fs_fill" "triangle-strip" under;
                  rect_pipe = pipeline rect_module "vs_rect" "fs_rect" "triangle-list" over;
                  layout; lines = [||]; rects = new_stream device; rects_top = new_stream device;
                }
              in
              ensure_stream t t.rects 4096;
              k (Ok t)))
  end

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
type batch = { rs : Float.Array.t; first : int; count : int; clip : Tradecaml.View.rect }

(* Every rectangle batch of the frame (candles, volume, histograms), in one
   buffer: call once per frame, plus once with [~top:true] for rectangles
   drawn over the lines. [colors] is indexed by Candles kind. *)
let rects ?(top = false) t f ~(colors : Tradecaml.Theme.rgba array) (batches : batch list) =
  let st = if top then t.rects_top else t.rects in
  let stride = Tradecaml.Candles.stride in
  let total = List.fold_left (fun a b -> a + b.count) 0 batches in
  if total > 0 then begin
    let u = st.uni in
    fset u 0 f.w;
    fset u 1 f.h;
    for k = 0 to Int.min 20 (Array.length colors) - 1 do
      set_color u (4 + (4 * k)) colors.(k)
    done;
    ignore (Jsx.call t.queue "writeBuffer" [| st.ubuf; Jsx.int 0; u |]);
    ensure_stream t st (total * stride);
    let stage = st.stage in
    let at = ref 0 in
    List.iter
      (fun b ->
        let base = !at * stride and src = b.first * stride in
        for k = 0 to (b.count * stride) - 1 do
          fset stage (base + k) (Float.Array.unsafe_get b.rs (src + k))
        done;
        at := !at + b.count)
      batches;
    ignore
      (Jsx.call t.queue "writeBuffer"
         [| st.sbuf; Jsx.int 0; stage; Jsx.int 0; Jsx.int (total * stride) |]);
    ignore (Jsx.call f.pass "setBindGroup" [| Jsx.int 0; st.sbind |]);
    ignore (Jsx.call f.pass "setPipeline" [| t.rect_pipe |]);
    let first = ref 0 in
    List.iter
      (fun b ->
        if b.count > 0 && scissor f b.clip then
          ignore
            (Jsx.call f.pass "draw" [| Jsx.int 6; Jsx.int b.count; Jsx.int 0; Jsx.int !first |]);
        first := !first + b.count)
      batches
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

let destroy t = ignore (Jsx.call t.device "destroy" [||])
