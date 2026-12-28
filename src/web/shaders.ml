(* The WGSL for Gpu's pipelines. Every module starts with [prelude]; rects
   and bubbles also share their uniform block, [palette]. *)

let prelude =
  {|
// Device px to clip space.
fn ndc(p : vec2f, size : vec2f) -> vec4f {
  return vec4f(p.x / size.x * 2.0 - 1.0, 1.0 - p.y / size.y * 2.0, 0.0, 1.0);
}

// Two triangles over [0, 1]^2, by vertex index.
fn quad(vi : u32) -> vec2f {
  var c = array<vec2f, 6>(vec2f(0.0, 0.0), vec2f(1.0, 0.0), vec2f(0.0, 1.0),
                          vec2f(0.0, 1.0), vec2f(1.0, 0.0), vec2f(1.0, 1.0));
  return c[vi];
}

// The targets are premultiplied.
fn premul(c : vec4f) -> vec4f {
  return vec4f(c.rgb * c.a, c.a);
}
|}

let palette =
  {|
struct R {
  size : vec2f,
  _pad : vec2f,
  colors : array<vec4f, 20>,
};
@group(0) @binding(0) var<uniform> u : R;
@group(0) @binding(1) var<storage, read> data : array<f32>;
|}

(* [a]'s elements as WGSL literals, for an array constructor. Four
   decimals hold every constant used. *)
let floats a = String.concat ", " (Array.to_list (Array.map (Tradecaml.Text.fixed 4) a))

(* Lines: one quad per segment around a capsule, coverage from the
   distance to the segment. The fill under them is a strip from each
   point down to [base]. *)
let lines =
  prelude
  ^ {|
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
  let c = quad(vi) * vec2f(1.0, 2.0) - vec2f(0.0, 1.0);
  let p = mix(a - dir * r, b + dir * r, c.x) + n * (c.y * r);
  o.pos = ndc(p, u.size);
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
  return premul(vec4f(u.color.rgb, u.color.a * cov));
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
  o.pos = ndc(p, u.size);
  o.y = p.y;
  return o;
}

@fragment fn fs_fill(i : FillOut) -> @location(0) vec4f {
  let t = clamp((i.y - u.plot.y) / max(u.plot.w - u.plot.y, 1.0), 0.0, 1.0);
  return premul(mix(u.fill_top, u.fill_bot, t));
}
|}

(* Rectangles [x0 y0 x1 y1 kind], one quad each. Kinds from 100 are
   gradients along the theme's ramp (colours 13 to 15). *)
let rects =
  prelude ^ palette
  ^ {|
struct RectOut {
  @builtin(position) pos : vec4f,
  @location(0) @interpolate(flat) c : vec4f,
};

@vertex fn vs_rect(@builtin(vertex_index) vi : u32,
                   @builtin(instance_index) ii : u32) -> RectOut {
  let b = ii * 5u;
  let c = quad(vi);
  let p = vec2f(mix(data[b], data[b + 2u], c.x), mix(data[b + 1u], data[b + 3u], c.y));
  let k = data[b + 4u];
  var col : vec4f;
  if (k >= 100.0) {
    // 100 * family + level, 32 levels; families set opacity.
    let fam = floor(k / 100.0);
    let t = (k - fam * 100.0) / 31.0;
    var alpha = array<f32, 4>(|}
  ^ floats Ramp.kind_alpha
  ^ {|);
    let rgb = select(mix(u.colors[14].rgb, u.colors[15].rgb, t * 2.0 - 1.0),
                     mix(u.colors[13].rgb, u.colors[14].rgb, t * 2.0), t < 0.5);
    col = vec4f(rgb, alpha[u32(fam) - 1u]);
  } else {
    col = u.colors[u32(k)];
  }
  var o : RectOut;
  o.pos = ndc(p, u.size);
  o.c = premul(col);
  return o;
}

@fragment fn fs_rect(i : RectOut) -> @location(0) vec4f {
  return i.c;
}
|}

(* Trade bubbles [x y r kind]: discs with a soft edge and a brighter rim. *)
let bubbles =
  prelude ^ palette
  ^ {|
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
  let c = vec2f(data[b], data[b + 1u]);
  let r = data[b + 2u];
  let p = c + (quad(vi) * 2.0 - 1.0) * (r + 1.5);
  var o : BOut;
  o.pos = ndc(p, u.size);
  o.p = p;
  o.c = c;
  o.r = r;
  o.col = u.colors[u32(data[b + 3u])];
  return o;
}

@fragment fn fs_bubble(i : BOut) -> @location(0) vec4f {
  let d = length(i.p - i.c);
  let inside = clamp(i.r - d + 0.5, 0.0, 1.0);
  let rim = clamp(1.25 - abs(d - (i.r - 0.75)), 0.0, 1.0);
  return premul(vec4f(i.col.rgb, max(inside * 0.42, rim * 0.95) * i.col.a));
}
|}

(* Liquidity heatmap: one quad over the plot. Each pixel finds its bar and
   price row and reads that depth column from a ring of columns in a
   texture (row r, slot j mod slots), then maps the size through the
   six-stop ramp. *)
let heat =
  prelude
  ^ {|
struct H {
  size : vec2f,
  x0 : f32,  // bar = x0 + (px - left) / sx, from the first group on screen
  sx : f32,
  plot : vec4f,  // left, top, right, bottom
  row : f32,  // the row at the plot's top edge
  step : f32,  // rows per px, or log price per px
  n : f32,  // bars
  slot : f32,  // the first group's
  g : f32,  // bars per group
  first : f32,  // first bar with depth
  high : f32,  // the top edge's price in ticks
  rows : f32,
  lg : f32,  // 1: the view's y is log price
  slots : f32,
  bright : f32,
  stops : array<vec4f, 6>,
};
@group(0) @binding(0) var<uniform> h : H;
@group(0) @binding(1) var tex : texture_2d<f32>;

@vertex fn vs_heat(@builtin(vertex_index) vi : u32) -> @builtin(position) vec4f {
  return ndc(mix(h.plot.xy, h.plot.zw, quad(vi)), h.size);
}

fn ramp(v : f32) -> vec4f {
  let at = array<f32, 6>(|}
  ^ floats Ramp.heat_at
  ^ {|);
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
  let j = h.slot + floor(i / h.g);
  let slot = j - floor(j / h.slots) * h.slots;
  var down = (p.y - h.plot.y) * h.step;
  if (h.lg > 0.5) { down = h.high * (1.0 - exp(-down)); }
  let r = floor(h.row - down);
  if (r < 0.0 || r >= h.rows) { discard; }
  let v = textureLoad(tex, vec2i(i32(r), i32(slot)), 0).r;
  if (v <= 0.0) { discard; }
  return premul(ramp(exp2((round(v * 255.0) - h.bright) / 8.0)));
}
|}
