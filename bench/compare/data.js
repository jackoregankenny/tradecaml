// JS port of src/market/gen.ml so every library charts identical data.
// OCaml evaluates `next r +. next r +. next r +. next r` right to left, so
// the four draws are summed in reverse order of generation here too.
function makeRng(seed) {
  let s = seed | 0 || 0x92d68ca2 | 0;
  return () => {
    s ^= s << 13; s ^= s >>> 17; s ^= s << 5;
    return (s >>> 0) / 4294967296;
  };
}

function walk(n, seed = 42, start = 1640995200, step = 60, p0 = 100) {
  const next = makeRng(seed);
  const xs = new Float64Array(n), ys = new Float64Array(n);
  const base = 0.0009, a = 0.06, b = 0.92, w = base * base * (1 - a - b);
  let v = base * base, p = p0;
  for (let i = 0; i < n; i++) {
    const g1 = next(), g2 = next(), g3 = next(), g4 = next();
    const z = (g4 + g3 + g2 + g1 - 2) * Math.sqrt(3);
    const ret = Math.sqrt(v) * z;
    v = w + a * ret * ret + b * v;
    p = p * Math.exp(ret);
    xs[i] = start + i * step;
    ys[i] = p;
  }
  return [xs, ys];
}
