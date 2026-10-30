// Runs the same five scripted phases as demo/main.ml against uPlot or
// TradingView Lightweight Charts and reports per-frame work and frame
// intervals (p50/p95/p99). "work" is the time our step call takes: uPlot
// renders synchronously inside it, Lightweight Charts defers drawing to its
// own animation frame, so for LWC the frame interval is the honest metric.

const params = new URLSearchParams(location.search);
const lib = params.get('lib') || 'uplot';
const N = +(params.get('n') || 1000000);
const PHASE_MS = 4000;
document.getElementById('title').textContent =
  (lib === 'lwc' ? 'Lightweight Charts 4.2.3' : 'uPlot 1.6.31') + ' · ' + N.toLocaleString() + ' pts';

const el = document.getElementById('chart');
const t0 = performance.now();
const [xs, ys] = walk(N);
const cap = N + 100000;
const X = new Float64Array(cap), Y = new Float64Array(cap);
X.set(xs); Y.set(ys);
let len = N;

function pct(a, p) {
  if (!a.length) return NaN;
  const s = [...a].sort((x, y) => x - y);
  return s[Math.max(0, Math.min(s.length - 1, Math.ceil(p * s.length) - 1))];
}
const summ = a => ({ n: a.length, p50: pct(a, .5), p95: pct(a, .95), p99: pct(a, .99), max: pct(a, 1) });

// ---- Adapters: expose view(x0, x1), fit(), cursor(x, y), append(x, y) ----
let A;
if (lib === 'uplot') {
  const u = new uPlot({
    width: el.clientWidth, height: el.clientHeight,
    scales: { x: { time: true } },
    series: [{}, { stroke: '#2962ff', width: 1.75, fill: 'rgba(41,98,255,0.12)', points: { show: false } }],
    legend: { show: false },
  }, [X.subarray(0, len), Y.subarray(0, len)], el);
  const rect = () => u.over.getBoundingClientRect();
  A = {
    span: () => [u.scales.x.min, u.scales.x.max],
    view: (a, b) => u.setScale('x', { min: a, max: b }),
    fit: () => u.setScale('x', { min: X[0], max: X[len - 1] }),
    plotW: () => rect().width, plotH: () => rect().height,
    cursor: (x, y) => u.setCursor({ left: x, top: y }),
    append: (x, y) => {
      X[len] = x; Y[len] = y; len++;
      const [a, b] = A.span();
      u.setData([X.subarray(0, len), Y.subarray(0, len)], false);
      u.setScale('x', { min: a + 60, max: b + 60 });
    },
  };
} else {
  const chart = LightweightCharts.createChart(el, { autoSize: true, layout: { attributionLogo: false } });
  const s = chart.addAreaSeries({
    lineColor: '#2962ff', lineWidth: 2,
    topColor: 'rgba(41,98,255,0.17)', bottomColor: 'rgba(41,98,255,0)',
  });
  const data = new Array(len);
  for (let i = 0; i < len; i++) data[i] = { time: X[i], value: Y[i] };
  s.setData(data);
  const ts = chart.timeScale();
  // Logical range = bar index range.
  A = {
    span: () => { const r = ts.getVisibleLogicalRange(); return [r.from, r.to]; },
    view: (a, b) => ts.setVisibleLogicalRange({ from: a, to: b }),
    fit: () => ts.fitContent(),
    plotW: () => ts.width(), plotH: () => el.clientHeight - 30,
    cursor: (x, y) => {
      const i = Math.round(ts.coordinateToLogical(x));
      const k = Math.max(0, Math.min(len - 1, i));
      const price = s.coordinateToPrice(y);
      chart.setCrosshairPosition(price ?? Y[k], X[k], s);
    },
    append: (x, y) => { X[len] = x; Y[len] = y; len++; s.update({ time: x, value: y }); },
  };
}
const loadMs = performance.now() - t0;

// ---- Phases (mirror demo/main.ml) ----
const pan = f => { const [a, b] = A.span(); const d = (b - a) * f; A.view(a + d, b + d); };
const zoom = f => { const [a, b] = A.span(); const c = a + (b - a) * 0.6; A.view(c + (a - c) * f, c + (b - c) * f); };
// The OCaml bench pans 2.4% of the plot width in CSS px, applied as device px.
const amp = () => 0.024 / devicePixelRatio;
const phases = [
  { name: 'Pan, all points in view', setup: () => A.fit(),
    step: i => pan(-amp() * Math.sin(i / 20) * (1 / 1)) },
  { name: 'Pan, 10% in view', setup: () => { A.fit(); zoom(0.1); },
    step: i => pan(-amp() * Math.sin(i / 20)) },
  { name: 'Zoom in/out', setup: () => A.fit(),
    step: i => zoom(i % 240 < 120 ? 0.965 : 1 / 0.965) },
  { name: 'Crosshair sweep', setup: () => A.fit(),
    step: i => { const f = i / 90; A.cursor(A.plotW() * (0.5 + 0.45 * Math.sin(f)), A.plotH() * (0.5 + 0.4 * Math.cos(f * 1.3))); } },
  { name: 'Live: append every frame', setup: () => A.fit(),
    step: (() => { const r = makeRng(99); return () => {
      const last = Y[len - 1];
      A.append(X[len - 1] + 60, last * Math.exp(0.0009 * (r() + r() - 1) * Math.sqrt(6)));
    }; })() },
];

function runPhase(p) {
  return new Promise(done => {
    p.setup();
    const work = [], iv = [];
    let start = -1, prev = -1, i = 0;
    const tick = ts => {
      if (start < 0) { start = prev = ts; requestAnimationFrame(tick); return; }
      if (ts - start >= PHASE_MS) {
        const I = summ(iv);
        done({ name: p.name, fps: iv.length * 1000 / (ts - start), work: summ(work), interval: I,
               dropped: iv.filter(v => v > I.p50 * 1.5).length });
        return;
      }
      iv.push(ts - prev); prev = ts;
      const a = performance.now();
      p.step(i++);
      work.push(performance.now() - a);
      requestAnimationFrame(tick);
    };
    requestAnimationFrame(tick);
  });
}

async function run() {
  const out = document.getElementById('out');
  out.textContent = 'Running…';
  const results = [];
  for (const p of phases) { results.push(await runPhase(p)); await new Promise(r => setTimeout(r, 250)); }
  const f = s => [s.p50, s.p95, s.p99].map(v => v.toFixed(2).padStart(6)).join(' ');
  out.textContent = `${document.getElementById('title').textContent}   load ${loadMs.toFixed(0)} ms` +
    (performance.memory ? `   heap ${(performance.memory.usedJSHeapSize / 1048576).toFixed(0)} MB` : '') +
    '\nphase                        fps   work p50/95/99         interval p50/95/99    slow\n' +
    results.map(r => `${r.name.padEnd(27)} ${r.fps.toFixed(0).padStart(4)}  ${f(r.work)}   ${f(r.interval)}  ${String(r.dropped).padStart(4)}`).join('\n');
  window.compareBench = { library: lib, points: N, loadMs, phases: results };
  console.log(JSON.stringify(window.compareBench));
}
document.getElementById('run').onclick = run;
if (params.get('bench') === '1') setTimeout(run, 800);
