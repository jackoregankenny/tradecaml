// Lines: the same five scripted phases as demo/speed.ml against uPlot or
// TradingView Lightweight Charts (runner and report in run.js). uPlot
// renders synchronously inside the step, Lightweight Charts on its own
// animation frame, so for LWC the frame interval is the honest metric.

const params = new URLSearchParams(location.search);
const lib = params.get('lib') || 'uplot';
const N = +(params.get('n') || 1000000);
document.getElementById('title').textContent =
  (lib === 'lwc' ? 'Lightweight Charts 4.2.3' : 'uPlot 1.6.31') + ' · ' + N.toLocaleString() + ' pts';

const el = document.getElementById('chart');
const t0 = performance.now();
const [xs, ys] = walk(N);
const cap = N + 100000;
const X = new Float64Array(cap), Y = new Float64Array(cap);
X.set(xs); Y.set(ys);
let len = N;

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

// ---- Phases (mirror demo/speed.ml) ----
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

const run = () => runAll(phases, { library: lib, points: N, loadMs });
document.getElementById('run').onclick = run;
if (params.get('bench') === '1') setTimeout(run, 800);
