// Candles: tradecaml against TradingView Lightweight Charts 5.2.1, on the
// same bars, in the same page, with the same scripted phases (run.js).
// Both draw candles over a volume histogram and render on their own
// animation frame, so FPS and frame intervals are what to compare. Views
// are logical bar ranges on both: bar i at x = i.
const params = new URLSearchParams(location.search);
const lib = params.get('lib') || 'tradecaml';
const N = +(params.get('n') || 1000000);
document.getElementById('title').textContent =
  (lib === 'lwc' ? 'Lightweight Charts 5.2.1' : 'tradecaml ' + tradecaml.version) + ' · ' + N.toLocaleString() + ' candles';

// Bars from the shared walk, four steps each.
const cap = N + 100000;
const T = new Float64Array(cap), O = new Float64Array(cap), H = new Float64Array(cap),
      L = new Float64Array(cap), C = new Float64Array(cap), V = new Float64Array(cap);
{
  const [, ys] = walk(4 * N + 1), r = makeRng(7);
  for (let i = 0; i < N; i++) {
    let h = ys[4 * i], l = h;
    for (let k = 1; k <= 4; k++) { h = Math.max(h, ys[4 * i + k]); l = Math.min(l, ys[4 * i + k]); }
    T[i] = 1640995200 + 60 * i; O[i] = ys[4 * i]; C[i] = ys[4 * i + 4]; H[i] = h; L[i] = l;
    V[i] = Math.round(500 + 1500 * r());
  }
}
let len = N;

const el = document.getElementById('chart');
const t0 = performance.now();
let A;
if (lib === 'lwc') {
  const LW = LightweightCharts;
  // minBarSpacing lets it show every bar, like tradecaml's merged candles.
  const chart = LW.createChart(el, { autoSize: true, layout: { attributionLogo: false }, timeScale: { minBarSpacing: 0.0001 } });
  const s = chart.addSeries(LW.CandlestickSeries, {});
  const vol = chart.addSeries(LW.HistogramSeries, { priceScaleId: '', priceFormat: { type: 'volume' } });
  vol.priceScale().applyOptions({ scaleMargins: { top: 0.8, bottom: 0 } });
  s.priceScale().applyOptions({ scaleMargins: { top: 0.05, bottom: 0.25 } });
  const bars = new Array(len), vols = new Array(len);
  for (let i = 0; i < len; i++) {
    bars[i] = { time: T[i], open: O[i], high: H[i], low: L[i], close: C[i] };
    vols[i] = { time: T[i], value: V[i], color: C[i] >= O[i] ? '#26a69a80' : '#ef535080' };
  }
  s.setData(bars);
  vol.setData(vols);
  const ts = chart.timeScale();
  const put = i => {
    s.update({ time: T[i], open: O[i], high: H[i], low: L[i], close: C[i] });
    vol.update({ time: T[i], value: V[i], color: C[i] >= O[i] ? '#26a69a80' : '#ef535080' });
  };
  A = {
    span: () => { const r = ts.getVisibleLogicalRange(); return [r.from, r.to]; },
    view: (a, b) => ts.setVisibleLogicalRange({ from: a, to: b }),
    plotW: () => ts.width(), plotH: () => el.clientHeight - 30,
    cursor: (x, y) => {
      const k = Math.max(0, Math.min(len - 1, Math.round(ts.coordinateToLogical(x))));
      chart.setCrosshairPosition(s.coordinateToPrice(y) ?? C[k], T[k], s);
    },
    uncursor: () => chart.clearCrosshairPosition(),
    tick: () => put(len - 1), bar: () => put(len - 1),
  };
} else {
  const c = tradecaml.candleChart(el, {
    time: T.subarray(0, len), open: O.subarray(0, len), high: H.subarray(0, len), low: L.subarray(0, len),
    close: C.subarray(0, len), volume: V.subarray(0, len), theme: 'light', renderer: params.get('renderer') || 'webgpu',
    name: 'SIM' });
  A = {
    span: () => c.visibleRange(),
    view: (a, b) => c.setVisibleRange(a, b),
    plotW: () => el.clientWidth - 70, plotH: () => el.clientHeight - 28,
    cursor: (x, y) => c.setCrosshair(x, y),
    uncursor: () => c.clearCrosshair(),
    tick: () => c.tick(C[len - 1], 10),
    bar: () => c.appendBar(T[len - 1], O[len - 1], H[len - 1], L[len - 1], C[len - 1], V[len - 1]),
  };
}
const loadMs = performance.now() - t0;

const last = n => A.view(len - n - 0.5, len - 0.5);
const pan = f => { const [a, b] = A.span(); const d = (b - a) * f; A.view(a + d, b + d); };
const zoom = f => { const [a, b] = A.span(); const c = a + (b - a) * 0.6; A.view(c + (a - c) * f, c + (b - c) * f); };
const amp = () => 0.024 / devicePixelRatio;
const sweep = i => { const f = i / 90; A.cursor(A.plotW() * (0.5 + 0.45 * Math.sin(f)), A.plotH() * (0.5 + 0.4 * Math.cos(f * 1.3))); };
const live = (() => {
  const r = makeRng(99);
  return i => {
    const p = C[len - 1] * Math.exp(0.0004 * (r() + r() - 1));
    if (i % 10 === 9) {  // a new bar every ten frames
      T[len] = T[len - 1] + 60; O[len] = H[len] = L[len] = C[len] = p; V[len] = 10; len++;
      A.bar();
    } else {
      C[len - 1] = p; H[len - 1] = Math.max(H[len - 1], p); L[len - 1] = Math.min(L[len - 1], p); V[len - 1] += 10;
      A.tick();
    }
  };
})();
// Each phase starts with no crosshair, except where it's the point: a
// crosshair left on screen changes what a live tick costs (see the docs).
const clear = f => () => { A.uncursor(); f(); };
const panStep = i => pan(-amp() * Math.sin(i / 20));
const phases = [
  { name: 'Pan, last 150 bars', setup: clear(() => last(150)), step: panStep },
  { name: 'Pan, 2,000 bars', setup: clear(() => last(2000)), step: panStep },
  { name: 'Zoom 20,000 <-> 280 bars', setup: clear(() => last(20000)), step: i => zoom(i % 240 < 120 ? 0.965 : 1 / 0.965) },
  { name: 'Crosshair sweep, 2,000 bars', setup: clear(() => last(2000)), step: sweep },
  { name: 'Live tick', setup: clear(() => last(150)), step: live },
  { name: 'Live tick, crosshair shown', setup: clear(() => { last(150); A.cursor(A.plotW() * 0.5, A.plotH() * 0.5); }), step: live },
  { name: 'Pan, all bars in view', setup: clear(() => A.view(-0.5, len - 0.5)), step: panStep },
];
const run = () => runAll(phases, { library: lib, candles: N, loadMs });
document.getElementById('run').onclick = run;
if (params.get('bench') === '1') setTimeout(run, 800);
