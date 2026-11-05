// Shared by the comparison pages: run scripted phases for PHASE_MS each,
// one step per animation frame, and report per-frame step time ("work")
// and frame intervals, p50/p95/p99. Libraries that draw on their own
// animation frame do their drawing outside "work", so for them the frame
// interval and FPS are the honest measure.
const PHASE_MS = 4000;

function pct(a, p) {
  if (!a.length) return NaN;
  const s = [...a].sort((x, y) => x - y);
  return s[Math.max(0, Math.min(s.length - 1, Math.ceil(p * s.length) - 1))];
}
const summ = a => ({ n: a.length, p50: pct(a, .5), p95: pct(a, .95), p99: pct(a, .99), max: pct(a, 1) });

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

// Run [phases] and show the table; results also go to window.compareBench.
async function runAll(phases, info) {
  const out = document.getElementById('out');
  out.textContent = 'Running…';
  const results = [];
  for (const p of phases) { results.push(await runPhase(p)); await new Promise(r => setTimeout(r, 250)); }
  const f = s => [s.p50, s.p95, s.p99].map(v => v.toFixed(2).padStart(6)).join(' ');
  const heap = performance.memory ? performance.memory.usedJSHeapSize / 1048576 : NaN;
  out.textContent = `${document.getElementById('title').textContent}   load ${info.loadMs.toFixed(0)} ms` +
    (heap ? `   heap ${heap.toFixed(0)} MB` : '') +
    '\nphase                          fps   work p50/95/99         interval p50/95/99    slow\n' +
    results.map(r => `${r.name.padEnd(29)} ${r.fps.toFixed(0).padStart(4)}  ${f(r.work)}   ${f(r.interval)}  ${String(r.dropped).padStart(4)}`).join('\n');
  window.compareBench = { ...info, heapMB: heap, phases: results };
  console.log(JSON.stringify(window.compareBench));
}
