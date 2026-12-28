const assert = require("node:assert/strict");
let next, drawing = false, observers = 0;
globalThis.devicePixelRatio = 2;
globalThis.requestAnimationFrame = f => { assert(!next); next = f };
function frame(ms) {
  const f = next;
  next = null;
  drawing = true;
  try { f(ms) } finally { drawing = false }
}

class Recording {
  calls = [];
  stack = [];
  bounds = undefined;
  path = undefined;
  fillRect(...args) { assert(drawing); this.calls.push(["rect", ...args, this.fillStyle]) }
  save() { this.stack.push(this.bounds) }
  restore() { this.bounds = this.stack.pop() }
  beginPath() {}
  rect(...bounds) { this.path = bounds }
  clip() { this.bounds = this.path }
  measureText(s) { return {width: [...s].length * 14} }
  fillText(s, x, y) {
    assert(drawing);
    const [left, top, width, height] = this.bounds;
    const w = this.measureText(s).width;
    const start = x - (this.textAlign === "left" ? 0 : this.textAlign === "right" ? w : w / 2);
    assert(start >= left && start + w <= left + width && y >= top && y < top + height);
    this.calls.push(["text", s, x, y, this.fillStyle])
  }
  texts() { return this.calls.filter(c => c[0] === "text").map(c => c[1]) }
  rows() { return [...new Set(this.calls.filter(c => c[0] === "rect" && c[4] > 1).map(c => c[2]))] }
  reset() { assert.equal(this.stack.length, 0); this.calls.length = 0 }
}

class Element {
  style = {};
  attrs = {};
  listeners = {};
  children = Object.assign([], {item(i) { return this[i] }});
  clientWidth = 350;
  clientHeight = 105;
  value = "";
  constructor(tag) { this.tag = tag }
  appendChild(node) { node.parent = this; this.children.push(node) }
  insertBefore(node, next) { node.parent = this; const i = this.children.indexOf(next); this.children.splice(i < 0 ? this.children.length : i, 0, node) }
  remove() { this.parent.children.splice(this.parent.children.indexOf(this), 1) }
  set textContent(s) { this.content = s; this.children.length = 0 }
  get textContent() { return (this.content || "") + this.children.map(c => c.textContent).join("") }
  setAttribute(k,v) { this.attrs[k] = v }
  removeAttribute(k) { delete this.attrs[k] }
  getContext() { return this.ctx = new Recording() }
  getBoundingClientRect() { return {left:0, top:0, width:this.clientWidth, height:this.clientHeight} }
  addEventListener(k,f) { this.listeners[k] = f }
  removeEventListener(k,f) { assert.equal(f, this.listeners[k]); delete this.listeners[k] }
  setPointerCapture() {}
  scrollIntoView() {}
  focus() { document.activeElement = this; this.fire("focus") }
  fire(k, props) {
    const e = {button:0, pointerId:1, clientX:0, clientY:0, deltaX:0, deltaY:0, preventDefault(){}, ...props};
    e.offsetX = e.clientX; e.offsetY = e.clientY;
    (this.listeners[k] || this["on" + k])?.(e)
  }
  key(key, props) { this.fire("keydown", {key, ...props}) }
}
globalThis.ResizeObserver = class {
  constructor(callback) { this.callback = callback }
  observe(root) { this.root = root; root.resize = () => this.callback([{}]); observers++ }
  disconnect() { delete this.root.resize; observers-- }
};
globalThis.document = Object.assign(new Element(), {body:new Element("body"), createElement: tag => new Element(tag)});
// Exercise the real demo entry point in a fresh process for each theme.
if (process.argv[2]) {
  const theme = process.argv[2], nodes = {};
  globalThis.location = {search: "?theme=" + theme};
  document.documentElement = {dataset:{}};
  document.getElementById = id => nodes[id] ??= new Element("div");
  // Charts draw with much more of the canvas API than the widgets, so any
  // method the recorder lacks does nothing, and only clipped text is checked.
  const {fillText} = Recording.prototype;
  Recording.prototype.fillText = function (s, ...at) {
    if (this.bounds) fillText.call(this, s, ...at); else this.calls.push(["text", s, ...at])
  };
  Element.prototype.getContext = function () {
    return this.ctx ??= new Proxy(new Recording(), {get: (o, k) => k in o ? o[k] : () => ({addColorStop() {}})})
  };
  if (process.argv[3] === "starter") {
    const html = require("node:fs").readFileSync("../../starter/index.html", "utf8");
    assert.match(html, /defer src="screen\.bc\.js"/);
    for (const [,tag,id] of html.matchAll(/<(\w+) id="(\w+)"/g)) nodes[id] = new Element(tag);
    document.getElementById = id => nodes[id];
    let tick;
    globalThis.setInterval = (f, ms) => { assert.equal(ms, 1000); tick = f };
    require("../../starter/screen.bc.js");
    // Inside a 390px page, allowing for the margins, borders and headings.
    for (const [id, height] of [["chart",224], ["ladder",276], ["profit",424]]) {
      const root = nodes[id].children[0];
      root.clientWidth = 372; root.clientHeight = height; root.resize();
    }
    frame(0);
    const [, , header, footer] = nodes.profit.children[0].children;
    const profit = () => Number(header.children[0].children[1].textContent);
    const mid = () => Number(nodes.mid.textContent);
    const ladder = nodes.ladder.children[0].children[0].ctx;
    const chart = nodes.chart.children[0].children.filter(c => c.ctx);
    function checkPrices() {
      assert(chart.some(c => c.ctx.texts().some(s => Number(s.replaceAll(",", "")) === mid())));
      assert(ladder.texts().includes(String(mid() + 1)));
      assert(ladder.texts().includes(String(mid() - 1)));
      assert.equal(nodes.buy.textContent, "Buy at " + (mid() + 1));
      assert.equal(nodes.sell.textContent, "Sell at " + (mid() - 1));
    }
    checkPrices();
    assert.equal(profit(), 0);
    const start = mid();
    nodes.buy.fire("click"); frame(16);
    assert.equal(nodes.position.textContent, "1");
    assert.equal(profit(), -1);
    for (let second = 1; second <= 6; second++) {
      const before = mid();
      chart.forEach(c => c.ctx.reset()); ladder.reset();
      tick(); frame(second * 1000);
      assert.equal(Math.abs(mid() - before), 1);
      checkPrices();
      assert.equal(profit(), mid() - start - 1);
    }
    nodes.sell.fire("click"); frame(6016);
    assert.equal(nodes.position.textContent, "0");
    const closed = mid() - start - 2;
    assert.equal(profit(), closed);
    assert.equal(footer.children[0].children[2].textContent, "-2");
    tick(); frame(7000);
    assert.equal(profit(), closed);
    console.log("starter: live prices, buy, hold and sell passed");
    return;
  }
  if (process.argv[3] === "bids") {
    Recording.prototype.createImageData = (w, h) => ({data:new Uint8ClampedArray(4 * w * h)});
    require("./bids_js.bc.js");
    frame(0);
    const prices = nodes.map.children[0].children[0].ctx.texts().filter(s => !s.includes(":")).map(Number);
    assert(prices.length > 0 && prices.every(p => p > 9950 && p < 10050), "axis is not around the bids: " + prices);
    mountEmpty(); frame(16);
    const empty = nodes.empty.children[0], at = {clientX:38, clientY:40};
    empty.fire("pointermove", at); empty.fire("click", at); frame(32);
    for (const key of ["ArrowRight", "Enter", "ArrowUp", "+", "Home"]) { empty.key(key); if (next) frame(48) }
    assert.equal(empty.children[2].textContent, "");
    console.log("hindsight: a map with no offers shows its bids, an empty one takes input");
    return;
  }
  if (process.argv[3] === "still_view") {
    const paths = [], dots = [];
    let line;
    Recording.prototype.beginPath = function () { line = [] };
    Recording.prototype.moveTo = Recording.prototype.lineTo = function (x, y) {
      assert(Number.isFinite(x) && Number.isFinite(y));
      line.push([x, y]);
    };
    Recording.prototype.stroke = function () { paths.push({line, clip:this.bounds}) };
    Recording.prototype.arc = function (x, y) { dots.push([x, y]) };
    require("./still_js.bc.js");
    let root, base, reading, title, detail, status;
    const paint = () => {
      paths.length = dots.length = 0;
      assert(next, "missing paint request");
      base.ctx.reset(); frame(1);
      assert(!next);
    };
    const texts = () => base.ctx.texts();
    const at = label => base.ctx.calls.find(c => c[0] === "text" && c[1] === label)[3];
    function size(w = 900, h = 620) {
      [root] = document.body.children;
      [base,, title, detail, reading, status] = root.children;
      root.clientWidth = w; root.clientHeight = h; root.resize(); paint();
    }
    function restart(mount = mountDay) {
      destroy();
      assert.equal(document.body.children.length, 0);
      assert.equal(observers, 0);
      assert.equal(root.onkeydown, null);
      assert.equal(root.onpointermove, null);
      mount(); size();
    }
    size();
    assert.equal(root.attrs.role, "application");
    assert.equal(status.attrs.role, "status");
    assert.equal(title.textContent, "No live results yet.");
    assert(texts().includes("1 in 20") && texts().includes("Backtest profit gone"));
    root.key("End"); assert(!next);
    one(); paint();
    assert.equal(title.textContent, "No alarm yet.");
    assert.match(detail.textContent, /Too early/);
    const early = status.textContent;
    const zero = () => at("Same as the backtest");
    const start = zero();
    five(); paint();
    assert.equal(zero(), start);
    assert.equal(status.textContent, early);
    const scale = () => [zero(), paths[4].line[0][1]].join("/");
    let scaleChanges = 0, gapChanges = 0, last = scale(), previous;
    for (let day = 6; day <= 60; day++) {
      one(); paint(); answers();
      if (last !== scale()) scaleChanges++;
      if (previous !== low + "/" + high) gapChanges++;
      last = scale(); previous = low + "/" + high;
    }
    assert(scaleChanges > 0 && scaleChanges * 2 < gapChanges, "scale should move in steps");
    restart(); unchanged(); paint(); answers();
    assert.equal(detail.textContent, `Over all 110 days, it looks like ${low} less to ${high} more per day than the backtest.`);
    assert(!detail.textContent.includes("money"));
    const stable = status.textContent;
    const before = zero(), gone = at("Backtest profit gone");
    for (let i = 0; i < 4; i++) {
      one(); paint();
      assert.equal(at("Backtest profit gone"), gone);
      assert.equal(zero(), before, "scale moved for a small change");
      assert.equal(status.textContent, stable, "announced another live day");
    }
    shock(); paint();
    const average = paths[1];
    assert(average.clip && average.line.some(([,y]) => y > average.clip[1] + average.clip[3]));
    assert.equal(zero(), before);
    assert.equal(title.textContent, "No alarm yet.");
    restart(); unchanged(); late(); late(); paint(); answers();
    assert(title.textContent.includes(`worse, probably around day ${guess}`));
    assert(detail.textContent.includes(`${low} less to ${high} more`));
    restart(); worse(); paint(); answers();
    assert.equal(title.textContent, `It looks like it changed for the worse, probably around day ${guess}.`);
    assert(detail.textContent.endsWith(`${high} to ${low} less per day than the backtest.`));
    assert.match(status.textContent, /worse/);
    assert(status.textContent.endsWith(`First alarm: day ${alarmDay}.`));
    assert(texts().includes(`Likely start · Day ${guess}`) && texts().includes(`Alarm · Day ${alarmDay}`));
    const alarm = dots.find(([,y]) => y === at("1 in 20"));
    assert(Math.abs(alarm[0] - (40 + 1560 * (alarmDay - 1) / 109)) < 0.01);
    const stair = paths[2].line;
    assert(stair.length >= 110);
    stair.slice(1).forEach(([x,y],i) => {
      const [u,v] = stair[i];
      assert(x >= u && y <= v && (x === u || y === v));
    });
    const key = k => { root.key(k); paint() };
    key("Home");
    assert.equal(status.textContent, `Row 1. Day 1. Result  -8.00. Against the backtest: too early to tell. 1 in ${firstOdds} if nothing changed`);
    key("ArrowRight"); assert.match(status.textContent, /Row 2\./);
    key("End"); assert(status.textContent.includes(`${high} to ${low} less`));
    key("ArrowLeft"); assert.match(status.textContent, /Row 109/);
    for (let day = 109; day > alarmDay; day--) key("ArrowLeft");
    assert(status.textContent.endsWith(". First alarm"));
    root.focus(); const outline = root.style.outline;
    light(); assert.match(root.style.outline, /solid/); assert.notEqual(root.style.outline, outline);
    root.fire("blur"); paint(); assert(reading.hidden); assert.equal(root.style.outline, "none");
    root.fire("pointerdown", {pointerType:"touch",clientX:20,clientY:180}); paint();
    assert(!reading.hidden && reading.textContent.startsWith("Day 1"));
    assert(!status.textContent.includes("Row"));
    root.fire("pointermove", {clientX:800,clientY:480}); paint();
    assert(reading.textContent.startsWith("Day 110"));
    key("Escape"); assert(reading.hidden);
    light(); paint(); assert.equal(base.ctx.calls[0][5], "rgba(255,255,255,1.000)");
    break_format(); redraw(); assert.throws(() => frame(1));
    break_(); redraw(); paint(); assert(texts().includes("Day 110"));
    restart(mountDates); worse(); paint(); answers();
    assert(title.textContent.endsWith(`probably around May ${guess}.`));
    assert(texts().includes(`Likely start · May ${guess}`));
    assert(texts().some(s => /^1 in 10*[KMB]$/.test(s)), "large odds in plain figures");
    break_label(); redraw(); assert.throws(() => frame(1));
    break_(); redraw(); paint(); assert(texts().includes("May 110"));
    restart(mountHour); better(); paint(); answers();
    assert(title.textContent.includes(`better, probably around hour ${guess}`));
    assert(detail.textContent.endsWith(`${low} to ${high} more per hour than the backtest.`));
    restart(shortPast); rise(); paint(); answers();
    assert(detail.textContent.includes(`at least ${low} more per day`));
    restart(shortPast); fall(); paint(); answers();
    assert(detail.textContent.includes(`at least ${high} less per day`));
    restart(noProfit); one(); paint(); assert(!texts().includes("Backtest profit gone"));
    const repeat = (n, v) => Array(n).fill(v);
    restart(zeros); live(repeat(40, 0)); paint();
    assert.equal(detail.textContent, "Over all 40 days, it looks about the same as the backtest.");
    key("End"); assert(reading.textContent.includes("About the same"));
    restart(zeros); live([0, 10]); paint();
    assert.equal(dots.length, 2, "both lines end in view before there's a range");
    restart(threeZeros); live(repeat(45, 1)); paint();
    assert.equal(title.textContent, "No alarm yet.");
    key("End"); assert(reading.textContent.endsWith("1 in 19"));
    // Stronger evidence for a rise takes over from an alarm about a fall.
    let turn;
    Recording.prototype.createLinearGradient = at => (turn = at, {addColorStop() {}});
    restart(ones); live([...repeat(20, -1), ...repeat(120, 3)]); paint(); answers();
    assert.match(title.textContent, /better/);
    assert(guess > alarmDay && Math.abs(turn - (40 + 1560 * (guess - 1) / 139)) < 0.01);
    // Results that only ever climb fit no single gap, so the band stops.
    restart(threeZeros); live(Array.from({length:60}, (_, i) => i + 1)); paint();
    assert.equal(detail.textContent, "No single gap fits all 60 days.");
    const band = paths[0].line.map(([x]) => x), edge = Math.max(...band);
    assert(edge > 40 && edge < 1600, "band runs on past the last day that fits");
    key("End"); assert(status.textContent.includes("Against the backtest: no single gap fits."));
    restart(); size(320,135); worse(); paint();
    assert.equal(texts().length, 0); key("Home"); assert(reading.hidden && dots.length === 0);
    restart(); size(320,260); spike(); paint();
    const dense = paths[1], [,top,,height] = dense.clip;
    assert(dense.line.length <= 4 * (dense.clip[2] + 1));
    assert(dense.line.some(([x,y]) => x > 250 && x < 270 && y > top + height), "missed one loss");
    restart(longWords); size(320,260); worse(); paint();
    assert(texts().every(s => s.length < 100));
    redraw(); destroy(); frame(1);
    assert.equal(observers, 0); assert.equal(document.body.children.length, 0);
    console.log("still: gap, alarm, scales, clipping, inspection and teardown passed");
    return;
  }
  if (process.argv[3] === "still") {
    const html = require("node:fs").readFileSync("../../demo/still.html", "utf8");
    assert.match(html, /defer src="still\.bc\.js"/);
    document.getElementById = id => {
      assert(html.includes('id="' + id + '"'));
      return nodes[id] ??= new Element("div");
    };
    require("../../demo/still.bc.js");
    const root = nodes.still.children[0];
    root.clientHeight = 620; root.clientWidth = 1406;
    root.resize(); frame(0);
    assert.equal(document.documentElement.dataset.theme, theme);
    assert.match(nodes.rows.textContent, /Day 250.*day 101.*day 144/);
    assert.match(root.textContent, /worse, probably around day \d+/);
    nodes.live.fire("click"); frame(10); frame(20);
    assert.match(nodes.rows.textContent, /Day 1 /);
    nodes.live.fire("click"); frame(60); assert(!next);
    nodes.loss.value = "none"; nodes.loss.fire("change"); frame(90);
    assert.match(nodes.rows.textContent, /No change/);
    nodes.live.fire("click"); frame(110);
    nodes.run.fire("click");
    let ms = 120, lit = 0;
    while (next && ms < 100000) {
      frame(ms += 50);
      const n = nodes.ordinary.children.filter(e => e.className === "alarm").length;
      assert(n >= lit); lit = n;
    }
    assert(!next);
    assert.equal(nodes.day.textContent, "Day 250 of 250");
    assert.equal(lit, 40);
    assert.equal(nodes["ordinary-count"].textContent, "40 of 100 false alarms");
    assert.equal(nodes["daily-count"].textContent, "0 of 100 false alarms");
    console.log("still: replay and both daily checks passed in", theme);
    return;
  }
  if (process.argv[3] === "profit_view") {
    const paths = [];
    let line, capture;
    Recording.prototype.beginPath = function () { line = [] };
    Recording.prototype.moveTo = Recording.prototype.lineTo = function (x, y) {
      assert(Number.isFinite(x) && Number.isFinite(y));
      line.push([x, y]);
    };
    Recording.prototype.stroke = function () { paths.push(line) };
    Element.prototype.setPointerCapture = id => { capture = id };
    require("./profit_js.bc.js");
    assert.equal(document.body.children.length, 1);
    const [root] = document.body.children;
    const [base, overlay, header, footer, status] = root.children;
    const facts = () => header.children.map(el => el.children[1].textContent);
    const parts = () => footer.children.map(el => el.children[2].textContent);
    const bar = i => footer.children[i].children[1].children[1].style;
    const point = (fraction, pointerId = 1) =>
      ({clientX:12 + fraction * (root.clientWidth - 75), clientY:180, pointerId});
    function rows(first, last) {
      report();
      assert.deepEqual([firstRow, lastRow], [first, last]);
    }
    function drag(a, b) {
      root.fire("pointerdown", point(a));
      root.fire("pointermove", point(b));
      root.fire("pointerup", point(b));
      root.fire("click", point(b));
      frame(0);
      assert(!next);
    }
    root.clientHeight = 490; root.resize(); frame(0);
    assert.equal(root.tabIndex, 0);
    assert.match(root.attrs["aria-label"], /Profit over time/);
    assert.equal(status.attrs.role, "status");
    assert(base.ctx.texts().includes("No rows yet"));
    root.key("ArrowRight"); root.fire("pointermove", point(0.5));
    rows(-1, -1); assert(!next);
    single(); frame(1); rows(0, 0);
    assert.deepEqual(facts(), ["0", "0", "—", "0s"]);
    populate(); frame(2); rows(0, 10);
    assert.deepEqual(facts(), ["+16", "-8", "4s", "4s"]);
    assert.deepEqual(parts(), ["+30", "-14"]);
    assert.equal(parseFloat(bar(0).left), 50);
    assert.equal(parseFloat(bar(0).width), 50);
    assert.equal(parseFloat(bar(1).left) + parseFloat(bar(1).width), 50);
    assert(base.ctx.texts().includes("-8"));
    assert(!next);
    base.ctx.reset();
    root.fire("pointermove", point(0.3)); frame(3);
    assert.match(overlay.ctx.texts().join(" "), /00:00:03 Profit  2 8 below the high/);
    assert(!base.ctx.calls.length);
    root.fire("pointermove", point(0.31)); assert(!next);
    root.fire("pointerdown", point(0.2));
    assert.equal(capture, 1);
    root.fire("pointermove", point(0.4)); frame(4);
    rows(2, 4); assert.equal(updates, 1);
    assert.deepEqual(facts(), ["+2", "-3", "2s", "2s"]);
    assert.deepEqual(parts(), ["+6", "-4"]);
    devicePixelRatio = 1.25; root.clientWidth = 390; root.resize();
    root.fire("pointermove", point(0.6));
    root.fire("pointerup", point(0.6)); root.fire("click", point(0.6)); frame(5);
    assert.equal(base.width, 488); assert.equal(overlay.width, 488);
    rows(2, 6);
    drag(0.6, 0.8); rows(2, 8);
    drag(0.2, 0.3); rows(3, 8);
    drag(0.5, 0.8); rows(5, 10);
    drag(0.6, 0.6); rows(0, 10);
    selectRows(); frame(6);
    root.fire("dblclick", point(0.4)); frame(7); rows(0, 10);
    root.focus(); assert.match(root.style.outline, /solid/);
    root.key("Home"); root.key("ArrowRight"); root.key("ArrowRight", {shiftKey:true}); frame(8);
    rows(1, 2);
    assert.deepEqual(facts(), ["-5", "-5", "Not back yet", "1s"]);
    assert.match(status.textContent, /5 below the high/);
    root.key("ArrowLeft", {shiftKey:true}); frame(9); rows(1, 1);
    root.key("Escape"); frame(10); rows(0, 10);
    root.key("End"); root.key("+"); frame(11); rows(4, 10);
    root.key("Home"); frame(12); rows(0, 6);
    root.key("-"); frame(13); rows(0, 10);
    // The keyboard's place goes when its row leaves the view, so a new
    // selection never starts on a row nobody can see.
    root.key("End"); earlier(); root.key("ArrowRight", {shiftKey:true}); frame(13); rows(2, 3);
    assert.match(status.textContent, /^Row 4\. .*00:00:03\. .*Selected .*00:00:02 to .*00:00:03\. Profit -3\. Worst fall -3$/);
    root.key("Escape"); frame(13);
    assert.match(status.textContent, /^Row 4\. .*Nothing selected$/);
    // Shift with a jump keeps the end that stays put.
    root.key("End", {shiftKey:true}); frame(13); rows(3, 10);
    root.key("Escape"); all(); frame(13); rows(0, 10);
    // A formatter that fails leaves the figures whole, and one frame mends the rest.
    const before = facts().concat(parts());
    selectRows(); toggleFormat(); assert.throws(() => frame(13));
    assert.deepEqual(facts().concat(parts()), before);
    toggleFormat(); base.ctx.reset(); root.fire("pointermove", point(0.5)); frame(13);
    assert.deepEqual(facts(), ["+2", "-3", "2s", "2s"]);
    assert.deepEqual(parts(), ["+6", "-4"]);
    assert(base.ctx.texts().includes("-3"));
    clear(); frame(13); rows(0, 10);
    // Compare each stretch with a direct walk from its first row. No
    // earlier high counts, even when the stretch begins during a fall.
    const values = [0, 10, 5, 2, 7, 12, 6, 9, 11, 13, 16];
    for (let a = 0; a < 10; a++) for (let b = a + 1; b <= 10; b++) {
      drag(a / 10, b / 10);
      let peak = a, drop = 0, recovery = "—", longest = 0;
      for (let i = a + 1; i <= b; i++) {
        if (values[i] < values[peak]) {
          longest = Math.max(longest, Math.min(i + 1, b) - peak);
          if (values[peak] - values[i] > drop) {
            drop = values[peak] - values[i];
            let j = i + 1;
            while (j <= b && values[j] < values[peak]) j++;
            recovery = j > b ? "Not back yet" : (j - peak) + "s";
          }
        } else peak = i;
      }
      const net = values[b] - values[a];
      const signed = n => (n > 0 ? "+" : "") + n;
      assert.deepEqual(facts(), [signed(net), String(-drop), recovery, longest + "s"]);
      assert.deepEqual(parts().map(Number), [3 * (b - a), net - 3 * (b - a)]);
      clear(); frame(14);
    }
    const changes = updates;
    selectRows(); append(); frame(14); rows(2, 4);
    assert.equal(updates, changes); assert.deepEqual(parts(), ["+6", "-4"]);
    clear(); frame(15); rows(0, 12);
    recent(); frame(16); rows(8, 12);
    append(); frame(17); rows(10, 14);
    earlier(); frame(18); rows(2, 5);
    append(); rows(2, 5); assert(!next);
    all(); frame(19); rows(0, 16);
    root.fire("wheel", {...point(0.5), deltaY:-350}); frame(20); rows(4, 12);
    root.fire("wheel", {...point(0.5), deltaX:100}); frame(21); rows(7, 15);
    root.fire("pointerdown", point(0.25));
    root.fire("pointerdown", point(0.5, 2));
    root.fire("pointermove", point(0.75, 2));
    root.fire("pointerup", point(0.75, 2)); root.fire("pointerup", point(0.25));
    frame(22); rows(8, 12);
    all(); root.key("End"); root.key("+"); frame(22); rows(6, 16);
    for (let i = 0; i < 6; i++) append();
    root.key("ArrowRight"); frame(22); rows(18, 28);
    assert.match(status.textContent, /^Row 20\./);
    const bg = base.ctx.calls[0].at(-1);
    base.ctx.reset(); light(); frame(23);
    assert.notEqual(base.ctx.calls[0].at(-1), bg);
    dense();
    const tiny = document.body.children[1];
    devicePixelRatio = 3; tiny.clientWidth = 320; tiny.clientHeight = 330; tiny.resize(); frame(24);
    assert(tiny.children[3].hidden);
    assert(tiny.children[0].ctx.texts().includes("-10"));
    paths.length = 0;
    dropOne(); frame(25);
    // Inspect the curve itself, excluding the fall marker and grid lines.
    const curve = paths.find(p => p.length > 700);
    assert(curve.length <= 4 * 320 * 3 + 1);
    const ys = curve.map(p => p[1]);
    assert(Math.max(...ys) - Math.min(...ys) > 400, "one-row drop lost");
    assert(curve.some(([x,y]) => Math.abs(x - 403) < 3 && y > 840));
    tiny.fire("pointermove", {clientX:100, clientY:180}); frame(25);
    assert.match(tiny.children[1].ctx.texts().join(" "), /00:00:50\.250/);
    tiny.clientWidth = tiny.clientHeight = 1; tiny.resize(); frame(26);
    assert(!next);
    base.ctx.reset(); root.resize(); destroy(); destroyDense(); frame(27);
    assert.equal(document.body.children.length, 0);
    assert(!observers && !next && !root.onwheel && !root.onkeydown && !root.onpointermove && !base.ctx.calls.length);
    console.log("profit: measured rows, drag, zoom, keys, live data, million-row spike and teardown passed");
    return;
  }
  if (process.argv[3] === "slice_view") {
    let capture, outlines = 0;
    Element.prototype.setPointerCapture = function (id) { capture = id };
    Recording.prototype.stroke = function () { if (this.path) outlines++ };
    Recording.prototype.beginPath = function () { this.path = null };
    require("./slice_js.bc.js");
    assert.equal(document.body.children.length, 2);
    const [stock, side] = document.body.children;
    stock.clientHeight = side.clientHeight = 210; stock.resize(); side.resize();
    const [canvas, header, status] = stock.children;
    const [title, range, clear] = header.children;
    const ctx = canvas.ctx, other = side.children[0].ctx;
    assert.equal(stock.tabIndex, 0);
    assert.equal(title.textContent, "Stock");
    assert.equal(status.attrs.role, "status");
    assert(clear.hidden);
    frame(0);
    assert(!next);
    assert(ctx.texts().includes("E"));
    ctx.reset();
    populate();
    frame(1);
    assert(!next);
    assert(ctx.texts().includes("11.00"));
    assert.equal(outlines, 0);
    // At 350 CSS px the five bars span [49, 340).
    const point = clientX => ({clientX, clientY:60});
    stock.fire("pointerenter");
    stock.fire("pointermove", point(80));
    frame(2);
    assert.match(ctx.texts().join(" "), /A · 2 trades Average 10.00 ± 1.00 · Total 20.00/);
    stock.fire("pointermove", point(81));
    assert(!next);
    stock.fire("pointerdown", point(130));
    assert.equal(capture, 1);
    stock.fire("pointerdown", {...point(280), pointerId:2});
    stock.fire("pointermove", {...point(330), pointerId:2});
    stock.fire("pointerup", {...point(330), pointerId:2});
    other.reset();
    stock.fire("pointermove", point(200));
    frame(3);
    assert.equal(range.textContent, "B to C");
    assert.equal(kept, 4);
    assert.equal(updates, 1);
    assert(!clear.hidden && outlines > 0);
    assert(other.texts().includes("5.97"), "scale shrank during drag");
    other.reset();
    stock.fire("pointerup", point(200));
    stock.fire("click", point(200));
    frame(4);
    assert.equal(updates, 1);
    assert.equal(status.textContent, "Selected B to C");
    assert(other.texts().includes("3.00"), "scale did not shrink");
    function drag(x, to) {
      stock.fire("pointerdown", point(x));
      stock.fire("pointermove", point(to));
      stock.fire("pointerup", point(to));
      stock.fire("click", point(to));
      frame(5);
      assert(!next);
      return range.textContent;
    }
    assert.equal(drag(224, 250), "B to D");
    assert.equal(drag(107, 78), "A to D");
    assert.equal(drag(135, 250), "B to E");
    assert.equal(drag(135, 135), "B");
    assert.equal(kept, 2);
    stock.fire("dblclick", point(135));
    frame(6);
    assert(clear.hidden && kept === 8);
    stock.fire("pointerleave");
    stock.focus();
    stock.key("ArrowRight"); stock.key("Enter");
    frame(7);
    assert.match(status.textContent, /B · 2 trades.*Selected B\. 2 trades kept/);
    stock.key("ArrowRight", {shiftKey:true});
    frame(8);
    assert.equal(range.textContent, "B to C");
    stock.key("Escape"); frame(9);
    assert.match(status.textContent, /No selection.*8 trades kept/);
    stock.key("ArrowRight"); stock.key("ArrowRight"); stock.key("Enter");
    frame(10);
    assert.equal(kept, 0);
    assert.match(status.textContent, /E · 0 trades/);
    // A key carries on from what the program selected, not from the last key.
    stock.key("Escape"); stock.key("ArrowLeft"); stock.key("ArrowLeft"); stock.key("ArrowLeft"); stock.key("Enter");
    frame(10); assert.equal(range.textContent, "B");
    choose(); frame(10); assert.equal(range.textContent, "C to D");
    stock.key("ArrowRight", {shiftKey:true}); frame(10); assert.equal(range.textContent, "C to E");
    stock.key("Enter"); choose(); stock.key("ArrowLeft"); stock.key("ArrowLeft", {shiftKey:true}); frame(10);
    assert.equal(range.textContent, "C to D");
    // A chart resized in the middle of a drag keeps the bar it started from.
    stock.key("Escape"); stock.fire("pointerdown", point(130)); stock.fire("pointermove", point(140));
    stock.clientWidth = 650; stock.resize(); stock.fire("pointermove", point(320)); frame(10);
    assert.equal(range.textContent, "B to C");
    devicePixelRatio = 1; stock.resize(); stock.fire("pointermove", point(321)); frame(10);
    assert.equal(range.textContent, "B to C");
    stock.fire("pointerup", point(321)); stock.fire("click", point(321));
    // Narrow charts put the total on a line of its own, inside the picture.
    stock.clientWidth = 175; stock.resize(); ctx.reset();
    stock.fire("pointermove", point(160)); stock.fire("pointermove", point(50)); frame(10);
    assert(ctx.texts().includes("Average 10.00 ± 1.00") && ctx.texts().includes("Total 20.00"));
    devicePixelRatio = 2; stock.clientWidth = 350; stock.resize();
    clear.fire("click", {stopPropagation() {}});
    frame(11);
    assert(clear.hidden && kept === 8);
    const bg = ctx.calls[0].at(-1);
    ctx.reset();
    light(); total(); frame(12);
    assert.notEqual(ctx.calls[0].at(-1), bg);
    assert(ctx.texts().includes("22.00"));
    devicePixelRatio = 1.25;
    stock.clientWidth = 390; stock.resize(); frame(13);
    assert.equal(canvas.width, 488);
    assert(!next);
    ctx.reset(); other.reset();
    stock.resize(); destroy(); frame(14);
    assert.equal(document.body.children.length, 0);
    assert.equal(observers, 0);
    assert(!next && !ctx.calls.length && !other.calls.length && !stock.onpointerdown && !clear.onclick);
    console.log("slice: linked selections, input, scales, idle frames and teardown passed");
    return;
  }
  if (process.argv[3] === "feed") {
    require("../../src/js/tradecaml_js.bc.js");
    // One request for each change, one live subscription for each chart, and
    // none left once the widget is gone.
    const asked = [], live = new Set();
    const datafeed = {
      onReady(f) { f({}) },
      resolveSymbol(name, ok) { ok({name}) },
      getBars(info, res, range, ok) {
        asked.push(info.name + " " + res);
        const time = i => 1.7e12 + i * 864e5;
        ok([0, 1, 2].map(i => ({time:time(i), open:1, high:2, low:0, close:1, volume:1})), {noData:true})
      },
      subscribeBars(info, res, tick, id) { assert(!live.has(id)); live.add(id) },
      unsubscribeBars(id) { assert(live.delete(id)) },
    };
    const widget = new tradecaml.widget({container:new Element("div"), datafeed, symbol:"A", interval:"D", renderer:"canvas"});
    assert.deepEqual(asked.splice(0), ["A 1D"]);
    let done = 0;
    widget.setSymbol("B", "60", () => { done++; assert.equal(widget.activeChart().symbol(), "B") });
    assert.deepEqual(asked.splice(0), ["B 60"]);
    assert.equal(done, 1);
    widget.activeChart().setResolution("5", () => done++);
    assert.deepEqual(asked.splice(0), ["B 5"]);
    assert.equal(done, 2);
    assert.equal(live.size, 1);
    widget.setLayout("2h");
    assert.equal(live.size, 2);
    widget.setLayout("s");
    assert.equal(live.size, 1);
    widget.remove();
    assert.equal(live.size, 0);
    // Several prints between frames, including a buy on a downtick.
    const host = new Element("div");
    const bars = {time:[0,60],open:[10,10],high:[12,12],low:[8,8],close:[10,10],volume:[100,100]};
    let send;
    const c = tradecaml.candleChart(host, {renderer:"canvas", visibleBars:2, symbol:"A", interval:"1m",
      datafeed:{history(s,i,b,n,done) { done(bars) }, subscribe(s,i,f) { send = f }}});
    const root = host.children[0];
    root.clientWidth = 900; root.clientHeight = 600; root.resize();
    const ctx = root.children[0].ctx;
    c.setStyle("footprint");
    c.setTrades([{time:1, price:10, size:17, side:"sell"}]);
    send(65, 11, 23, "sell"); send(66, 9, 41, "buy");
    c.tick(10, 7); c.tick(10, 13, "sell");
    // A trade reported late, but from the same bar.
    send(62, 9, 5, "sell");
    frame(0);
    for (const label of ["-17", "23", "41", "5", "7", "13", "+7"])
      assert(ctx.texts().includes(label), "missing footprint " + label + " in " + ctx.texts());
    assert.throws(() => c.tick(10, 13, "bad"));
    assert.throws(() => c.setTrades([{time:1,price:1,size:-1}]));
    for (const tick of [0, -1, NaN, "wide"]) assert.throws(() => c.setTrades([], tick));
    // One row per tick of 2, so 8 and 9 share one. Without a tick the rows stay.
    for (const tick of [2, undefined]) {
      c.setTrades([{time:1, price:8, size:4, side:"sell"}, {time:2, price:9, size:15, side:"sell"}], tick);
      ctx.reset(); frame(0);
      assert(ctx.texts().includes("19"), "8 and 9 in one row: " + ctx.texts());
    }
    // Numbers as strings would add up to "23". Refused, and the old trades stay.
    const print = {time:1, price:10, size:7, side:"buy"};
    for (const bad of [{size:"2"}, {size:null}, {price:"10"}, {time:Infinity}, {time:undefined}])
      assert.throws(() => c.setTrades([print, {...print, ...bad}]));
    assert.throws(() => c.setTrades(new Array(2147483649)));
    assert.throws(() => c.tick("10", 1));
    assert.throws(() => send(66, 10, "1"));
    c.tick(10, 1); ctx.reset(); frame(0);
    assert(ctx.texts().includes("19") && !ctx.texts().includes("7"));
    c.setTrades([{...print, size:0.00035}], 1);
    ctx.reset(); frame(0);
    assert(ctx.texts().includes("+0.00035"), "small sizes: " + ctx.texts());
    c.setData(bars); ctx.reset(); frame(1);
    assert(!ctx.texts().includes("-17") && !ctx.texts().includes("+12"));
    let pixels;
    Recording.prototype.createImageData = (w,h) => ({data:new Uint8ClampedArray(4*w*h)});
    Recording.prototype.putImageData = image => { pixels = new Uint32Array(image.data.buffer) };
    c.setStyle("heatmap");
    c.recordDepth(1, 9, [4,0,-8]);
    c.recordDepth(1, 9, [0,0,-1]);
    assert.throws(() => c.recordDepth(1, 9, [1,2.5,3]));
    frame(2);
    assert.equal(pixels.filter(x => x).length, 2);
    c.destroy();
    const mount = visibleBars => {
      const host = new Element("div"), c = tradecaml.candleChart(host, {renderer:"canvas", visibleBars});
      const root = host.children[0];
      root.clientWidth = 900; root.clientHeight = 600; root.resize();
      return c;
    };
    // Trades that came before any bar must still draw once one arrives, and
    // a refused trade must not decide the rows.
    let d = mount(2);
    d.setStyle("footprint");
    d.setTrades([{time:0, price:20000, size:1}]);
    d.appendBar(60, 1, 1, 1, 1, 1);
    frame(3);
    assert.throws(() => d.tick(1, -1));
    d.appendBar(120, 10000, 10000, 10000, 10000, 1);
    d.tick(10000, 1); d.tick(1e9, 1);
    frame(4);
    d.destroy();
    // An order in a bar just off the screen must not dim the ones on it.
    let drawn;
    Recording.prototype.drawImage = function (image, x, y, w, h) { drawn = {x, w, bounds:this.bounds} };
    const faint = [1, 2147483647].map(lots => {
      const c = mount(8);
      c.setStyle("heatmap");
      for (let i = 0; i < 10; i++) { c.appendBar(i * 60, 10, 12, 8, 10, 100); c.recordDepth(1, 10, [i === 1 ? lots : 1]) }
      c.reset(); frame(5);
      c.destroy();
      return pixels.filter(x => x >>> 24 < 255).length;
    });
    assert.deepEqual(faint, [0, 0]);
    // The last pair of bars has one bar in it. Its colour stops with it.
    d = mount(601);
    d.setStyle("heatmap");
    for (let i = 0; i < 601; i++) d.appendBar(i * 60, 10, 12, 8, 10, 100);
    d.recordDepth(1, 10, [20]);
    d.reset(); frame(6);
    const [left, , width] = drawn.bounds, pair = drawn.w / 301;
    assert(Math.abs(drawn.x + drawn.w - (left + width) - pair / 2) < 0.01, JSON.stringify(drawn));
    d.destroy();
    console.log("feed: one request for each change, nothing left subscribed");
    return;
  }
  if (process.argv[3] === "profit") {
    const html = require("node:fs").readFileSync("../../demo/profit.html", "utf8");
    assert.match(html, /defer src="profit\.bc\.js"/);
    document.getElementById = id => {
      assert(html.includes('id="' + id + '"'), "missing #" + id);
      return nodes[id] ??= new Element("div");
    };
    require("../../demo/profit.bc.js");
    const root = nodes.profit.children[0];
    const [, , header, footer] = root.children;
    root.clientHeight = 620; root.clientWidth = 1406;
    root.resize(); frame(0);
    assert.equal(document.documentElement.dataset.theme, theme);
    assert.equal(nodes.rows.textContent, "108,000 prices");
    const money = el => Number(el.textContent.replaceAll(",", ""));
    function check() {
      const parts = footer.children.map(row => money(row.children[2]));
      assert.equal(parts.reduce((a,b) => a+b), money(header.children[0].children[1]));
      return parts;
    }
    const [trade, after, , fee] = check();
    assert(trade > 0 && after < 0 && fee < 0 && trade + after + fee > 0);
    root.fire("pointerdown", {clientX:548, clientY:300});
    root.fire("pointermove", {clientX:703, clientY:300});
    root.fire("pointerup", {clientX:703, clientY:300}); frame(10);
    const selected = check();
    assert(selected[2] < -8000 && selected.reduce((a,b) => a+b) < -5000);
    nodes.live.fire("click"); frame(20); frame(40);
    assert.equal(nodes.rows.textContent, "108,060 prices");
    assert.deepEqual(check(), selected);
    nodes.live.fire("click"); frame(60);
    nodes.reset.fire("click"); frame(80);
    assert(check()[0] >= trade && !next);
    console.log("profit: ledger, selected loss and live prices passed in", theme);
    return;
  }
  if (process.argv[3] === "slice") {
    const html = require("node:fs").readFileSync("../../demo/slice.html", "utf8");
    assert.match(html, /defer src="slice\.bc\.js"/);
    document.getElementById = id => {
      assert(html.includes('id="' + id + '"'), "missing #" + id);
      return nodes[id] ??= new Element("div");
    };
    // Exercise idle callbacks and the animation-frame fallback. Give
    // each panel the available width at 390px or 1440px respectively.
    let idle, frames = 0;
    if (theme === "light") globalThis.requestIdleCallback = f => { assert(!idle); idle = f };
    function finish() {
      const initial = frames;
      while ((next || idle) && frames - initial < 3000) {
        frames++;
        if (next) frame(frames * 16);
        if (idle) { const f = idle; idle = null; f({timeRemaining: () => 20}) }
      }
      assert(!next && !idle, "still drawing or counting");
      return frames - initial;
    }
    const start = performance.now();
    require("../../demo/slice.bc.js");
    const plots = ["queue", "spread", "time", "move", "wait", "held"];
    for (const id of plots) {
      const root = nodes[id].children[0];
      root.clientWidth = theme === "light" ? 372 : 460;
      root.clientHeight = 215;
      root.resize();
    }
    frame(++frames * 16);
    const first = nodes.all.textContent;
    finish();
    console.log("slice:", theme, "loaded", nodes.all.textContent, "trades in",
                Math.round(performance.now() - start), "ms across", frames, "frames in Node");
    assert.equal(document.documentElement.dataset.theme, theme);
    assert.equal(observers, 6);
    assert.notEqual(first, nodes.all.textContent);
    assert.equal(nodes.all.textContent, "60,605");
    assert.equal(nodes.average.textContent, "+0.03");
    assert.equal(nodes.scramble.disabled, false);
    for (const id of plots) {
      const ctx = nodes[id].children[0].children[0].ctx;
      const lastDraw = ctx.calls.findLastIndex(c => c[0] === "rect" && c[1] === 0 && c[2] === 0);
      const labels = ctx.calls.slice(lastDraw).filter(c => c[0] === "text" && c[3] === 406);
      assert(labels.length >= 2);
      let end = 0;
      for (const [, label, x] of labels) {
        assert(x >= end, "labels overlap in " + id);
        end = x + ctx.measureText(label).width;
      }
    }
    nodes.thin.fire("click");
    assert.equal(nodes.kept.textContent, "12,173");
    assert.equal(nodes.average.textContent, "-2.27");
    assert.match(nodes.luck.textContent, /counting/);
    const began = performance.now();
    const turns = finish();
    console.log("slice:", theme, "199 rounds in", Math.round(performance.now() - began), "ms across", turns, "frames");
    assert.match(nodes.luck.textContent, /^Never in 199 tries$/);
    nodes.narrow.fire("click");
    finish();
    assert.equal(nodes.average.textContent, "-0.14");
    nodes.reset.fire("click");
    finish();
    assert.equal(nodes.kept.textContent, nodes.all.textContent);
    nodes.scramble.fire("click");
    finish();
    assert.equal(observers, 6);
    assert.equal(nodes.challenge.hidden, false);
    assert.equal(nodes.average.textContent, "+0.03");
    nodes.late.fire("click");
    finish();
    assert.equal(nodes.average.textContent, "-0.06");
    assert.match(nodes.luck.textContent, /every time|1 time in [12]$/);
    nodes.scramble.fire("click");
    finish();
    assert.equal(nodes.challenge.hidden, true);
    assert.equal(observers, 6);
    nodes.thin.fire("click");
    assert.equal(nodes.average.textContent, "-2.27");
    nodes.reset.fire("click");
    finish();
    assert.match(nodes.luck.textContent, /Pick/);
    return;
  }
  if (process.argv[3] === "blind") {
    const html = require("node:fs").readFileSync("../../demo/blind.html", "utf8");
    assert.match(html, /defer src="blind\.bc\.js"/);
    document.getElementById = id => {
      assert(html.includes('id="' + id + '"'), "missing #" + id);
      return nodes[id] ??= new Element("div");
    };
    let seed = 1;
    Math.random = () => (seed = seed * 48271 % 2147483647) / 2147483647;
    const lines = [];
    Recording.prototype.lineTo = function (x, y) {
      assert(drawing && Number.isFinite(x) && Number.isFinite(y));
      lines.push([x, y]);
    };
    const start = performance.now();
    require("../../demo/blind.bc.js");
    const record = () => {
      let frames = 0;
      while (!nodes.progress?.textContent && frames < 60) frame(++frames * 16);
      assert.equal(nodes.progress.textContent, "0 / 80 runs");
    };
    record();
    const mounted = performance.now();
    assert.equal(document.documentElement.dataset.theme, theme);
    const cells = nodes.heat.children.filter(c => c.tag === "button");
    const filled = () => cells.filter(c => c.style.backgroundColor).length;
    const finish = () => {
      let frames = 0;
      while (next && frames < 100) frame(++frames * 16);
      assert(!next);
      assert.equal(filled(), 80);
      assert.equal(nodes.test.disabled, false);
      assert.equal(nodes.pm.textContent, "Sealed");
      return frames;
    };
    assert.equal(filled(), 0);
    frame(0);
    assert(filled() > 0 && filled() <= 4);
    assert(nodes.test.disabled);
    const frames = 1 + finish();
    const ready = performance.now();
    console.log("blind:", theme, "mount", Math.round(mounted - start), "ms, heatmap",
                Math.round(ready - mounted), "ms in", frames, "frames in Node");
    assert(lines.length > 0);
    const ctx = nodes.profit.children[0].children[0].ctx;
    assert(ctx.texts().includes("Sealed"));
    for (const id of ["honest", "ahead"]) assert.match(nodes[id].textContent, /^[+-]?\d+$/);
    assert(+nodes.ahead.textContent > +nodes.honest.textContent, "seeing ahead didn't pay");
    const buttons = nodes.mistakes.children;
    assert.equal(buttons.length, 7);
    for (const button of buttons) {
      button.fire("click");
      assert.equal(button.attrs["aria-pressed"], "true");
      assert(nodes.marked.textContent.length);
      assert.match(nodes.message.textContent, /^Error:/);
    }
    assert.match(nodes.message.textContent, /already been used/);
    assert.match(nodes.before.textContent, /let slow/);
    buttons[0].fire("click");
    assert.equal(nodes.marked.textContent, "prices");
    assert.match(nodes.after.textContent, /^\.\(Blind.Past.event/);

    nodes.lean.fire("click");
    assert.equal(nodes.lean.attrs["aria-pressed"], "true");
    assert.equal(filled(), 0);
    finish();
    cells[0].fire("pointerenter");
    assert.match(nodes.inspect.textContent, /Limit 1 .* 0% queue .* \d+ trades .* [+-]?\d+ ticks/);
    cells[0].focus();
    cells[0].key("ArrowDown");
    assert.equal(document.activeElement, cells[10]);
    cells[10].key("ArrowRight");
    assert.equal(document.activeElement, cells[11]);
    assert.equal(nodes.inspect.textContent, cells[11].attrs["aria-label"]);
    cells[11].fire("click");
    frame(0);
    assert.match(nodes.choice.textContent, /Limit 2 .* 20% queue/);
    assert.equal(cells[11].attrs["aria-pressed"], "true");
    assert(nodes.inspect.textContent.endsWith(nodes.am.textContent + " ticks"));
    ctx.reset();
    lines.length = 0;
    nodes.test.fire("click");
    frame(16);
    assert(!ctx.texts().includes("Sealed"));
    assert(lines.some(([x]) => x > 600), "line stops before the close");
    assert.equal(nodes.test.disabled, true);
    assert.match(nodes.test.textContent, /used up.*second test.*compile/);
    assert.equal(nodes.days.textContent, "1 day");
    const am = nodes.am.textContent, pm = nodes.pm.textContent;
    assert.equal(nodes.mornings.textContent, am);
    assert.equal(nodes.afternoons.textContent, pm);
    // Bypass the disabled button and exercise the one-shot handoff again.
    cells[0].fire("click");
    nodes.test.fire("click");
    assert.equal(cells[11].attrs["aria-pressed"], "true");
    assert.equal(nodes.days.textContent, "1 day");
    assert(!next);
    nodes.new.fire("click");
    assert.equal(filled(), 0);
    assert(nodes.lean.disabled);
    record();
    assert.equal(nodes.lean.disabled, false);
    frame(0);
    nodes.flat.fire("click");
    finish();
    nodes.test.fire("click");
    frame(0);
    assert.equal(nodes.days.textContent, "2 days");
    assert.equal(+nodes.mornings.textContent, +am + +nodes.am.textContent);
    assert.equal(+nodes.afternoons.textContent, +pm + +nodes.pm.textContent);

    if (theme === "light") return;
    const began = performance.now();
    let turns = 0;
    nodes.repeat.fire("click");
    while (next && turns < 5000) frame(++turns * 16);
    console.log("blind: 50 days", Math.round(performance.now() - began), "ms in", turns, "frames, mornings",
                nodes.mornings.textContent, "afternoons", nodes.afternoons.textContent);
    assert.equal(nodes.days.textContent, "52 days");
    assert.equal(nodes.repeat.disabled, false);
    assert(+nodes.mornings.textContent > 4 * Math.abs(+nodes.afternoons.textContent), "the morning's luck lasted");
    return;
  }
  if (process.argv[3] === "hindsight") {
    let images = 0, buffers = 0, inView = true;
    Recording.prototype.createImageData = (w, h) => (buffers++, {data:new Uint8ClampedArray(4 * w * h)});
    Recording.prototype.putImageData = function (image) {
      images++;
      const colours = new Set(new Uint32Array(image.data.buffer));
      assert(!inView || colours.size > 10);
    };
    Recording.prototype.drawImage = function () { assert.equal(this.imageSmoothingEnabled, false) };
    const start = performance.now();
    require("../../demo/hindsight.bc.js");
    let frames = 0;
    while (!nodes.map && frames < 60) frame(++frames);
    frame(0);
    console.log("hindsight: preload and first frame", Math.round(performance.now() - start), "ms in Node");
    assert.equal(document.documentElement.dataset.theme, theme);
    assert.equal(images, 1);
    const map = nodes.map.children[0], [base, overlay] = map.children.map(c => c.ctx), status = map.children[2];
    assert.match(map.attrs["aria-label"], /price/);
    assert(base.texts().some(s => s.includes(":")));
    assert(base.texts().some(s => s.includes(".")));
    for (const id of ["buys", "sells"]) {
      const table = nodes[id].children[0].children[0].ctx;
      assert(table.texts().includes("Fill %"));
      assert(table.texts().some(s => s.includes(".")));
    }
    const point = {clientX:38, clientY:40};
    map.fire("pointermove", point); frame(16);
    assert.match(overlay.texts().join(" "), /(Buy|Sell).*waited.*ticks after 10 s/);
    overlay.reset();
    map.fire("click", point); map.fire("pointerleave"); frame(32);
    assert(overlay.texts().length > 0);
    assert.equal(images, 1);
    assert.equal(status.attrs.role, "status");
    assert.match(status.textContent, /^\d\d:\d\d:\d\d, (Buy|Sell) [\d.]+  ·  waited [\d.]+ s, .*ticks after 10 s$/);
    map.key("Escape"); frame(48);
    assert.equal(status.textContent, "");
    // The same without a pointer: pick, move, let go.
    const order = () => status.textContent.match(/^([\d:]+), (Buy|Sell) ([\d.]+)/).slice(1);
    map.key("Enter"); frame(49);
    const [, , price] = order();
    map.key("ArrowDown"); frame(50);
    assert.equal(Math.round(100 * (price - order()[2])), 1);
    const [placed] = order();
    map.key("ArrowLeft"); frame(51);
    assert(order()[0] < placed);
    map.key("Enter"); frame(52);
    assert.equal(status.textContent, "");
    assert.equal(images, 1);
    // A second finger neither takes over the drag nor ends it.
    map.fire("pointerdown", point);
    map.fire("pointerdown", {clientX:200, clientY:40, pointerId:2});
    map.fire("pointermove", {clientX:300, clientY:40, pointerId:2});
    map.fire("pointerup", {clientX:300, clientY:40, pointerId:2});
    frame(53);
    assert.equal(images, 1);
    map.fire("lostpointercapture", point);
    map.fire("pointermove", {clientX:200, clientY:40}); frame(53);
    assert.equal(images, 1);
    map.fire("pointerleave"); frame(54);
    nodes.wait.fire("click"); frame(64);
    assert.equal(nodes.moves.hidden, true);
    assert.equal(images, 2);
    nodes.outcome.fire("click"); nodes.h60.fire("click"); frame(80);
    assert.equal(nodes.h60.attrs["aria-pressed"], "true");
    assert.equal(images, 3);
    map.fire("wheel", {...point, deltaY:-300}); frame(96);
    map.fire("pointerdown", point);
    map.fire("pointerup", {...point, pointerId:2});
    map.fire("pointermove", {clientX:80, clientY:44});
    map.fire("pointerup", point); frame(112);
    map.key("ArrowRight"); map.key("+"); frame(128);
    map.fire("dblclick"); frame(144);
    assert.equal(images, 7);
    frame(500); frame(516);
    assert.equal(images, 8);
    nodes.pause.fire("click"); frame(532);
    assert.equal(nodes.pause.textContent, "Resume");
    assert(!next);
    nodes.pause.fire("click"); frame(548); frame(1050); frame(1066);
    assert.equal(images, 9);
    // With the market panned out of sight, Enter still picks a visible price
    // and moving it in time leaves the price alone.
    inView = false;
    map.fire("pointerleave");
    for (let i = 0; i < 60; i++) map.key("ArrowUp");
    frame(1067); map.key("Enter"); frame(1068);
    const [, , far] = order();
    map.key("ArrowRight"); frame(1069);
    assert.equal(order()[2], far);
    map.key("ArrowDown"); frame(1070);
    assert.equal(Math.round(100 * (far - order()[2])), 1);
    assert(buffers < images, "pixels are not reused");
    console.log("hindsight: demo frames passed in", theme);
    return;
  }
  require("../../demo/terminal.bc.js");
  for (const ms of [0,250,266,500,516]) frame(ms);
  assert.equal(document.documentElement.dataset.theme, theme);
  for (const id of ["depth","watch","tape","price","footprint"]) {
    const drawn = nodes[id].children[0].children.flatMap(c => c.ctx?.texts() ?? []);
    assert(drawn.length > 0, id + " drew no text");
  }
  assert.match(nodes.time.textContent, /ms \/ frame/);
  nodes.commands.fire("click"); frame(532);
  assert.equal(document.activeElement.attrs.role, "combobox");
  console.log("terminal: demo frames passed in", theme);
  return;
}
require("./widgets_js.bc.js");
const [ladder, table, palette] = document.body.children;
const a = ladder.children[0].ctx, b = table.children[0].ctx;
frame(0);
assert.equal(ladder.children[0].width, 700);
assert(b.texts().includes("Long…"));
assert(b.texts().includes("60"));
a.reset(); b.reset();
idle(); frame(10);
assert.deepEqual(a.calls, []); assert.deepEqual(b.calls, []);
own(); edit(); frame(20);
assert.deepEqual(a.rows(), [84]);
assert.deepEqual(b.rows(), [84,168]);
assert(b.texts().includes("61"));
a.reset(); b.reset();
frame(100); assert.deepEqual(b.calls, []);
frame(321); assert.deepEqual(b.rows(), [84]); assert(!next);
scaleBook(); frame(330);
assert.deepEqual(a.rows(), [42,84,126,168]);
a.reset();
ladder.fire("wheel", {deltaY:21});
ladder.fire("click", {clientX:70, clientY:70});
assert.equal(clicked, 100);
frame(340);
ladder.fire("click", {clientX:270, clientY:70});
assert.equal(clicked, -99);
ladder.fire("dblclick", {clientX:175, clientY:70});
frame(350);
ladder.fire("click", {clientX:270, clientY:70});
assert.equal(clicked, -100);
a.reset();
ladder.fire("pointermove", {clientY:30}); frame(351);
assert.deepEqual(a.rows(), [42]);
a.reset();
ladder.fire("pointermove", {clientY:50}); frame(352);
assert.deepEqual(a.rows(), [42,84]);
a.reset(); b.reset(); light(); frame(353);
assert.deepEqual(a.rows(), [0,42,84,126,168]);
assert.deepEqual(b.rows(), [0,42,84,126,168]);
follow(); append(); b.reset(); frame(360);
assert(b.texts().includes("Z"));
table.fire("wheel", {deltaY:-42}); frame(370);
function drag(x, to, shiftKey=false) {
  table.fire("pointerdown", {clientX:x});
  table.fire("pointermove", {clientX:to});
  table.fire("pointerup", {clientX:to, shiftKey});
  table.fire("click", {clientX:to, shiftKey});
  frame(380)
}
drag(70,70); drag(20,20,true); checkSort();
drag(47,63); drag(20,90); checkMove();
group(); frame(390);
b.reset(); table.fire("click", {clientY:30}); frame(400);
assert(b.texts().some(s => s.includes("▸")));
table.focus(); table.key("ArrowDown"); frame(410);
assert.match(table.style.outline, /solid/);
document.key("k", {ctrlKey:true}); frame(420);
const [input, list, message] = palette.children;
assert.equal(document.activeElement, input);
assert.equal(input.attrs.role, "combobox");
assert.equal(input.attrs["aria-controls"], list.attrs.id);
function type(line) { input.value = line; input.fire("input"); frame(430) }
type("size x"); input.key("Enter"); frame(440);
assert.match(message.textContent, /integer/);
type("oo");
assert.equal(list.attrs.role, "listbox");
assert.equal(list.children[0].attrs.id, input.attrs["aria-activedescendant"]);
assert.match(list.textContent, /F4/);
assert(list.children[0].children[0].children.some(c => c.tag === "mark"));
input.key("Enter"); frame(450);
assert(ran); assert.equal(document.activeElement, table);
document.key("k", {metaKey:true}); frame(460); input.key("Escape"); frame(470);
assert.equal(document.activeElement, table);
globalThis.devicePixelRatio = 1.25;
ladder.resize(); table.resize(); frame(475);
assert.equal(ladder.children[0].width, 438);
assert.equal(table.children[0].height, 131);
a.reset(); b.reset(); idle(); destroy(); frame(480);
assert.equal(document.body.children.length, 0);
assert.equal(observers, 0);
assert(!document.listeners.keydown && !next && !a.calls.length && !b.calls.length);
console.log("widgets: recording canvas and palette checks passed");
