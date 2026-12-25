// The clock of the frames (Frame_clock), on Monaco's chunked map:
//
//   node web/test/clock.mjs BASE_URL        (run by web/test/smoke.sh)
//
// With frameclock=worker, as in Chrome on Android: the same pixels as with the page's
// frames; then, with a Worker that plays a screen of 120 Hz, a frame at each tick while
// the map moves, with a pin in view too, no tick once it is still; and the page's
// frames when the worker cannot be made or fails, or if its ticks were found to come at 60 Hz. Exit 1 on a failure, 2 when no
// browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
const problems = [];
const fail = (m) => {
  problems.push(m);
  console.log(`FAIL ${m}`);
};
const note = (m) => console.log(`     ${m}`);

// In place of the clock's worker only (made of a blob). The ticks are 1000 / 120 ms
// apart, or more on a busy computer: none waits for the end of a frame, which would leave
// it out.
const FAKE = `(() => { const Real = window.Worker; window.__ticks = 0;
  window.Worker = function (url, options) {
    if (!String(url).startsWith('blob:') || window.__clock) return new Real(url, options);
    if (__MODE === 'none') throw new Error('no worker');
    const w = window.__clock = { postMessage() { left = 8; if (!running) { running = true; next = performance.now(); setTimeout(step, 0); } } };
    let left = 0, running = false, next = 0;
    const step = () => {
      if (__MODE === 'fails' && window.__ticks > 20) { running = false; w.onerror?.({}); return; }
      const now = performance.now();
      if (now >= next) {
        window.__ticks++;
        w.onmessage?.({ data: performance.timeOrigin + now });
        next = Math.max(now + 1000 / (__MODE === 'slow' ? 60 : 120), performance.now());
        if (--left <= 0) { running = false; return; }
      }
      const c = new MessageChannel(); c.port1.onmessage = step; c.port2.postMessage(0);
    };
    return w;
  }; })()`;

// Frames drawn and ticks while the zoom eases after wheel notches.
const MOVE = `(async () => { const f0 = __map.stats().frames, t0 = window.__ticks || 0, at = performance.now();
  await new Promise((done) => { const c = document.getElementById('map'); let n = 0;
    const id = setInterval(() => { const r = c.getBoundingClientRect();
      c.dispatchEvent(new WheelEvent('wheel', { deltaY: n++ % 2 ? 120 : -120, clientX: r.left + 200, clientY: r.top + 200, bubbles: true, cancelable: true }));
      if (n > 12) { clearInterval(id); done(); } }, 100); });
  return { frames: __map.stats().frames - f0, ticks: (window.__ticks || 0) - t0, ms: performance.now() - at }; })()`;

async function open(cdp, query, mode, hash = '', first = '') {
  const p = await openPage(cdp, `${base}?map=data/monaco.map&routing=0&labels=0&view=7.4225,43.7342,15.4&${query}${hash}`, {
    width: 400, height: 400, prepare: mode && first + FAKE.replaceAll('__MODE', `'${mode}'`) });
  if (p.state !== 'ready') throw new Error(`page (${query}): ${p.state}`);
  const ev = (e) => evaluate(cdp, p.sessionId, e);
  await ev('__map.settled(60000)');
  return { ...p, ev };
}

async function tests(cdp) {
  const shots = await Promise.all(['page', 'worker'].map(async (c) => {
    const p = await open(cdp, `frameclock=${c}`);
    const r = await p.ev('(() => { const x = __map.readCanvas(); return { size: [x.width, x.height], rgba: x.rgba, errors: __map.errors() }; })()');
    const resized = await p.ev('(async () => { const s = __map.stats(); return [s.canvasWidth, s.canvasHeight]; })()');
    if (r.errors.length) fail(`${c}: ${JSON.stringify(r.errors)}`);
    if (resized[0] !== 400 || resized[1] !== 400) fail(`${c}: canvas of ${resized}`);
    await p.detach();
    return r;
  }));
  if (shots[0].rgba !== shots[1].rgba) fail('a canvas handed over: other pixels');
  else note('a canvas handed over: the same pixels');

  const p = await open(cdp, 'frameclock=worker', 'ticks');
  if (!(await p.ev('!!window.__clock'))) throw new Error('the clock has no worker');
  await sleep(500);
  const free = await p.ev(MOVE);
  await sleep(600);
  const still = await p.ev('(async () => { const a = [__ticks, __map.stats().frames]; await new Promise((r) => setTimeout(r, 700)); return [__ticks - a[0], __map.stats().frames - a[1]]; })()');
  if (still[0] !== 0 || still[1] !== 0) fail(`still: ${still[0]} ticks and ${still[1]} frames`);
  await p.detach();
  const q = await open(cdp, 'frameclock=worker', 'ticks', '#view=7.4225,43.7342,15.4&pin=7.4225,43.7342&name=Here');
  await sleep(500);
  if (!(await q.ev("document.getElementById('inspect-sheet').className === 'open'"))) throw new Error('no pin');
  // Its red, 10 px above the point, in the canvas.
  const red = await q.ev('(() => { const x = __map.readCanvas(), p = atob(x.rgba), i = 4 * ((x.height - 1 - 190) * x.width + 200); return [0, 1, 2].map((k) => p.charCodeAt(i + k)); })()');
  if (red.some((v, k) => Math.abs(v - [217, 48, 37][k]) > 3)) fail(`the pin: ${red}`);
  const pinned = await q.ev(MOVE);
  const share = (r) => r.frames / r.ticks;
  note(`frames a tick: ${share(free).toFixed(2)} (${free.frames} of ${free.ticks}), with a pin ${share(pinned).toFixed(2)} (${pinned.frames} of ${pinned.ticks}); still: none`);
  if (!(share(free) > 0.75)) fail('moving: frames are missing');
  if (!(share(pinned) > 0.75)) fail('moving with a pin: frames are missing');
  await q.detach();

  // As Chrome on Android, without frameclock: used, but no more once held to 60.
  const phone = async (mode) => open(cdp, 'x=1', mode, '', `Object.defineProperty(navigator, 'userAgent', { value: 'Mozilla/5.0 (Linux; Android 10; K) Chrome/159.0.0.0 Mobile' });`);
  const held = "localStorage.getItem('osm-ng:clock-held')";
  for (const [mode, before, after] of [['ticks', true, false], ['slow', true, true], ['slow', false, true]]) {
    const p = await phone(mode);
    const used = await p.ev('!!window.__clock');
    if (used !== before) fail(`Android, ${mode}: the worker ${used ? '' : 'not '}used`);
    for (let i = 0; i < 6 && before && !(await p.ev(`!!${held}`)); i++) await p.ev(MOVE);
    const found = await p.ev(`!!${held}`);
    if (found !== after) fail(`Android, ${mode}: ${found ? '' : 'not '}held to 60 Hz`);
    else note(`Android, ${mode === 'slow' ? 60 : 120} Hz: worker ${used ? '' : 'not '}used${before ? `, held: ${found}` : ', remembered'}`);
    if (!before) {
      // Another version of the browser, and more than a week ago.
      for (const v of ["Date.now() + ' Another'", "(Date.now() - 8 * 864e5) + ' ' + navigator.userAgent"]) {
        await p.ev(`localStorage.setItem('osm-ng:clock-held', ${v})`);
        const q = await phone('ticks');
        if (!(await q.ev('!!window.__clock'))) fail(`Android: not tried again (${v})`);
        await q.detach();
      }
      await p.ev("localStorage.removeItem('osm-ng:clock-held')");
    }
    await p.detach();
  }

  for (const mode of ['none', 'fails']) {
    const p = await open(cdp, 'frameclock=worker', mode);
    await p.ev(MOVE);
    const r = await p.ev(MOVE);
    if (!(r.frames > 10)) fail(`worker ${mode}: ${r.frames} frames in ${Math.round(r.ms)} ms`);
    else note(`worker ${mode}: the page's frames (${r.frames} in ${Math.round(r.ms)} ms)`);
    await p.detach();
  }
}

const tried = [];
const browser = await startFast({}, tried);
if (!browser) {
  console.log(`SKIP: no headless browser (${tried.join('; ')})`);
  process.exit(2);
}
const watchdog = setTimeout(async () => {
  fail('timeout: no result after 3 minutes');
  await stop(browser);
  process.exit(1);
}, 180000);
try {
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  console.log(`GL: ${browser.gl}`);
  console.log('frame clock:');
  await tests(cdp);
} catch (e) {
  fail(`exception: ${e.stack || e}`);
} finally {
  clearTimeout(watchdog);
  await stop(browser);
}
console.log(problems.length ? `${problems.length} clock failures` : 'ok   clock');
process.exit(problems.length ? 1 : 0);
