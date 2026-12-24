// Inertia in the viewer (web/inertia/inertia.mli, web/motion.mli) through real input
// events (Chrome DevTools protocol), on Monaco's chunked map with routing:
//
//   node web/test/inertia.mjs BASE_URL        (run by web/test/smoke.sh)
//
// Mouse (800 x 600): a fast drag flings on in the same direction, as far as the
// closed form of the pointer's speed says, and comes to rest; a drag, a pause of
// 200 ms and a release: nothing moves; a press during a fling stops it at once (and is
// no click); a click places a marker and nothing moves; a wheel notch eases the zoom,
// monotonically, to exactly the zoom (and the view) of a page with inertia=0, the point
// under the cursor fixed; a second notch during the ease adds to the target; small
// pixel deltas (a trackpad) and ctrl+wheel (a trackpad pinch) zoom at once; a scripted
// move (setView, bench(n)) stops a fling; a fling stops at the map's extent; with inertia=0 nothing moves after a
// release; once everything is still, no frame is drawn for a second.
// Touch (412 x 915, touch emulation): a flick flings; a fast pinch released keeps
// zooming about its last centre; two fingers then one: no jump and no fling from the
// pinch; a tap places a marker.
// Event times are given explicitly (CDP `timestamp`), so that the speeds are exact
// whatever the delivery delays; distances are checked against the closed form, times
// against the frame intervals measured (SwiftShader frames can exceed the 50 ms step
// cap, which slows a fling down without changing its distance). Exit 1 on a failure, 2
// when no browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
const problems = [];
const fail = (m) => {
  problems.push(m);
  console.log(`FAIL ${m}`);
};
const T0 = Date.now();
const note = (m) => console.log(`     ${((Date.now() - T0) / 1000).toFixed(1).padStart(5)} s  ${m}`);

// The closed form of web/inertia/inertia.ml: a pan fling at v px/ms.
const TAU = 300, STOP = 0.05, MAX = 4, PINCH_TAU = 200, ZSTOP = 0.0003, ZMAX = 0.006;
const flingDistance = (v, tau = TAU, c = STOP) => v * tau - c * tau * Math.log1p(v / c);
const flingTime = (v, tau = TAU, c = STOP) => tau * Math.log1p(v / c);

// A page-side recorder: at every animation frame, the screen position of a point,
// the zoom and whether the camera moves.
const TRACKER = `window.__track = (lon, lat) => { const out = []; let on = true;
  (function f(t) { if (!on) return; const p = __map.project(lon, lat);
    out.push([performance.now(), p[0], p[1], __map.stats().zoom, __map.moving()]); requestAnimationFrame(f); })();
  return { out, stop() { on = false; return out; } }; }; 0`;

// Animation time over tracked frames from t0 to the first record satisfying done: the
// sum of the frame intervals, each capped at 50 ms as the viewer caps its steps.
const animTime = (out, t0, done) => {
  let t = t0, sum = 0;
  for (const r of out) {
    if (r[0] < t0) continue;
    sum += Math.min(r[0] - t, 50);
    t = r[0];
    if (done(r)) return sum;
  }
  return NaN;
};
const median = (a) => { const s = [...a].sort((x, y) => x - y); return s.length ? s[s.length >> 1] : 0; };
const intervals = (out) => out.slice(1).map((r, i) => r[0] - out[i][0]);

// Polls until the camera stops: the page's time then (performance.now()), or null.
// A step being at most 50 ms, a fling of 1 s takes 8 s with frames of 400 ms (software GL).
async function waitStill(ev, timeout = 30000) {
  const t0 = Date.now();
  while (Date.now() - t0 < timeout) {
    const t = await ev('__map.moving() ? null : performance.now()');
    if (t !== null) return t;
    await sleep(20);
  }
  return null;
}

// The routing named in the URL when there is one, so that it is there from the start.
const routed = (await fetch(`${base}data/monaco.routing`, { method: 'HEAD' })).ok;
const ROUTING = routed ? '&routing=data/monaco.routing' : '&routing=0';
// A click places a point of the route, as in route.mjs (else it only does in the panel).
const PLACING = "document.querySelector('#routing button').click(); 0";

async function page(cdp, query, { width, height, touch = false }) {
  const p = await openPage(cdp, `${base}?${query}`, { width, height, dpr: 1 });
  if (p.state !== 'ready') throw new Error(`${query}: ${p.state}`);
  const s = p.sessionId;
  if (touch) await cdp.send('Emulation.setTouchEmulationEnabled', { enabled: true, maxTouchPoints: 5 }, s);
  // INERTIA_THROTTLE=N: the page's CPU N times slower (slow frames: the checks must hold).
  if (process.env.INERTIA_THROTTLE) await cdp.send('Emulation.setCPUThrottlingRate', { rate: Number(process.env.INERTIA_THROTTLE) }, s);
  const ev = (e) => evaluate(cdp, s, e);
  await ev(TRACKER);
  await ev('__map.settled ? __map.settled(60000) : 0');
  // Seconds since the epoch, as CDP's timestamps; a sequence of events at 16 ms steps
  // ending no later than now.
  const mouse = (type, x, y, extra = {}) => cdp.send('Input.dispatchMouseEvent', { type, x, y, button: 'left', ...extra }, s);
  // Touch points [x, y, id] (id: the index by default). For touchEnd, CDP takes the
  // points released.
  // Touch events are delivered at frames, about one a frame, after the command returns:
  // seconds late when frames are long. The page notes those it gets, for [frames].
  if (touch) await ev(`window.__got = new Set(); window.__ups = 0;
    addEventListener('pointermove', (e) => __got.add(e.clientX + ',' + e.clientY), true);
    addEventListener('pointerup', () => { __ups++; }, true); 0`);
  let moved = [], ups = 0;
  const touchEv = async (type, points, timestamp) => {
    if (type === 'touchStart') { moved = []; await ev('__got.clear(); 0'); }
    if (type === 'touchMove') moved = points.map(([x, y]) => `${x},${y}`);
    if (type === 'touchEnd') ups += points.length;
    return cdp.send('Input.dispatchTouchEvent',
      { type, touchPoints: points.map(([x, y, id], i) => ({ x, y, id: id ?? i })), ...(timestamp ? { timestamp } : {}) }, s);
  };
  // The touches sent before have come (the last move, the fingers lifted), then two
  // animation frames: the input events sent before are handled.
  const frames = async () => {
    if (touch) {
      const t0 = Date.now();
      while (!(await ev(`__ups >= ${ups} && ${JSON.stringify(moved)}.every((p) => __got.has(p))`))) {
        if (Date.now() - t0 > 30000) { fail('touches not delivered within 30 s'); break; }
        await sleep(20);
      }
    }
    return ev('new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(() => r(0))))');
  };
  return { p, s, ev, mouse, touch: touchEv, frames };
}

// A drag from (x, y) by n steps of (dx, dy) every 16 ms (event times exact), then
// optionally a pause, then a release; before (if given) is called just before it.
async function drag(pg, [x, y], [dx, dy], n, { pause = 0, before } = {}) {
  const t0 = Date.now() / 1000;
  await pg.mouse('mousePressed', x, y, { clickCount: 1, buttons: 1, timestamp: t0 });
  for (let i = 1; i <= n; i++) {
    await sleep(16);
    await pg.mouse('mouseMoved', x + dx * i, y + dy * i, { buttons: 1, timestamp: t0 + (16 * i) / 1000 });
  }
  if (pause) await sleep(pause);
  const tr = pause ? Date.now() / 1000 : t0 + (16 * (n + 1)) / 1000;
  await sleep(16);
  if (before) await before();
  await pg.mouse('mouseReleased', x + dx * n, y + dy * n, { clickCount: 1, timestamp: tr });
}

async function mouseTests(cdp) {
  const view = '7.4225,43.7342,17';
  const pg = await page(cdp, `map=data/monaco.map&view=${view}${ROUTING}`, { width: 800, height: 600 });
  const { ev } = pg;
  const routing = await ev('__map.routing');
  if (routing) await ev(PLACING);
  else note('routing off (no monaco.routing): the click tests check no movement only');
  const L = await ev('__map.unproject(400, 300)');
  const at = () => ev(`__map.project(${L[0]}, ${L[1]})`);

  // A fast drag: 12 steps of 25 px every 16 ms (1.5625 px/ms), then a release.
  {
    await ev(`window.__t = __track(${L[0]}, ${L[1]}); 0`);
    // Read before the release: after it, the fling may have started.
    let released, tRelease;
    await drag(pg, [150, 300], [25, 0], 12, {
      before: async () => { released = await at(); tRelease = await ev('performance.now()'); } });
    const still = await waitStill(ev);
    await pg.frames();
    const end = await at();
    const out = await ev('__t.stop()');
    const after = out.filter((r) => r[0] >= tRelease);
    const xs = after.map((r) => r[1]);
    const monotone = xs.every((x, i) => i === 0 || x >= xs[i - 1] - 1e-9);
    const extra = end[0] - released[0];
    const v = 25 / 16, expected = flingDistance(v);
    const frame = median(intervals(after.filter((r) => r[4])));
    // At rest after flingTime(v) of animation time (frame intervals capped at 50 ms:
    // in wall time, longer when frames are); within two frames.
    // From the frame before the first that moved: the release's delivery does not count.
    const j = out.findIndex((r) => r[0] >= tRelease && r[4]);
    const restMs = ((j > 0 && out.slice(j).find((r) => !r[4])) || [still])[0] - tRelease;
    const anim = j > 0 ? Math.min(out[j][0] - out[j - 1][0], 50) + animTime(out, out[j][0], (r) => !r[4]) : NaN;
    const slack = 2 * Math.min(Math.max(frame, 16.7), 50) + 30;
    note(`fast drag at ${v} px/ms: ${extra.toFixed(1)} px more after the release (closed form ${expected.toFixed(1)}), ` +
      `still after ${restMs.toFixed(0)} ms, ${anim.toFixed(0)} ms of animation time (closed form ${flingTime(v).toFixed(0)}), frames ${frame.toFixed(1)} ms`);
    if (Math.abs(released[0] - 700) > 0.01 || Math.abs(released[1] - 300) > 0.01) fail(`drag: the point is at ${released} at the release, not under the pointer`);
    if (!(Math.abs(extra - expected) < 0.03 * expected)) fail(`fling: ${extra} px after the release, expected ${expected}`);
    if (Math.abs(end[1] - released[1]) > 0.01) fail(`fling: moved across (${end[1] - released[1]} px)`);
    if (!monotone) fail('fling: not monotonic');
    if (still === null || !(Math.abs(anim - flingTime(v)) <= slack)) fail(`fling: at rest after ${anim} ms of animation time, expected ${flingTime(v)} ± ${slack}`);
  }
  // A drag, a pause of 200 ms, a release: nothing moves.
  {
    await drag(pg, [400, 300], [-25, 0], 8, { pause: 200 });
    const a = await at();
    const moving = await ev('__map.moving()');
    await sleep(400);
    const b = await at();
    note(`drag, pause 200 ms, release: ${moving ? 'moving' : 'still'}, moved ${(b[0] - a[0]).toFixed(3)} px after`);
    if (moving || a[0] !== b[0] || a[1] !== b[1]) fail('a release after a pause flung');
  }
  // A press during a fling stops it at once; that press is no click.
  {
    const before = routing ? await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())') : 0;
    await drag(pg, [400, 300], [0, -25], 12);
    await sleep(150);
    const flinging = await ev('__map.moving()');
    const p = await at();
    await pg.mouse('mousePressed', 400, 300, { clickCount: 1, buttons: 1 });
    const a = await at();
    const moving = await ev('__map.moving()');
    await sleep(200);
    const b = await at();
    await pg.mouse('mouseReleased', 400, 300, { clickCount: 1 });
    await sleep(100);
    const c = await at();
    const after = routing ? await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())') : 0;
    note(`press during a fling: ${flinging ? 'was flinging' : 'NOT flinging'}, then ${moving ? 'moving' : 'stopped'}; ` +
      `moved ${(a[1] - p[1]).toFixed(1)} px up to the press, ${(b[1] - a[1]).toFixed(3)} px after; points placed ${before} -> ${after}`);
    if (!flinging) fail('press during a fling: no fling to stop');
    if (moving || a[1] !== b[1] || b[1] !== c[1]) fail('press during a fling: the map kept moving');
    if (after !== before) fail('the press that stopped a fling placed a point');
  }
  // The map's extent: east of Monaco, a fling further east stops at once (the view
  // centre stays where the drag left it); one back towards the map goes on.
  {
    await ev('__map.setView(7.60, 43.7342, 15)');
    const E = await ev('__map.unproject(400, 300)');
    const atE = () => ev(`__map.project(${E[0]}, ${E[1]})`);
    await drag(pg, [650, 300], [-25, 0], 12);
    const a = await atE();
    await waitStill(ev);
    const b = await atE();
    await drag(pg, [150, 300], [25, 0], 12);
    const c = await atE();
    await waitStill(ev);
    const d = await atE();
    note(`extent: a fling outwards east of the map moved ${(b[0] - a[0]).toFixed(3)} px; back towards it ${(d[0] - c[0]).toFixed(1)} px`);
    if (Math.abs(b[0] - a[0]) > 0.01) fail('a fling left the map\'s extent');
    if (!(d[0] - c[0] > 100)) fail('no fling back towards the map');
    await ev(`__map.setView(${view})`);
  }
  // A scripted move stops a fling: setView, then bench(n).
  for (const how of [`__map.setView(${view.replace(/,[^,]*$/, '')}, 16.5)`, '__map.bench(2)']) {
    await drag(pg, [400, 300], [20, 20], 12);
    await sleep(100);
    const flinging = await ev('__map.moving()');
    await ev(`${how}; 0`);
    const a = await at();
    const moving = await ev('__map.moving()');
    await sleep(300);
    const b = await at();
    note(`${how} during a fling: ${flinging ? 'was flinging' : 'NOT flinging'}, then ${moving ? 'moving' : 'stopped'}`);
    if (!flinging || moving || a[0] !== b[0] || a[1] !== b[1]) fail(`${how} did not stop the fling`);
    await ev(`__map.setView(${view})`);
  }
  // Wheel notches: eased to exactly the direct zoom, monotonically, the point under
  // the cursor fixed; then the same on a page with inertia=0.
  const C = [520, 210];
  const wheel = async (pgx, dy, extra = {}) =>
    cdp.send('Input.dispatchMouseEvent', { type: 'mouseWheel', x: C[0], y: C[1], deltaX: 0, deltaY: dy, ...extra }, pgx.s);
  const notch = async (pgx, dys) => {
    const e = pgx.ev;
    await e(`__map.setView(${view})`);
    const z0 = (await e('__map.stats()')).zoom;
    const U = await e(`__map.unproject(${C[0]}, ${C[1]})`);
    await e(`window.__t = __track(${U[0]}, ${U[1]}); 0`);
    const t0 = await e('performance.now()');
    for (let i = 0; i < dys.length; i++) {
      if (i) await sleep(50);
      await wheel(pgx, dys[i]);
    }
    const zNow = (await e('__map.stats()')).zoom;
    const still = await waitStill(e);
    await pgx.frames(); // the tracker sees the last frame
    const out = await e('__t.stop()');
    const z1 = (await e('__map.stats()')).zoom;
    const centre = await e('__map.unproject(400, 300)');
    const under = await e(`__map.project(${U[0]}, ${U[1]})`);
    const zs = out.filter((r) => r[0] >= t0).map((r) => r[3]);
    const monotone = zs.every((z, i) => i === 0 || (dys[0] < 0 ? z >= zs[i - 1] : z <= zs[i - 1]));
    const reached = (out.find((r) => r[0] >= t0 && r[3] === z1) || [still])[0] - t0;
    // Animation time from the frame before the first that moved: neither the event's
    // delivery nor the frames drawn before it count (with frames of 180 ms in software
    // GL, they added up to two capped intervals that the viewer never stepped).
    const j = out.findIndex((r) => r[0] >= t0 && r[3] !== z0);
    const anim = j > 0 ? animTime(out, out[j - 1][0], (r) => r[3] === z1) : NaN;
    const frame = median(intervals(out));
    const between = zs.filter((z) => (z - z0) * (z1 - z) > 0).length;
    return { z0, zNow, z1, centre, under, monotone, reached, anim, frame, frames: zs.length, between };
  };
  const clampZ = (z) => Math.min(22, Math.max(3, z));
  const eased = await notch(pg, [-100]);
  const eased2 = await notch(pg, [-100, -100]);
  // Trackpads: small pixel deltas and ctrl+wheel zoom at once.
  {
    await ev(`__map.setView(${view})`);
    const z0 = (await ev('__map.stats()')).zoom;
    await wheel(pg, 4.5);
    const z1 = (await ev('__map.stats()')).zoom;
    await wheel(pg, -100, { modifiers: 2 });
    const z2 = (await ev('__map.stats()')).zoom;
    const moving = await ev('__map.moving()');
    note(`trackpad: 4.5 px -> zoom ${(z1 - z0).toFixed(5)} at once; ctrl+wheel -100 -> ${(z2 - z1).toFixed(5)} at once; ${moving ? 'MOVING' : 'no ease'}`);
    if (z1 !== z0 - 4.5 / 400 || z2 !== z1 + 0.25 || moving) fail('trackpad deltas were not applied at once');
  }
  // Idle: once everything is still, no frame for a second.
  const idle = async (name, x) => {
    await drag(x, [200, 300], [20, 0], 10);
    await waitStill(x.ev);
    await x.ev('__map.settled(60000)');
    // The labels fade in over some frames, long ones in software GL.
    const frames = async () => (await x.ev('__map.stats()')).frames;
    const t0 = Date.now();
    for (let f = -1, g; (g = await frames()) !== f && Date.now() - t0 < 15000; f = g) await sleep(700);
    const f0 = await frames();
    await sleep(1000);
    const f1 = await frames();
    note(`idle (${name}): ${f1 - f0} frames drawn in the second after the motion ended`);
    if (f1 !== f0) fail(`${name}: ${f1 - f0} frames drawn while idle`);
  };
  await idle('inertia', pg);
  // A click: a marker, nothing moves.
  {
    await ev(`__map.setView(${view})`);
    const before = routing ? await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())') : 0;
    const a = await at();
    await pg.mouse('mousePressed', 300, 250, { clickCount: 1, buttons: 1 });
    await pg.mouse('mouseReleased', 300, 250, { clickCount: 1 });
    await sleep(300);
    const b = await at();
    const placed = routing ? (await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())')) > before : true;
    note(`click: ${routing ? (placed ? 'a point placed' : 'NO point placed') : 'no routing'}, moved ${(b[0] - a[0]).toFixed(3)}, ${(b[1] - a[1]).toFixed(3)} px`);
    if (a[0] !== b[0] || a[1] !== b[1] || (await ev('__map.moving()'))) fail('a click moved the map');
    if (!placed) fail('a click placed no point');
  }
  for (const e of pg.p.errors) fail(`console: ${e}`);
  await pg.p.detach();
  // The same without inertia (one page at a time: a page in the background gets no frames).
  const pg0 = await page(cdp, `map=data/monaco.map&view=${view}&inertia=0${ROUTING}`, { width: 800, height: 600 });
  const direct = await notch(pg0, [-100]);
  const direct2 = await notch(pg0, [-100, -100]);
  // inertia=0: a fast drag does not fling.
  {
    const L0 = await pg0.ev('__map.unproject(400, 300)');
    await drag(pg0, [150, 300], [25, 0], 12);
    const a = await pg0.ev(`__map.project(${L0[0]}, ${L0[1]})`);
    await sleep(500);
    const b = await pg0.ev(`__map.project(${L0[0]}, ${L0[1]})`);
    note(`inertia=0: fast drag, then ${(b[0] - a[0]).toFixed(3)} px after the release`);
    if (a[0] !== b[0] || Math.abs(a[0] - (400 + 300)) > 0.01) fail('inertia=0: the map moved after the release');
  }
  await idle('inertia=0', pg0);
  for (const e of pg0.p.errors) fail(`console: ${e}`);
  await pg0.p.detach();
  note(`wheel notch: zoom ${eased.z0} -> ${eased.z1} (inertia=0: ${direct.z1}), ${eased.between} frames between, ` +
    `reached after ${eased.reached.toFixed(0)} ms, ${eased.anim.toFixed(0)} ms of animation time (frames ${eased.frame.toFixed(1)} ms), monotonic ${eased.monotone}, ` +
    `point under the cursor at ${eased.under.map((v) => v.toFixed(6))}`);
  note(`two notches 50 ms apart: zoom ${eased2.z1} (inertia=0: ${direct2.z1}), monotonic ${eased2.monotone}`);
  if (eased.z1 !== clampZ(eased.z0 + 0.25) || eased.z1 !== direct.z1) fail(`wheel: final zoom ${eased.z1}, direct ${direct.z1}`);
  if (eased.centre[0] !== direct.centre[0] || eased.centre[1] !== direct.centre[1])
    fail(`wheel: final view ${eased.centre} differs from inertia=0's ${direct.centre}`);
  if (Math.abs(eased.under[0] - C[0]) > 1e-6 || Math.abs(eased.under[1] - C[1]) > 1e-6) fail(`wheel: the point under the cursor moved to ${eased.under}`);
  if (!eased.monotone || !eased2.monotone) fail('wheel: zoom not monotonic');
  if (eased.between === 0) fail('wheel: the notch zoomed at once (no frame between)');
  if (direct.between !== 0) fail('inertia=0: frames between the zooms');
  if (direct.zNow !== direct.z1) fail('inertia=0: the notch did not zoom at once');
  // 150 ms of animation time (steps of at most 50 ms), within two frames: the first
  // step (from the event, not from a frame) and the last (past the target).
  const wslack = 2 * Math.min(Math.max(eased.frame, 16.7), 50) + 30;
  // And not before 150 ms less the first step (at most 50 ms).
  if (!(eased.anim <= 150 + wslack && eased.anim >= 100)) fail(`wheel: target reached after ${eased.anim} ms of animation time`);
  if (eased2.z1 !== clampZ(clampZ(eased2.z0 + 0.25) + 0.25) || eased2.z1 !== direct2.z1) fail(`two notches: zoom ${eased2.z1}, direct ${direct2.z1}`);
}

async function touchTests(cdp) {
  const view = '7.4225,43.7342,16.5';
  const pg = await page(cdp, `map=data/monaco.map&view=${view}${ROUTING}`, { width: 412, height: 915, touch: true });
  const { ev } = pg;
  const routing = await ev('__map.routing');
  if (routing) await ev(PLACING);
  const L = await ev('__map.unproject(206, 457)');
  const at = () => ev(`__map.project(${L[0]}, ${L[1]})`);
  // A flick upwards: 10 steps of -30 px every 16 ms.
  {
    const t0 = Date.now() / 1000;
    await pg.touch('touchStart', [[206, 700]], t0);
    for (let i = 1; i <= 10; i++) {
      await sleep(16);
      await pg.touch('touchMove', [[206, 700 - 30 * i]], t0 + (16 * i) / 1000);
    }
    await pg.frames();
    const released = await at();
    await pg.touch('touchEnd', [[206, 400]], t0 + (16 * 11) / 1000);
    await pg.frames(); // the fling started
    await waitStill(ev);
    const end = await at();
    const v = 30 / 16, expected = flingDistance(v);
    note(`touch flick at ${v} px/ms: ${(released[1] - end[1]).toFixed(1)} px more upwards (closed form ${expected.toFixed(1)})`);
    if (!(Math.abs(released[1] - end[1] - expected) < 0.03 * expected) || Math.abs(end[0] - released[0]) > 0.01)
      fail(`touch flick: ${end} from ${released}`);
  }
  // A fast pinch released with both fingers: the zoom goes on about the last centre.
  {
    await ev(`__map.setView(${view})`);
    const z0 = (await ev('__map.stats()')).zoom;
    const t0 = Date.now() / 1000;
    const pts = (i) => [[206 - 50 - 10 * i, 457], [206 + 50 + 10 * i, 457]];
    await pg.touch('touchStart', pts(0), t0);
    for (let i = 1; i <= 8; i++) {
      await sleep(16);
      await pg.touch('touchMove', pts(i), t0 + (16 * i) / 1000);
    }
    await pg.frames();
    const zr = (await ev('__map.stats()')).zoom;
    const U = await ev('__map.unproject(206, 457)');
    await pg.touch('touchEnd', pts(8), t0 + (16 * 9) / 1000);
    await pg.frames();
    await waitStill(ev);
    const z1 = (await ev('__map.stats()')).zoom;
    const under = await ev(`__map.project(${U[0]}, ${U[1]})`);
    // The rate at the release: the slope of log2 of the distance over the last 100 ms.
    const d = (i) => Math.log2((100 + 20 * i) / 100);
    const n = 7, ts = Array.from({ length: n }, (_, k) => 16 * (8 - n + 1 + k)), zs = ts.map((t) => d(t / 16));
    const tm = ts.reduce((a, b) => a + b) / n, zm = zs.reduce((a, b) => a + b) / n;
    const rate = Math.min(ZMAX, ts.reduce((a, t, k) => a + (t - tm) * (zs[k] - zm), 0) / ts.reduce((a, t) => a + (t - tm) ** 2, 0));
    const expected = flingDistance(rate, PINCH_TAU, ZSTOP);
    note(`pinch released: zoom ${z0.toFixed(3)} -> ${zr.toFixed(3)} at the release -> ${z1.toFixed(3)} (+${(z1 - zr).toFixed(3)}, ` +
      `closed form +${expected.toFixed(3)}); its centre's point at ${under.map((v) => v.toFixed(2))}`);
    if (!(Math.abs(z1 - zr - expected) < 0.05)) fail(`pinch fling: +${z1 - zr}, expected +${expected}`);
    if (Math.abs(under[0] - 206) > 0.5 || Math.abs(under[1] - 457) > 0.5) fail(`pinch fling: not anchored (${under})`);
  }
  // Two fingers, then one: no jump when the first lifts, and no fling from the pinch
  // when the other moves on slowly and stops before lifting.
  {
    await ev(`__map.setView(${view})`);
    const t0 = Date.now() / 1000;
    let t = 0;
    const at2 = (dt) => t0 + (t += dt) / 1000;
    await pg.touch('touchStart', [[150, 400], [262, 400]], at2(0));
    for (let i = 1; i <= 6; i++) {
      await sleep(16);
      await pg.touch('touchMove', [[150 - 8 * i, 400 - 20 * i], [262 + 8 * i, 400 - 20 * i]], at2(16));
    }
    await pg.frames();
    const a = await at();
    await pg.touch('touchEnd', [[310, 280, 1]], at2(16)); // the second finger lifts
    await pg.frames();
    const b = await at();
    for (let i = 1; i <= 10; i++) {
      await sleep(16);
      await pg.touch('touchMove', [[102 + i, 280, 0]], at2(16));
    }
    await pg.frames();
    const c = await at();
    await sleep(200);
    await pg.touch('touchEnd', [[112, 280, 0]], Date.now() / 1000);
    await pg.frames();
    const moving = await ev('__map.moving()');
    await sleep(300);
    const d = await at();
    note(`two fingers then one: ${(b[0] - a[0]).toFixed(3)}, ${(b[1] - a[1]).toFixed(3)} px at the lift; the remaining finger moved the map by ` +
      `${(c[0] - b[0]).toFixed(2)} px (10 expected); after the release ${moving ? 'MOVING' : 'still'}`);
    if (a[0] !== b[0] || a[1] !== b[1]) fail('two fingers to one: the map jumped');
    if (Math.abs(c[0] - b[0] - 10) > 0.01 || Math.abs(c[1] - b[1]) > 0.01) fail('two fingers to one: the remaining finger does not pan as it moves');
    if (moving || c[0] !== d[0] || c[1] !== d[1]) fail('two fingers to one: a fling');
  }
  // Two fingers, one lifts, the other flicks: a pan fling in the flick's direction.
  {
    await ev(`__map.setView(${view})`);
    const t0 = Date.now() / 1000;
    let t = 0;
    const at2 = (dt) => t0 + (t += dt) / 1000;
    await pg.touch('touchStart', [[150, 400], [262, 400]], at2(0));
    for (let i = 1; i <= 5; i++) {
      await sleep(16);
      await pg.touch('touchMove', [[150 - 10 * i, 400], [262 + 10 * i, 400]], at2(16));
    }
    await pg.touch('touchEnd', [[312, 400, 1]], at2(16));
    for (let i = 1; i <= 8; i++) {
      await sleep(16);
      await pg.touch('touchMove', [[100, 400 + 25 * i, 0]], at2(16));
    }
    await pg.frames();
    const a = await at();
    await pg.touch('touchEnd', [[100, 600, 0]], at2(16));
    await pg.frames();
    await waitStill(ev);
    const b = await at();
    const expected = flingDistance(25 / 16);
    note(`pinch, then a one-finger flick down: ${(b[0] - a[0]).toFixed(2)}, ${(b[1] - a[1]).toFixed(1)} px more (closed form 0, ${expected.toFixed(1)})`);
    if (Math.abs(b[0] - a[0]) > 0.01 || !(Math.abs(b[1] - a[1] - expected) < 0.03 * expected)) fail('one-finger flick after a pinch: wrong fling');
  }
  // On a busy page, a swipe or a tap may come after the 500 ms of a long press, though made
  // in time: here the events are late, not their times. A press really held is a long one.
  const card = () => ev("document.querySelector('#inspect-sheet')?.classList.contains('open') ?? false");
  {
    await ev(`__map.setView(${view})`);
    const a = await at();
    const t0 = Date.now() / 1000;
    await pg.touch('touchStart', [[206, 700]], t0);
    await sleep(900);
    for (let i = 1; i <= 10; i++) await pg.touch('touchMove', [[206, 700 - 30 * i]], t0 + (16 * i) / 1000);
    await pg.frames();
    const b = await at();
    await pg.touch('touchEnd', [[206, 400]], t0 + 0.4);
    await pg.frames();
    await waitStill(ev);
    note(`swipe that comes late: ${(a[1] - b[1]).toFixed(1)} px upwards (300 expected), card ${(await card()) ? 'OPEN' : 'closed'}`);
    if (Math.abs(a[1] - b[1] - 300) > 0.01 || (await card())) fail('a swipe that comes late is taken for a long press');
    await sleep(400); // no double tap
    const t1 = Date.now() / 1000;
    await pg.touch('touchStart', [[120, 620]], t1);
    await sleep(900);
    const open = await card();
    await pg.touch('touchEnd', [[120, 620]], t1 + 0.1);
    await pg.frames();
    note(`tap that comes late: card ${open ? 'open' : 'closed'}, then ${(await card()) ? 'OPEN' : 'closed'}`);
    if (!open) fail('no long press before the late tap');
    if (await card()) fail('a tap that comes late is taken for a long press');
    if (routing) await ev(PLACING); // without the point it placed
    await sleep(400);
  }
  // A tap: a marker, nothing moves.
  {
    const before = routing ? await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())') : 0;
    const a = await at();
    await pg.touch('touchStart', [[300, 300]]);
    await pg.touch('touchEnd', [[300, 300]]);
    await pg.frames();
    await sleep(300);
    const b = await at();
    const placed = routing ? (await ev('(s => (s.origin ? 1 : 0) + (s.destination ? 1 : 0))(__map.routeState())')) > before : true;
    note(`tap: ${routing ? (placed ? 'a point placed' : 'NO point placed') : 'no routing'}, ` +
      `moved ${(b[0] - a[0]).toFixed(3)}, ${(b[1] - a[1]).toFixed(3)} px`);
    if (a[0] !== b[0] || a[1] !== b[1]) fail('a tap moved the map');
    if (!placed) fail('a tap placed no point');
  }
  {
    await sleep(400);
    await pg.touch('touchStart', [[120, 620]]);
    await sleep(1200);
    await pg.touch('touchEnd', [[120, 620]]);
    await pg.frames();
    note(`long press: card ${(await card()) ? 'open' : 'CLOSED'}`);
    if (!(await card())) fail('a long press opened nothing');
  }
  for (const e of pg.p.errors) fail(`console: ${e}`);
  await pg.p.detach();
}

const tried = [];
const browser = await startFast({}, tried);
if (!browser) {
  console.log(`SKIP: no headless browser (${tried.join('; ')})`);
  process.exit(2);
}
// A watchdog: a command left unanswered (a page that stopped drawing) fails the test
// rather than hangs it.
const watchdog = setTimeout(async () => {
  fail('timeout: no result after 10 minutes');
  await stop(browser);
  process.exit(1);
}, 600000);
try {
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  console.log(`GL: ${browser.gl}`);
  console.log('inertia, mouse (800 x 600):');
  await mouseTests(cdp);
  console.log('inertia, touch (412 x 915):');
  await touchTests(cdp);
} catch (e) {
  fail(`exception: ${e.stack || e}`);
} finally {
  clearTimeout(watchdog);
  await stop(browser);
}
console.log(problems.length ? `${problems.length} inertia failures` : 'ok   inertia');
process.exit(problems.length ? 1 : 0);
