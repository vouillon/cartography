// Headless screenshots and measurements of the viewer, through the Chrome DevTools
// protocol, with no dependency (Node >= 22: global fetch and WebSocket).
//
//   node shoot.mjs PLAN.json
//
// PLAN.json: { "base": "http://127.0.0.1:8123/", "out": "dir", "chrome": "/usr/bin/google-chrome",
//   "shots": [ { "name": "monaco-whole", "query": "pack=data/monaco.pack&hud=0",
//                "width": 1024, "height": 768, "points": [[7.42, 43.73], ...],
//                "bench": 20, "evals": ["js expression", ...], "interact": true,
//                "dpr": 2, "resize": [640, 480], "base": "another server (else plan.base)" } ] }
// For each shot: loads base?query, waits for window.__map.ready, records stats, pixel
// statistics, project() of the points, console errors, optionally bench(n) frame times,
// and saves out/name.png. Prints one JSON document. Exit code 2 when no browser works.

import { writeFileSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { Cdp, evaluate, openPage, sleep, start, stop } from './cdp.mjs';

const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));

// Drag and wheel through real input events: the point under the cursor must follow the
// drag, then stay under the cursor while zooming (zoom +1 for a wheel delta of -400).
// The pointer stands still 200 ms before the release, so that the drag does not fling
// (web/test/inertia.mjs tests flings); the wheel's ease is waited for.
async function interact(cdp, session) {
  const mouse = (type, x, y, extra = {}) =>
    cdp.send('Input.dispatchMouseEvent', { type, x, y, button: 'left', ...extra }, session);
  const L = await evaluate(cdp, session, '__map.unproject(300, 200)');
  const proj = () => evaluate(cdp, session, `__map.project(${L[0]}, ${L[1]})`);
  const still = async () => {
    // An ease takes seconds with the long frames of software GL on a busy machine.
    const t0 = Date.now();
    while (Date.now() - t0 < 30000 && (await evaluate(cdp, session, '__map.moving ? __map.moving() : false'))) await sleep(20);
  };
  const z0 = (await evaluate(cdp, session, '__map.stats()')).zoom;
  await mouse('mousePressed', 300, 200, { clickCount: 1, buttons: 1 });
  for (let i = 1; i <= 4; i++) await mouse('mouseMoved', 300 + 25 * i, 200 + 12.5 * i, { buttons: 1 });
  await sleep(200);
  await mouse('mouseReleased', 400, 250, { clickCount: 1 });
  await still();
  const afterDrag = await proj();
  await cdp.send('Input.dispatchMouseEvent', { type: 'mouseWheel', x: 400, y: 250, deltaX: 0, deltaY: -400 }, session);
  await sleep(100);
  await still();
  const afterWheel = await proj();
  const z1 = (await evaluate(cdp, session, '__map.stats()')).zoom;
  return { lonlat: L, after_drag: afterDrag, expected_after_drag: [400, 250], after_wheel: afterWheel, zoom_before: z0, zoom_after: z1 };
}

async function shoot(cdp, shot) {
  const page = await openPage(cdp, `${shot.base || plan.base}?${shot.query}`,
    { width: shot.width, height: shot.height, dpr: shot.dpr || 1, timeout_ms: plan.timeout_ms || 120000 });
  const { sessionId, state, errors } = page;
  const result = { name: shot.name, query: shot.query, load_ms: page.load_ms, state, errors };
  if (state === 'ready') {
    // A chunked map: wait until the chunks of the view are loaded.
    result.settled = await evaluate(cdp, sessionId, 'window.__map.settled ? __map.settled(60000) : null');
    // pixelStats() draws a frame first, so that stats() describes a frame with every chunk in.
    result.pixels = await evaluate(cdp, sessionId, '__map.pixelStats()');
    result.stats = await evaluate(cdp, sessionId, '__map.stats()');
    result.zero_copy = await evaluate(cdp, sessionId, 'typeof __map.zeroCopy === "function" ? __map.zeroCopy() : __map.zeroCopy');
    result.renderer = await evaluate(cdp, sessionId, '__map.renderer');
    result.gl_errors = await evaluate(cdp, sessionId, '__map.errors()');
    result.points = await evaluate(
      cdp,
      sessionId,
      `(${JSON.stringify(shot.points || [])}).map(p => __map.project(p[0], p[1]))`,
    );
    if (shot.bench) result.bench_ms = await evaluate(cdp, sessionId, `__map.bench(${shot.bench})`);
    if (shot.interact) result.interaction = await interact(cdp, sessionId);
    if (shot.resize) {
      // A window resize after load: the page must redraw on its own at the new size.
      const [w, h] = shot.resize;
      const centre = await evaluate(cdp, sessionId, `__map.unproject(${shot.width / 2}, ${shot.height / 2})`);
      await cdp.send('Emulation.setDeviceMetricsOverride',
        { width: w, height: h, deviceScaleFactor: shot.dpr || 1, mobile: false }, sessionId);
      await sleep(1000);
      const s = await evaluate(cdp, sessionId, '__map.stats()');
      result.after_resize = {
        canvas: [s.canvasWidth, s.canvasHeight],
        frames_before: result.stats.frames,
        frames_after: s.frames,
        old_centre_now_at: await evaluate(cdp, sessionId, `__map.project(${centre[0]}, ${centre[1]})`),
      };
    }
    if (shot.evals) {
      result.evals = {};
      for (const e of shot.evals) result.evals[e] = await evaluate(cdp, sessionId, e);
    }
    // Draw once more so that the screenshot shows a fresh frame.
    await evaluate(cdp, sessionId, '__map.pixelStats() && 0');
    await sleep(100);
    const shotData = await cdp.send('Page.captureScreenshot', { format: 'png' }, sessionId);
    const file = join(plan.out, `${shot.name}.png`);
    writeFileSync(file, Buffer.from(shotData.data, 'base64'));
    result.file = file;
  }
  await page.detach();
  return result;
}

const tried = [];
const browser = await start(plan, tried);
if (!browser) {
  console.log(JSON.stringify({ skipped: 'no headless browser started', tried }, null, 2));
  process.exit(2);
}
// plan.browsers: 2 to draw the pages in two browsers, if there is a slot for the second.
const others = [];
for (let i = 1; i < (plan.browsers || 1); i++) {
  const b = await start(plan, tried, undefined, { wait: false });
  if (b) others.push(b);
}
const results = [];
try {
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  const version = await cdp.send('Browser.getVersion');
  let next = 0;
  const draw = async (c) => {
    while (next < plan.shots.length) {
      const i = next++;
      results[i] = await shoot(c, plan.shots[i]);
    }
  };
  await Promise.all([draw(cdp), ...others.map(async (b) => {
    const c = new Cdp(b.ws);
    await c.open();
    await draw(c);
  })]);
  console.log(JSON.stringify({ browser: version.product, bin: browser.bin, results }, null, 2));
} finally {
  for (const b of [browser, ...others]) await stop(b);
}
process.exit(0);
