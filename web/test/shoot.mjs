// Headless screenshots and measurements of the viewer, through the Chrome DevTools
// protocol, with no dependency (Node >= 22: global fetch and WebSocket).
//
//   node shoot.mjs PLAN.json
//
// PLAN.json: { "base": "http://127.0.0.1:8123/", "out": "dir", "chrome": "/usr/bin/google-chrome",
//   "shots": [ { "name": "monaco-whole", "query": "pack=data/monaco.pack&hud=0",
//                "width": 1024, "height": 768, "points": [[7.42, 43.73], ...],
//                "bench": 20, "evals": ["js expression", ...], "interact": true,
//                "dpr": 2, "resize": [640, 480] } ] }
// For each shot: loads base?query, waits for window.__map.ready, records stats, pixel
// statistics, project() of the points, console errors, optionally bench(n) frame times,
// and saves out/name.png. Prints one JSON document. Exit code 2 when no browser works.

import { spawn } from 'node:child_process';
import { mkdtempSync, readFileSync, writeFileSync, rmSync, existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const candidates = [plan.chrome, '/usr/bin/google-chrome', '/snap/bin/chromium', '/usr/bin/chromium'].filter(
  (c) => c && existsSync(c),
);

// Software GL by default, so results do not depend on the machine. OSM_NG_GL=gpu uses the
// real GPU (ANGLE on EGL), for meaningful frame times; OSM_NG_GL=<angle backend> picks
// another ANGLE backend (e.g. vulkan).
const gl = process.env.OSM_NG_GL || 'swiftshader';
const glFlags =
  gl === 'swiftshader'
    ? ['--use-angle=swiftshader', '--enable-unsafe-swiftshader']
    : ['--enable-gpu', '--ignore-gpu-blocklist', `--use-angle=${gl === 'gpu' ? 'gl-egl' : gl}`];

async function launch(bin) {
  const profile = mkdtempSync(join(plan.tmp || tmpdir(), 'osm-ng-chrome-'));
  const proc = spawn(
    bin,
    [
      '--headless=new',
      '--no-sandbox',
      '--no-first-run',
      '--disable-gpu-sandbox',
      ...glFlags,
      '--hide-scrollbars',
      '--remote-debugging-port=0',
      `--user-data-dir=${profile}`,
      'about:blank',
    ],
    { stdio: ['ignore', 'ignore', 'pipe'] },
  );
  let stderr = '';
  proc.stderr.on('data', (d) => (stderr += d));
  for (let i = 0; i < 300; i++) {
    const m = stderr.match(/DevTools listening on (ws:\/\/[^\s]+)/);
    if (m) return { proc, profile, ws: m[1] };
    if (proc.exitCode !== null) break;
    await sleep(100);
  }
  proc.kill('SIGKILL');
  rmSync(profile, { recursive: true, force: true });
  throw new Error(`${bin} did not start: ${stderr.slice(0, 500)}`);
}

class Cdp {
  constructor(url) {
    this.ws = new WebSocket(url);
    this.id = 0;
    this.pending = new Map();
    this.listeners = [];
    this.ws.onmessage = (ev) => {
      const msg = JSON.parse(ev.data);
      if (msg.id !== undefined && this.pending.has(msg.id)) {
        const { resolve, reject } = this.pending.get(msg.id);
        this.pending.delete(msg.id);
        if (msg.error) reject(new Error(JSON.stringify(msg.error)));
        else resolve(msg.result);
      } else for (const l of this.listeners) l(msg);
    };
  }
  open() {
    return new Promise((resolve, reject) => {
      this.ws.onopen = resolve;
      this.ws.onerror = reject;
    });
  }
  send(method, params = {}, sessionId) {
    const id = ++this.id;
    this.ws.send(JSON.stringify({ id, method, params, sessionId }));
    return new Promise((resolve, reject) => this.pending.set(id, { resolve, reject }));
  }
}

async function evaluate(cdp, session, expression) {
  const r = await cdp.send('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true }, session);
  if (r.exceptionDetails) throw new Error(`${expression}: ${JSON.stringify(r.exceptionDetails).slice(0, 400)}`);
  return r.result.value;
}

// Drag and wheel through real input events: the point under the cursor must follow the
// drag, then stay under the cursor while zooming (zoom +1 for a wheel delta of -400).
async function interact(cdp, session) {
  const mouse = (type, x, y, extra = {}) =>
    cdp.send('Input.dispatchMouseEvent', { type, x, y, button: 'left', ...extra }, session);
  const L = await evaluate(cdp, session, '__map.unproject(300, 200)');
  const proj = () => evaluate(cdp, session, `__map.project(${L[0]}, ${L[1]})`);
  const z0 = (await evaluate(cdp, session, '__map.stats()')).zoom;
  await mouse('mousePressed', 300, 200, { clickCount: 1, buttons: 1 });
  for (let i = 1; i <= 4; i++) await mouse('mouseMoved', 300 + 25 * i, 200 + 12.5 * i, { buttons: 1 });
  await mouse('mouseReleased', 400, 250, { clickCount: 1 });
  const afterDrag = await proj();
  await cdp.send('Input.dispatchMouseEvent', { type: 'mouseWheel', x: 400, y: 250, deltaX: 0, deltaY: -400 }, session);
  await sleep(100);
  const afterWheel = await proj();
  const z1 = (await evaluate(cdp, session, '__map.stats()')).zoom;
  return { lonlat: L, after_drag: afterDrag, expected_after_drag: [400, 250], after_wheel: afterWheel, zoom_before: z0, zoom_after: z1 };
}

async function shoot(cdp, shot) {
  const { targetId } = await cdp.send('Target.createTarget', { url: 'about:blank' });
  const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
  const errors = [];
  const listener = (msg) => {
    if (msg.sessionId !== sessionId) return;
    if (msg.method === 'Runtime.consoleAPICalled' && (msg.params.type === 'error' || msg.params.type === 'assert'))
      errors.push(msg.params.args.map((a) => a.value ?? a.description).join(' '));
    if (msg.method === 'Runtime.exceptionThrown') errors.push(msg.params.exceptionDetails.exception?.description || msg.params.exceptionDetails.text);
    if (msg.method === 'Log.entryAdded' && msg.params.entry.level === 'error') errors.push(`${msg.params.entry.text} ${msg.params.entry.url || ''}`);
  };
  cdp.listeners.push(listener);
  for (const d of ['Runtime', 'Log', 'Page']) await cdp.send(`${d}.enable`, {}, sessionId);
  await cdp.send(
    'Emulation.setDeviceMetricsOverride',
    { width: shot.width, height: shot.height, deviceScaleFactor: shot.dpr || 1, mobile: false },
    sessionId,
  );
  const t0 = Date.now();
  await cdp.send('Page.navigate', { url: `${plan.base}?${shot.query}` }, sessionId);
  let state = null;
  while (Date.now() - t0 < (plan.timeout_ms || 120000)) {
    state = await evaluate(cdp, sessionId, 'window.__map ? (window.__map.ready ? "ready" : (window.__map.failed || null)) : null').catch(() => null);
    if (state) break;
    await sleep(200);
  }
  const result = { name: shot.name, query: shot.query, load_ms: Date.now() - t0, state, errors };
  if (state === 'ready') {
    result.stats = await evaluate(cdp, sessionId, '__map.stats()');
    result.pixels = await evaluate(cdp, sessionId, '__map.pixelStats()');
    result.zero_copy = await evaluate(cdp, sessionId, '__map.zeroCopy');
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
  cdp.listeners = cdp.listeners.filter((l) => l !== listener);
  await cdp.send('Target.closeTarget', { targetId });
  return result;
}

let browser = null;
const tried = [];
for (const bin of candidates) {
  try {
    browser = await launch(bin);
    browser.bin = bin;
    break;
  } catch (e) {
    tried.push(String(e.message).slice(0, 300));
  }
}
if (!browser) {
  console.log(JSON.stringify({ skipped: 'no headless browser started', tried }, null, 2));
  process.exit(2);
}
const results = [];
try {
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  const version = await cdp.send('Browser.getVersion');
  for (const shot of plan.shots) results.push(await shoot(cdp, shot));
  console.log(JSON.stringify({ browser: version.product, bin: browser.bin, results }, null, 2));
} finally {
  browser.proc.kill('SIGKILL');
  await sleep(300);
  rmSync(browser.profile, { recursive: true, force: true });
}
process.exit(0);
