// Headless Chrome through the DevTools protocol, with no dependency (Node >= 22:
// global fetch and WebSocket): the shared part of shoot.mjs, route.mjs, chunks.mjs and
// phone.mjs. A browser is either launched here (start) or attached to (attach: a
// browser already running with a DevTools port, such as Chrome on a phone reached
// through `adb forward`), which is then never killed: stop() only closes the socket.

import { spawn } from 'node:child_process';
import { mkdtempSync, mkdirSync, rmSync, existsSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

export const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

// OSM_NG_CHROME: a browser (or a wrapper starting one) to try first.
export const candidates = (plan) => [process.env.OSM_NG_CHROME, plan.chrome, '/usr/bin/google-chrome', '/snap/bin/chromium', '/usr/bin/chromium'].filter(
  (c) => c && existsSync(c),
);

// Software GL by default, so results do not depend on the machine. OSM_NG_GL=gpu uses the
// real GPU (ANGLE on EGL), for meaningful frame times; OSM_NG_GL=<angle backend> picks
// another ANGLE backend (e.g. vulkan).
export const defaultGl = process.env.OSM_NG_GL || 'swiftshader';
const glFlags = (gl) =>
  gl === 'swiftshader'
    ? ['--use-angle=swiftshader', '--enable-unsafe-swiftshader']
    : ['--enable-gpu', '--ignore-gpu-blocklist', `--use-angle=${gl === 'gpu' ? 'gl-egl' : gl}`];

// M8: the browser profile holds the offline store (OPFS) and the service worker's cache,
// tens of MB per run: never under /tmp (a small tmpfs here). OSM_NG_CHROME_DIR if set,
// else _build-chrome/ at the repository's root (ignored by git like the other _build-*).
const profileRoot = () => {
  const dir = process.env.OSM_NG_CHROME_DIR || join(dirname(fileURLToPath(import.meta.url)), '..', '..', '_build-chrome');
  mkdirSync(dir, { recursive: true });
  return dir;
};

export async function launch(bin, plan, gl = defaultGl) {
  const profile = mkdtempSync(join(profileRoot(), 'osm-ng-chrome-'));
  const proc = spawn(
    bin,
    [
      '--headless=new',
      '--no-sandbox',
      '--no-first-run',
      '--disable-gpu-sandbox',
      ...glFlags(gl),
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

export class Cdp {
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

export async function evaluate(cdp, session, expression) {
  const r = await cdp.send('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true }, session);
  if (r.exceptionDetails) throw new Error(`${expression}: ${JSON.stringify(r.exceptionDetails).slice(0, 400)}`);
  return r.result.value;
}


// Starts the first browser of the candidates that works: { proc, profile, ws, bin },
// or null with the reasons in tried.
export async function start(plan, tried, gl = defaultGl) {
  for (const bin of candidates(plan)) {
    try {
      const b = await launch(bin, plan, gl);
      b.bin = bin;
      b.gl = gl;
      return b;
    } catch (e) {
      tried.push(String(e.message).slice(0, 300));
    }
  }
  return null;
}

// As start, for the suites that check motion and state rather than pixels: on the GPU when
// the browser has WebGL2 with it, else in software, several times slower. OSM_NG_GL forces one.
export async function startFast(plan, tried) {
  for (const gl of process.env.OSM_NG_GL ? [process.env.OSM_NG_GL] : ['gpu', 'swiftshader']) {
    const browser = await start(plan, tried, gl);
    if (!browser) continue;
    const cdp = new Cdp(browser.ws);
    await cdp.open();
    const { targetId } = await cdp.send('Target.createTarget', { url: 'about:blank' });
    const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
    const ok = await evaluate(cdp, sessionId, "!!document.createElement('canvas').getContext('webgl2')").catch(() => false);
    await cdp.send('Target.closeTarget', { targetId });
    cdp.ws.close();
    if (ok) return browser;
    tried.push(`${gl}: no WebGL2`);
    await stop(browser);
  }
  return null;
}

// Attaches to a running browser: its WebSocket endpoint from
// http://HOST:PORT/json/version (a desktop Chrome started with --remote-debugging-port,
// or Chrome on a phone through `adb forward tcp:PORT localabstract:chrome_devtools_remote`).
// { ws, version, attached: true }, or throws after timeout_ms.
export async function attach(endpoint, { timeout_ms = 10000 } = {}) {
  const url = /^https?:/.test(endpoint) ? endpoint : `http://127.0.0.1:${endpoint}`;
  const t0 = Date.now();
  let last;
  while (Date.now() - t0 < timeout_ms) {
    try {
      const r = await fetch(`${url}/json/version`);
      const v = await r.json();
      if (v.webSocketDebuggerUrl) return { ws: v.webSocketDebuggerUrl, version: v, attached: true };
      last = new Error(`no webSocketDebuggerUrl in ${JSON.stringify(v).slice(0, 200)}`);
    } catch (e) {
      last = e;
    }
    await sleep(250);
  }
  throw new Error(`no browser to attach to at ${url}: ${last && last.message}`);
}

// Stops a launched browser; for an attached one, only closes our socket.
export async function stop(browser) {
  if (browser.attached) {
    try { browser.cdp?.ws.close(); } catch {}
    return;
  }
  browser.proc.kill('SIGKILL');
  await sleep(300);
  rmSync(browser.profile, { recursive: true, force: true });
}

// The files a map can do without, which the page looks for: a 404 for them is no error.
// (Without a cell pack, NAME.rcells, it takes NAME.routing; a pack named in the URL must
// load, or the page is not ready.)
export const optional = (e) => /404 .*\.((regions|places|transit)\.json|rcells|routing)$/.test(e.trim());

// Opens a page in a new target and waits for window.__map.ready (or failed):
// { targetId, sessionId, state, errors, load_ms, detach }. With emulate: false (an
// attached phone), the page keeps the device's own viewport and pixel ratio.
export async function openPage(cdp, url, { width, height, dpr = 1, timeout_ms = 120000, emulate = true }) {
  const { targetId } = await cdp.send('Target.createTarget', { url: 'about:blank' });
  const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
  const errors = [];
  const listener = (msg) => {
    if (msg.sessionId !== sessionId) return;
    if (msg.method === 'Runtime.consoleAPICalled' && (msg.params.type === 'error' || msg.params.type === 'assert'))
      errors.push(msg.params.args.map((a) => a.value ?? a.description).join(' '));
    if (msg.method === 'Runtime.exceptionThrown') errors.push(msg.params.exceptionDetails.exception?.description || msg.params.exceptionDetails.text);
    if (msg.method === 'Log.entryAdded' && msg.params.entry.level === 'error') {
      const e = `${msg.params.entry.text} ${msg.params.entry.url || ''}`;
      if (!optional(e)) errors.push(e);
    }
  };
  cdp.listeners.push(listener);
  for (const d of ['Runtime', 'Log', 'Page']) await cdp.send(`${d}.enable`, {}, sessionId);
  if (emulate) await cdp.send('Emulation.setDeviceMetricsOverride', { width, height, deviceScaleFactor: dpr, mobile: false }, sessionId);
  const t0 = Date.now();
  // M8: OSM_NG_STORE=0 runs every page without the offline store (store=0), so that the
  // suites run both with and without it.
  if (process.env.OSM_NG_STORE && !/[?&]store=/.test(url)) url += `${url.includes('?') ? '&' : '?'}store=${process.env.OSM_NG_STORE}`;
  await cdp.send('Page.navigate', { url }, sessionId);
  let state = null;
  while (Date.now() - t0 < timeout_ms) {
    state = await evaluate(cdp, sessionId, 'window.__map ? (window.__map.ready ? "ready" : (window.__map.failed || null)) : null').catch(() => null);
    if (state) break;
    await sleep(200);
  }
  const detach = async () => {
    cdp.listeners = cdp.listeners.filter((l) => l !== listener);
    await cdp.send('Target.closeTarget', { targetId });
  };
  return { targetId, sessionId, state, errors, load_ms: Date.now() - t0, detach };
}
