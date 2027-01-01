// Headless test of the offline application (M8): the offline store (OPFS, web/store.mli),
// the service worker (web/sw.js), manifests and identities, eviction, region download.
// Driven by web/test/offline.sh, which builds the site and the data and writes the plan.
//
//   node offline.mjs PLAN.json
//
// The driver runs the HTTP server itself (web/serve.py with --log, so that every range
// request is counted), stops it to go offline, and launches Chrome on a profile
// directory of its own (OPFS and the service worker live there) which it keeps across
// browser restarts within a check and deletes at the end. Checks (plan.checks):
//
//   a  warm reload: a view and a route loaded twice; the second load makes no range
//      request for map chunks nor routing chunks (server log), and gives the same route.
//      Measured: cold and warm load times, requests, bytes, store read times.
//   b  offline: then the server is stopped; the same page, reloaded (and again after a
//      browser restart on the same profile), gives the same pixels and the same route;
//      and with the label worker (labelworker=1, its script and code cached by the
//      service worker after an online visit with it): labels from the worker (no
//      fallback), the same on screen as the page's own.
//      Control: on a fresh profile with sw=0, the reload with the server stopped fails
//      (so b's success is the service worker's, not the HTTP cache's).
//   c  regenerated data: a map and a cell pack in two versions under one name; after the
//      switch, the new identity is seen, the old version's files are removed from the
//      store, the drawing equals the new version's without the store, the route equals
//      native; with a page still holding the old manifest when the server switches, the
//      map chunks it then receives are refused (never drawn nor stored), and so are the
//      routing chunks a route then needs.
//   d  a small cap: files are evicted (counted) and the store stays under the cap; the
//      first route set again on the same page gives the same route without any routing
//      request (its chunks evicted from the store, the runtime keeping its copies); the
//      first view and route on a new page come back equal (refetched).
//   e  a map updated while a region is downloaded: (i) the data files of each version under
//      their own names, all on the server, only NAME.map and the routing files replaced;
//      (ii) every file replaced in place. A region downloaded on v1, the server moved to
//      v2 and the page opened online: v2's pixels and routes; then the server stopped:
//      v1's region, the same pixels and route as before, whatever the cap and after the
//      cache was cleared. A network too slow: v1's region, and a notice to reload on v2.
//      The server stopped while the page is open on v2, then a pan within the region to
//      chunks not loaded: the page opens again on v1 at the same place; with a route, it
//      offers to instead, and keeps the route. The update of the region interrupted (the
//      browser killed): v1's region still whole offline, then only the rest is fetched, and
//      offline v2's region is whole, v1's files gone. In (i) also: another tab writing the
//      index it had before the update, and a third version replacing the second.
//      Then the stores written before regions had a version (made by changing the index):
//      the manifests stored being the region's, or newer ones.
//   f  region download through the panel (size shown before, progress during), then
//      offline: views and pans inside the region load completely; random routes inside
//      it equal the native full-graph routes (hybrid mode) and, in strict mode, the same
//      pairs routed online in strict mode (strict routes stay in the cells loaded around
//      the endpoints, so they need not be the full graph's).
//   g  several regions of one map, by the drawer's buttons: updated at once, then with a
//      new one downloaded while they are of an older version; all whole offline each time.
//   h  an update through patches (osmq map-patch), the server without any, then with them:
//      one request for their index, fewer bytes, as many as announced, offline v2's pixels
//      and routes, v1's files gone; the server lost and the browser killed on the way, then
//      only the rest fetched; patches or their index damaged or missing: whole chunks
//      instead, the same update; the map and the cell pack each with patches of its own,
//      used without the other's; both in several files, one of them missing, cut short or
//      damaged: whole chunks instead of its patches only. From v1 to v4 through the patches
//      of v2: with those of both steps, the first ones missing or damaged, their index
//      missing, no chain for the map or for the routing. Then g with patches: at the edges of
//      the regions, the chunks whose patch needs one that is not there fetched whole. With
//      OFFLINE_PAIR, the update of a whole map, measured: bytes, time, the page's longest task,
//      the worker's memory.
//   i  a small update of a region installed by itself, without any action, dialog nor notice:
//      offline v2's pixels and routes, v1's files gone; the page open meanwhile stays on
//      v1 and goes on, even without the network, and leaves it at that. From v1 to v4, two
//      versions later, through the patches of both. Only offered when it is larger than the limit (or
//      turns out to be, its patches being damaged) or when the browser saves data; not started by a
//      hidden page. Two tabs: one update, nothing asked twice, and the tab that did not
//      make it, writing the index last, keeps it. The server lost on the way, then back; the button
//      Cancel; the limit of mobile data (a simulated navigator.connection), the network
//      changing before or during it, and the two settings, kept for the next visit and
//      followed by the other tabs; the update asked for, or another region downloaded, during it; the region
//      removed in another tab during it. (In e, g and h: autoupdate=0.)
//   bench  a cold benchmark path (plan.bench), chunks from the network (store=0) then
//      from the store, alternating; the store rounds must make no range request.
//
// Prints a report; exit code 1 on failure, 2 when no browser starts. Every wait is
// bounded: a page that reports an error (__map.failed) or is not ready in time fails its
// check with the page's errors; a DevTools call without an answer (a page stuck) throws
// after plan.call_timeout_s (default 300 s; a benchmark run, plan.bench_timeout_s,
// 1800 s); the whole run stops after plan.timeout_s
// (default 5400 s) with the report so far. Browsers still open are killed on exit.
//
// With plan.jobs over 1, the checks run at the same time, as many processes of this script
// at most (parts, at the end): each its own server, site and profiles. h and i are cut in
// several parts. What is measured (bench, OFFLINE_PAIR) runs alone, last. On a machine that
// is busy with something else, four at most.

import { spawn, execFileSync } from 'node:child_process';
import { cchRoute } from './native.mjs';
import { readFileSync, writeFileSync, writeSync, existsSync, rmSync, mkdirSync, symlinkSync, renameSync, readdirSync, unlinkSync, statSync, cpSync } from 'node:fs';
import { join, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';
import { availableParallelism, loadavg } from 'node:os';
import vm from 'node:vm';
import { createHash } from 'node:crypto';
import { Cdp, evaluate, sleep, candidates, spawnBrowser, startFast, stop as stopBrowser } from './cdp.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));
vm.runInThisContext(readFileSync(join(here, '..', 'store_hash.js'), 'utf8'));
// Unless OSM_NG_GL says: on the GPU if the browser has WebGL2 with it. In software it is
// much slower, and only so many browsers run at the same time (cdp.mjs). The parts are told.
if (!plan.gl) {
  const b = await startFast(plan, []);
  plan.gl = b?.gl ?? 'swiftshader';
  if (b) await stopBrowser(b);
  console.log(`GL: ${plan.gl}`);
}
const failures = [];
const report = [];
const fail = (m) => { failures.push(m); report.push(`  FAIL ${m}`); };
const note = (m) => report.push(`  ${m}`);
const progress = (m) => console.error(`offline: ${new Date().toISOString().slice(11, 19)} ${m}`);
// A promise, or an error after ms (a DevTools call that never answers: a stuck page).
const bounded = (p, ms, what) => {
  let timer;
  return Promise.race([p, new Promise((_, reject) => (timer = setTimeout(() => reject(new Error(`no answer in ${ms / 1000} s: ${what}`)), ms)))])
    .finally(() => clearTimeout(timer));
};
const callTimeout = 1000 * (plan.call_timeout_s ?? 300);
// A benchmark path under SwiftShader: frames of up to a second, hundreds of them.
const benchTimeout = 1000 * (plan.bench_timeout_s ?? 1800);
const kB = (b) => `${(b / 1e3).toFixed(0)} kB`;
const MB = (b) => `${(b / 1048576).toFixed(2)} MB`;

// ---- The server ----

let server = null;
async function startServer(latency = 0, slow = '') {
  // One server at a time: a check that stopped early may have left its own running (a
  // second one could not bind the port, and the probe below would reach the first).
  await stopServer();
  server = spawn('python3', [plan.serve, plan.site, '--port', String(plan.port), '--log', plan.log, '--latency', String(latency), '--slow', slow], { stdio: ['ignore', 'ignore', 'pipe'] });
  let stderr = '';
  server.stderr.on('data', (d) => (stderr += d));
  for (let i = 0; i < 100; i++) {
    if (server.exitCode !== null) throw new Error(`server exited (${server.exitCode}): ${stderr.slice(-400)}`);
    try { await fetch(`http://127.0.0.1:${plan.port}/index.html`, { method: 'HEAD' }); return; } catch {}
    await sleep(50);
  }
  throw new Error('server did not start');
}
async function stopServer() {
  if (!server) return;
  // Waiting for 'exit' of a process already gone would wait forever.
  if (server.exitCode === null && server.signalCode === null) {
    const exited = new Promise((r) => server.once('exit', r));
    server.kill('SIGKILL');
    await bounded(exited, 10000, 'server exit');
  }
  server = null;
  // Gone for good: a connection must be refused now.
  for (let i = 0; i < 50; i++) {
    try { await fetch(`http://127.0.0.1:${plan.port}/index.html`, { method: 'HEAD' }); } catch { return; }
    await sleep(50);
  }
  throw new Error('server still answers');
}
// Requests logged since mark: [{ path, range, status, bytes }].
const logLines = () => (existsSync(plan.log) ? readFileSync(plan.log, 'utf8').split('\n').filter(Boolean) : []);
function requestsSince(mark) {
  return logLines().slice(mark).map((l) => {
    const [, path, range, status, bytes] = l.split(' ');
    return { path, range: range === '-' ? null : range, status: +status, bytes: +bytes };
  });
}
const rangeRequests = (rs, ext) => rs.filter((r) => r.range && r.path.split('?')[0].endsWith(ext));

// ---- The browser, on a profile of our own ----

const glFlags = (gl) =>
  gl === 'swiftshader' ? ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'] : ['--enable-gpu', '--ignore-gpu-blocklist', `--use-angle=${gl === 'gpu' ? 'gl-egl' : gl}`];

const browsers = new Set();
async function launch(profile) {
  const bin = candidates(plan)[0];
  if (!bin) return null;
  mkdirSync(profile, { recursive: true });
  const started = await spawnBrowser(bin, ['--headless=new', '--no-sandbox', '--no-first-run', '--disable-gpu-sandbox', ...glFlags(plan.gl), '--hide-scrollbars',
    '--remote-debugging-port=0', `--user-data-dir=${profile}`, 'about:blank'], plan.gl).catch(() => null);
  if (!started) return null;
  const cdp = new Cdp(started.ws);
  await cdp.open();
  const b = { proc: started.proc, cdp, profile };
  browsers.add(b);
  return b;
}
async function close(b) {
  // A clean exit, so that the profile (OPFS, service worker) is written out.
  try { await bounded(b.cdp.send('Browser.close'), 10000, 'Browser.close'); } catch {}
  for (let i = 0; i < 50 && b.proc.exitCode === null; i++) await sleep(100);
  if (b.proc.exitCode === null) b.proc.kill('SIGKILL');
  browsers.delete(b);
  await sleep(200);
}

// Network errors are expected offline (a fetch tried first, a sibling probed): kept
// apart from the other errors.
const offlineNoise = (e) => /ERR_CONNECTION_REFUSED|Failed to fetch|NetworkError|net::ERR_FAILED|fetching chunks|fetching routing data|Failed to load resource|from the store/.test(e);

// Whether small updates of the regions are installed by themselves (autoupdate): only where
// a check is not about the update on demand.
let byItself = true;
async function open(b, query, { width = 800, height = 600, timeout = 120000, wait = 20000, before = '' } = {}) {
  const cdp = b.cdp;
  const { targetId } = await bounded(cdp.send('Target.createTarget', { url: 'about:blank' }), callTimeout, 'Target.createTarget');
  const { sessionId } = await bounded(cdp.send('Target.attachToTarget', { targetId, flatten: true }), callTimeout, 'Target.attachToTarget');
  const errors = [];
  const listener = (msg) => {
    if (msg.sessionId !== sessionId) return;
    if (msg.method === 'Runtime.consoleAPICalled' && (msg.params.type === 'error' || msg.params.type === 'assert'))
      errors.push(msg.params.args.map((a) => a.value ?? a.description).join(' '));
    if (msg.method === 'Runtime.exceptionThrown') {
      // "Uncaught (in promise)" and where, besides the value (an OCaml exception shows
      // only as [object WebAssembly.Exception]).
      const d = msg.params.exceptionDetails;
      const at = d.url ? ` at ${d.url.split('/').pop()}:${d.lineNumber}` : '';
      const top = d.stackTrace?.callFrames?.[0];
      errors.push(`${d.text}: ${d.exception?.description || ''}${at}${top ? ` (${top.functionName || '?'} ${top.url.split('/').pop()}:${top.lineNumber})` : ''}`);
    }
    if (msg.method === 'Log.entryAdded' && msg.params.entry.level === 'error') errors.push(`${msg.params.entry.text} ${msg.params.entry.url || ''}`);
  };
  cdp.listeners.push(listener);
  for (const d of ['Runtime', 'Log', 'Page']) await bounded(cdp.send(`${d}.enable`, {}, sessionId), callTimeout, `${d}.enable`);
  await bounded(cdp.send('Emulation.setDeviceMetricsOverride', { width, height, deviceScaleFactor: 1, mobile: false }, sessionId), callTimeout, 'setDeviceMetricsOverride');
  if (before) await bounded(cdp.send('Page.addScriptToEvaluateOnNewDocument', { source: before }, sessionId), callTimeout, 'addScriptToEvaluateOnNewDocument');
  const t0 = Date.now();
  // manifestwait: the server's manifests, however loaded the machine; the stored ones only
  // when it is stopped; none (wait: null): as a user's page, the stored ones first. plan.query (OFFLINE_QUERY): parameters added to every page, e.g. chunkbudget=0.
  await bounded(cdp.send('Page.navigate', { url: `${plan.base}?${wait === null ? '' : `manifestwait=${wait}&`}${query}${byItself ? '' : '&autoupdate=0'}${plan.query ? '&' + plan.query : ''}` }, sessionId), callTimeout, 'Page.navigate');
  let state = null;
  while (Date.now() - t0 < timeout) {
    // Each poll bounded too: a page whose main thread is stuck never answers.
    state = await bounded(evaluate(cdp, sessionId, 'window.__map ? (window.__map.ready ? "ready" : (window.__map.failed || null)) : null'), 10000, 'ready?')
      .catch(() => null);
    if (state) break;
    await sleep(50);
  }
  if (!state) {
    // Where it stopped: what the page has, its last requests, and the workers there are.
    const seen = (e) => bounded(evaluate(cdp, sessionId, e), 10000, 'state').catch((x) => x.message);
    const where = {
      page: await seen("[document.readyState, typeof window.__map, window.__map ? Object.keys(window.__map).length : 0, !!navigator.serviceWorker?.controller, Math.round(performance.now()), document.body?.innerText.slice(0, 200)]"),
      loaded: await seen("performance.getEntriesByType('resource').slice(-15).map((r) => [r.name.split('/').pop(), Math.round(r.startTime), Math.round(r.responseEnd), r.responseStatus].join(' '))"),
      targets: await bounded(cdp.send('Target.getTargets', {}), 10000, 'targets').then((t) => t.targetInfos.map((i) => `${i.type} ${i.url.split('/').pop()}`), (x) => x.message),
    };
    report.push(`  not ready: ${JSON.stringify(where)}`);
  }
  if (!state) state = `not ready after ${(timeout / 1000).toFixed(0)} s` + (errors.length ? `; page errors: ${JSON.stringify(errors).slice(0, 600)}` : '; no page error');
  else if (state !== 'ready') state = `failed: ${state}` + (errors.length ? `; page errors: ${JSON.stringify(errors).slice(0, 600)}` : '');
  const p = {
    s: sessionId, state, errors, readyMs: Date.now() - t0, t0,
    ev: (e, ms = callTimeout) =>
      bounded(evaluate(cdp, sessionId, e), ms, e.slice(0, 80)).catch((x) => {
        throw new Error(`${x.message}${errors.length ? `; page errors: ${JSON.stringify(errors).slice(0, 800)}` : ''}`);
      }),
    detach: async () => {
      cdp.listeners = cdp.listeners.filter((l) => l !== listener);
      await bounded(cdp.send('Target.closeTarget', { targetId }), 30000, 'Target.closeTarget').catch(() => {});
    },
  };
  return p;
}

async function routeDone(p, logged = 1, timeout = 120000) {
  const t0 = Date.now();
  for (;;) {
    const st = await p.ev('__map.routeState()');
    if (st.pending === 0 && st.logged >= logged) return st;
    if (Date.now() - t0 > timeout) return st;
    await sleep(25);
  }
}
const LOG_FIELDS = 21;
async function routeLog(p) {
  const flat = await p.ev('Array.from(__map.routeLog())');
  const out = [];
  for (let i = 0; i < flat.length; i += LOG_FIELDS) out.push(flat.slice(i, i + LOG_FIELDS));
  return out;
}
// Loads a page and waits for the map (and the route, if any): timings.
async function load(b, query, opts = {}) {
  const p = await open(b, query, opts);
  if (p.state !== 'ready') return p;
  p.settled = await p.ev('__map.settled(120000)');
  p.settleMs = Date.now() - p.t0;
  if (opts.route) {
    p.routeState = await routeDone(p);
    p.routeMs = Date.now() - p.t0;
    p.route = (await routeLog(p)).slice(-1)[0];
  }
  p.stats = await p.ev('__map.stats()');
  return p;
}
// The files beside a map that may be missing (places, metro lines, named regions, patches).
const optional = (e) => /404 .*\.((places|transit|regions)\.json|patchchain)/.test(e);
// The app shell wholly in the service worker's cache (the label worker's part, sent once it
// started, too): before the server stops.
const shellCached = async (p) => {
  for (let i = 0; i < 200 && !(await p.ev('(() => { const w = __map.labelWorker(); return __map.shellCached && !!w && w.results > 0; })()')); i++) await sleep(100);
};
const realErrors = async (p, offline) => {
  const all = p.errors.concat(p.state === 'ready' ? await p.ev('__map.errors()') : []).filter((e) => !optional(e));
  return offline ? all.filter((e) => !offlineNoise(e)) : all;
};
async function canvas(p) {
  await p.ev('__map.settled(60000)');
  return p.ev('__map.readCanvas()');
}
function pixelDiff(a, b) {
  if (!a || !b || a.width !== b.width || a.height !== b.height) return { differ: Infinity };
  const x = Buffer.from(a.rgba, 'base64'), y = Buffer.from(b.rgba, 'base64');
  let differ = 0, most = 0;
  for (let i = 0; i < x.length; i += 4) {
    const d = Math.max(Math.abs(x[i] - y[i]), Math.abs(x[i + 1] - y[i + 1]), Math.abs(x[i + 2] - y[i + 2]));
    if (d) differ++;
    if (d > most) most = d;
  }
  return { differ, most, share: differ / (x.length / 4) };
}

// ---- The native reference ----

const FIELDS = ['snap0', 'snap1', 'route', 'cost', 'length_dm', 'points', 'arcs', 'kind', 'edge0', 'seg0', 'edge1', 'seg1', 'x0', 'y0', 'x1', 'y1'];
function native(pack, entries) {
  const file = join(plan.work, 'queries.txt');
  writeFileSync(file, entries.map((e) => [e[0], e[1], e[2], e[3], e[4], 'inf'].join(' ')).join('\n') + '\n');
  const out = cchRoute(plan.relay, [pack, file, '--polyline', '0']).trimEnd().split('\n');
  return out.map((l) => l.split(' ').map(Number));
}
const differences = (e, ref) => FIELDS.filter((_, i) => e[5 + i] !== ref[i]).map((n) => `${n} ${e[5 + FIELDS.indexOf(n)]} != ${ref[FIELDS.indexOf(n)]}`);
const sameRoute = (a, b) => a && b && a.length === b.length && a.every((v, i) => v === b[i]);
const routeText = (e) => (e ? `${(e[9] / 1e4).toFixed(3)} km, ${e[10]} points, ${e[11]} arcs, status ${e[7]}` : 'none');

// ---- Manifest keys (as web/store.ml computes them) ----

function sections(buf) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const n = dv.getUint32(12, true);
  const out = {};
  for (let i = 0; i < n; i++) {
    const e = 32 + 48 * i;
    const name = new TextDecoder().decode(buf.subarray(e, e + 24)).replace(/\0+$/, '');
    out[name] = { offset: Number(dv.getBigUint64(e + 32, true)), count: Number(dv.getBigUint64(e + 40, true)) };
  }
  return { dv, out };
}
function manifestKeys(file) {
  const buf = new Uint8Array(readFileSync(file));
  const { dv, out } = sections(buf);
  const keys = [];
  const ver = dv.getUint32(8, true);
  // Map v8+ and routing cell pack v7+: SHA-256/128 keys ("s") and identity.
  const sha = (file.endsWith('.map') && ver >= 8) || (file.endsWith('.rcells') && ver >= 7);
  const hexKeys = (b, h, pfx) => {
    for (let i = 0; i < h.count / 16; i++)
      keys.push(pfx + Array.from(b.subarray(h.offset + 16 * i, h.offset + 16 * i + 16), (x) => x.toString(16).padStart(2, '0')).join(''));
  };
  if (file.endsWith('.map')) {
    hexKeys(buf, out.chunk_hash, sha ? 's' : 'm');
    // Format 5+: the index file's pages and their chunks.
    if (out.index_file && out.index_file.count > 0) {
      hexKeys(buf, out.page_hash, sha ? 's' : 'm');
      const index = new Uint8Array(readFileSync(join(dirname(file), new TextDecoder().decode(buf.subarray(out.index_file.offset, out.index_file.offset + out.index_file.count)))));
      for (let j = 0; j < out.pages.count / 4; j++) {
        const off = dv.getFloat64(out.pages.offset + 32 * j, true), len = dv.getFloat64(out.pages.offset + 32 * j + 8, true);
        const page = index.subarray(off, off + len);
        hexKeys(page, sections(page).out.chunk_hash, sha ? 's' : 'm');
      }
    }
  } else if (sha) {
    hexKeys(buf, out.chunk_hash, 's');
    if (out.page_hash && out.page_hash.count > 0) hexKeys(buf, out.page_hash, 's');
  } else {
    const h = out.chunk_hash;
    for (let i = 0; i < h.count / 2; i++) keys.push('r' + dv.getUint32(h.offset + 8 * i + 4, true).toString(16).padStart(8, '0') + dv.getUint32(h.offset + 8 * i, true).toString(16).padStart(8, '0'));
  }
  return { keys, identity: sha ? createHash('sha256').update(buf).digest('hex').slice(0, 32) : globalThis.StoreHash.blake2b128(buf) };
}
// The chunks of a paged map, by number: the key of each, its bytes in the data file.
function mapChunks(file) {
  const chunks = [];
  const read = (buf, { dv, out }, first, at, count) => {
    const f = (i) => dv.getFloat64(out.chunks.offset + 8 * i, true);
    for (let i = 0; i < count; i++) {
      const h = out.chunk_hash.offset + 16 * (at + i);
      chunks[first + i] = { key: 's' + Buffer.from(buf.subarray(h, h + 16)).toString('hex'), offset: f(9 * (at + i)), length: f(9 * (at + i) + 8) };
    }
  };
  const buf = new Uint8Array(readFileSync(file)), s = sections(buf);
  const index = new Uint8Array(readFileSync(file.replace(/\.map$/, '.mapidx')));
  const f = (name, i) => s.dv.getFloat64(s.out[name].offset + 8 * i, true);
  for (let j = 0; j < s.out.pages.count / 4; j++) {
    const page = index.slice(f('pages', 4 * j), f('pages', 4 * j) + f('pages', 4 * j + 1));
    read(page, sections(page), f('pages', 4 * j + 2), 0, f('pages', 4 * j + 3));
  }
  // The tiers without pages.
  for (const [name, n, first, inline] of [['tiers', 12, 4, 11], ['label_tiers', 8, 0, 7]])
    for (let k = 0; k < s.out[name].count; k += n) if (f(name, k + inline) >= 0) read(buf, s, f(name, k + first), f(name, k + inline), f(name, k + first + 1));
  return chunks;
}

// The items with a patch, from an index of patches (map_format/patch_set.mli) of less than
// 65536 items, in one file: the references of each, where its patch is.
function patchedItems(file) {
  const s = readFileSync(file), items = new Map();
  let pos = 64;
  const num = () => { let n = 0, m = 1, b; do { b = s[pos++]; n += (b & 127) * m; m *= 128; } while (b > 127); return n; };
  const zigzag = () => { const n = num(); return n % 2 ? -(n + 1) / 2 : n / 2; };
  if (s.readUInt32LE(8) !== 4 || num() !== 1) throw new Error(`${file}: not read here`);
  num();
  let count = 0;
  for (let n = num(); n > 0; n--) { num(); count += num(); }
  pos = 64 + s.readUInt32LE(12);
  const lengths = [];
  for (let k = 0; k < count; k += 256) { const n = num(); num(); if (n) pos += 4; lengths.push(n); }
  let offset = 0;
  for (const [k, length] of lengths.entries()) {
    const end = pos + length;
    let item = 256 * k, old = item;
    while (pos < end) {
      const t = num(), n = Math.floor(t / 4);
      if (t % 4 === 3) {
        const patch = { offset, length: num(), references: [] };
        for (let i = 0; i <= n; i++) { old += zigzag(); patch.references.push(old++); }
        offset += patch.length;
        items.set(item++, patch);
      } else {
        if (t % 4 === 1) old += zigzag() + n + 1;
        else if (t % 4 === 2) zigzag();
        item += n + 1;
      }
    }
  }
  return items;
}

// ---- Checks ----

const query = (r, extra = '') => `map=${r.map}&routing=${r.routing}&view=${r.view.join(',')}` +
  (r.route ? `&route=${r.route.map((p) => p.join(',')).join(';')}` : '') + (r.profile ? `&profile=${r.profile}` : '') + extra;

// a and b, for one region.
async function warmAndOffline(r) {
  const profile = join(plan.work, `profile-${r.name}`);
  rmSync(profile, { recursive: true, force: true });
  await startServer();
  let b = await launch(profile);
  if (!b) return 'nobrowser';
  report.push(`${r.name}: ${query(r)}`);
  const q = query(r);
  // Cold: an empty store.
  let mark = logLines().length;
  const cold = await load(b, q, { route: true });
  const coldReq = requestsSince(mark);
  if (cold.state !== 'ready') { fail(`${r.name} a: cold page not ready: ${cold.state}`); await cold.detach(); await close(b); return; }
  if (!cold.settled) fail(`${r.name} a: cold page not settled`);
  await cold.ev('__map.storeIdle()');
  const shell = await cold.ev('__map.shellCached');
  const coldStore = await cold.ev('__map.store()');
  const coldErr = await realErrors(cold, false);
  if (coldErr.length) fail(`${r.name} a: cold page errors ${JSON.stringify(coldErr).slice(0, 400)}`);
  note(`cold: ready ${cold.readyMs} ms, map settled ${cold.settleMs} ms, route ${cold.routeMs} ms; ${rangeRequests(coldReq, '.mapidx').length} index page and ${rangeRequests(coldReq, '.chunks').length} map range requests ` +
    `(${MB(rangeRequests(coldReq, '.chunks').reduce((a, x) => a + x.bytes, 0))}), ${rangeRequests(coldReq, '.rchunks').length} routing range requests ` +
    `(${MB(rangeRequests(coldReq, '.rchunks').reduce((a, x) => a + x.bytes, 0))}), ${coldReq.length} requests in all; route ${routeText(cold.route)}`);
  note(`  store after the cold load: ${coldStore.entries} files, ${MB(coldStore.bytes)}; writes ${coldStore.puts} in ${coldStore.writeMs.toFixed(0)} ms ` +
    `(${(coldStore.writeMs / Math.max(1, coldStore.puts)).toFixed(2)} ms each, worker); hashing ${(coldStore.hashMs / Math.max(1, coldStore.fetches)).toFixed(2)} ms per request ` +
    `(${(coldStore.fetchedBytes / 1048576 / (coldStore.hashMs / 1000)).toFixed(0)} MB/s); persisted ${coldStore.persisted}; shell cached ${shell}`);
  await cold.detach();
  // Warm: the same page again.
  mark = logLines().length;
  const warm = await load(b, q, { route: true });
  const warmReq = requestsSince(mark);
  const ws = await warm.ev('__map.store()');
  // Map chunks and index pages alike: from the store.
  const mr = rangeRequests(warmReq, '.chunks').concat(rangeRequests(warmReq, '.mapidx'));
  const rr = rangeRequests(warmReq, '.rchunks').concat(rangeRequests(warmReq, '.rcellsidx'));
  if (mr.length || rr.length) fail(`${r.name} a: warm reload made ${mr.length} map and ${rr.length} routing range requests: ${JSON.stringify(mr.concat(rr).slice(0, 5))}`);
  if (!warm.settled) fail(`${r.name} a: warm page not settled`);
  if (!sameRoute(warm.route, cold.route)) fail(`${r.name} a: warm route ${routeText(warm.route)} != cold ${routeText(cold.route)}`);
  const warmErr = await realErrors(warm, false);
  if (warmErr.length) fail(`${r.name} a: warm page errors ${JSON.stringify(warmErr).slice(0, 400)}`);
  note(`warm: ready ${warm.readyMs} ms, map settled ${warm.settleMs} ms, route ${warm.routeMs} ms; ${mr.length} map and ${rr.length} routing range requests ` +
    `(${warmReq.length} requests in all: ${[...new Set(warmReq.map((x) => x.path.split('?')[0]))].join(' ')}); ` +
    `${warm.stats.uploads} chunks read from the store, worker read ${(ws.readMs / Math.max(1, ws.hits)).toFixed(2)} ms per file ` +
    `(${ws.hits} reads, ${MB(ws.readBytes)}); routing chunks from the store: ${warm.routeState.cells ? warm.routeState.cells.storeHits : '-'}; same route: ${sameRoute(warm.route, cold.route)}`);
  if (r.native) {
    const ref = native(r.native, [warm.route]);
    const d = differences(warm.route, ref[0]);
    if (d.length) fail(`${r.name} a: route differs from native: ${d.join(', ')}`);
    else note(`  route = native (${r.native.split('/').pop()}): yes`);
  }
  const warmPixels = await canvas(warm);
  const onScreen = `__map.labels().filter(l => l[2] >= 0 && l[3] >= 0 && l[2] < innerWidth && l[3] < innerHeight).map(l => l[0] + '|' + l[1] + '|' + Math.round(10 * l[2]) / 10 + '|' + Math.round(10 * l[3]) / 10).sort()`;
  const rb = await warm.ev('__map.storeReadBench(200)');
  note(`  store read latency (page round trip, ${rb.reads} sequential reads of ${kB(rb.meanBytes)} on average): mean ${rb.meanMs.toFixed(2)} ms, ` +
    `p50 ${rb.p50.toFixed(2)}, p90 ${rb.p90.toFixed(2)}, max ${rb.max.toFixed(2)} ms`);
  // The label worker is on by default: verify no fallback and that the service worker
  // has cached its script and code before going offline.
  for (let i = 0; i < 100 && !(await warm.ev('__map.shellCached')); i++) await sleep(100);
  const warmLw = await warm.ev('__map.labelWorker()');
  if (warmLw && warmLw.fallback) fail(`${r.name} a: the label worker failed online: ${warmLw.fallback}`);
  note(`with the label worker online (default): ${warmLw ? warmLw.results : '?'} results, shell cached ${await warm.ev('__map.shellCached')}`);
  await warm.detach();
  if (!plan.checks.includes('b')) { await close(b); await stopServer(); return; }
  // b: the server stopped.
  await stopServer();
  for (const round of ['reload', 'browser restart']) {
    if (round === 'browser restart') {
      await close(b);
      b = await launch(profile);
    }
    const off = await load(b, q, { route: true });
    if (off.state !== 'ready') { fail(`${r.name} b (${round}): offline page not ready: ${off.state}`); await off.detach(); continue; }
    if (!off.settled) fail(`${r.name} b (${round}): offline page not settled`);
    const px = pixelDiff(await canvas(off), warmPixels);
    if (px.differ) fail(`${r.name} b (${round}): offline pixels differ from online: ${px.differ}`);
    if (!sameRoute(off.route, warm.route)) fail(`${r.name} b (${round}): offline route ${routeText(off.route)} != online ${routeText(warm.route)}`);
    const man = await off.ev('__map.manifests');
    const origins = Object.values(man).map((m) => m.origin);
    const err = await realErrors(off, true);
    if (err.length) fail(`${r.name} b (${round}): errors ${JSON.stringify(err).slice(0, 400)}`);
    const lw = await off.ev('__map.labelWorker()');
    const got = await off.ev(onScreen);
    if (!lw || lw.fallback || !(lw.results > 0)) fail(`${r.name} b (${round}): the label worker offline: fallback ${lw && lw.fallback}, ${lw && lw.results} results`);
    if (!got.length) fail(`${r.name} b (${round}): no label from the worker offline`);
    note(`offline (${round}): ready ${off.readyMs} ms, settled ${off.settleMs} ms, route ${off.routeMs} ms; manifests from ${origins.join(', ')}; ` +
      `pixels equal to online: ${px.differ === 0} (${px.differ} differ); same route: ${sameRoute(off.route, warm.route)} (${routeText(off.route)}); ` +
      `worker started in ${lw.readyMs?.toFixed(0)} ms, ${lw.results} results, ${lw.worker ? lw.worker.storeReads : '?'} label chunks from the store; shell cached ${await off.ev('__map.shellCached')}`);
    await off.detach();
    // Main-thread fallback (labelworker=0) offline: labels match the worker's.
    const ownOff = await load(b, q + '&labelworker=0', { route: true });
    if (ownOff.state !== 'ready') { fail(`${r.name} b (${round}): offline page with labelworker=0 not ready: ${ownOff.state}`); await ownOff.detach(); continue; }
    const own = await ownOff.ev(onScreen);
    const same = got.length === own.length && got.every((x, i) => x === own[i]);
    if (!ownOff.settled) fail(`${r.name} b (${round}): offline page with labelworker=0 not settled`);
    if (!same) fail(`${r.name} b (${round}): the worker's labels offline differ from labelworker=0: ${got.filter((x) => !own.includes(x)).slice(0, 3)} / ${own.filter((x) => !got.includes(x)).slice(0, 3)}`);
    const ownErr = await realErrors(ownOff, true);
    if (ownErr.length) fail(`${r.name} b (${round}): labelworker=0 page errors ${JSON.stringify(ownErr).slice(0, 400)}`);
    note(`  with labelworker=0 (${round}): ${own.length} labels on screen, identical to worker: ${same}`);
    await ownOff.detach();
  }
  await close(b);
  rmSync(profile, { recursive: true, force: true });
}

// b's control: without the service worker (sw=0), the same visit then a reload with the
// server stopped must fail, so that b passing is the service worker's doing, not the
// browser's HTTP cache.
async function swControl(r) {
  const profile = join(plan.work, 'profile-nosw');
  rmSync(profile, { recursive: true, force: true });
  await startServer();
  const b = await launch(profile);
  const q = query(r, '&sw=0');
  const p = await load(b, q, { route: true });
  const online = p.state;
  await p.detach();
  await stopServer();
  const off = await open(b, q, { timeout: 15000 });
  if (off.state === 'ready') fail('b control: with sw=0 the page still loads with the server stopped (HTTP cache?)');
  note(`control, no service worker (sw=0): online ${online}; reload with the server stopped: ${off.state === 'ready' ? 'loads (!)' : 'fails, as expected'}`);
  await off.detach();
  await close(b);
  rmSync(profile, { recursive: true, force: true });
}

// c: regenerated data.
async function regenerated() {
  const g = plan.regen;
  const profile = join(plan.work, 'profile-regen');
  rmSync(profile, { recursive: true, force: true });
  const use = (v) => {
    for (const f of ['regen.map', 'regen.mapidx', 'regen.chunks', 'regen.rcells', 'regen.rcellsidx', 'regen.rchunks']) {
      const link = join(plan.site, 'data', f);
      const tmp = link + '.new';
      try { unlinkSync(tmp); } catch {}
      if (!existsSync(join(g.dir, v, f))) { try { unlinkSync(link); } catch {} continue; } // no index file: no pages
      symlinkSync(join(g.dir, v, f), tmp);
      renameSync(tmp, link); // atomic switch, as a server deployment would
    }
  };
  const v1 = { map: manifestKeys(join(g.dir, 'v1', 'regen.map')), cells: manifestKeys(join(g.dir, 'v1', 'regen.rcells')) };
  const v2 = { map: manifestKeys(join(g.dir, 'v2', 'regen.map')), cells: manifestKeys(join(g.dir, 'v2', 'regen.rcells')) };
  const only1 = new Set(v1.map.keys.concat(v1.cells.keys).filter((k) => !v2.map.keys.includes(k) && !v2.cells.keys.includes(k)));
  const all1 = new Set(v1.map.keys.concat(v1.cells.keys)), all2 = new Set(v2.map.keys.concat(v2.cells.keys));
  report.push(`regenerated data (Monaco, map and cell pack in two versions): v1 ${v1.map.keys.length} + ${v1.cells.keys.length} chunks, ` +
    `v2 ${v2.map.keys.length} + ${v2.cells.keys.length}, ${only1.size} keys of v1 not in v2`);
  use('v1');
  await startServer();
  const b = await launch(profile);
  const r = { map: 'data/regen.map', routing: 'data/regen.rcells', view: g.view, route: g.route, profile: 'foot' };
  const p1 = await load(b, query(r), { route: true });
  if (p1.state !== 'ready') { fail(`c: v1 page: ${p1.state}`); await close(b); await stopServer(); return; }
  await p1.ev('__map.storeIdle()');
  const s1 = await p1.ev('__map.store(true)');
  const m1 = await p1.ev('__map.manifests');
  note(`v1: identities ${Object.values(m1).map((m) => m.identity.slice(0, 8)).join(', ')} (expected ${v1.map.identity.slice(0, 8)}, ${v1.cells.identity.slice(0, 8)}); ` +
    `${s1.entries} files stored, all of v1: ${s1.keys.every((k) => all1.has(k))}; route ${routeText(p1.route)}`);
  if (!s1.keys.every((k) => all1.has(k))) fail('c: v1 page stored keys outside v1');
  await p1.detach();
  // The switch, then a reload.
  use('v2');
  const p2 = await load(b, query(r), { route: true });
  await p2.ev('__map.storeIdle()');
  await sleep(1500); // the dataset registration and its removals
  await p2.ev('__map.storeIdle()');
  const s2 = await p2.ev('__map.store(true)');
  const m2 = await p2.ev('__map.manifests');
  const ids = Object.values(m2).map((m) => m.identity);
  if (!ids.includes(v2.map.identity) || !ids.includes(v2.cells.identity)) fail(`c: after the switch, identities ${ids} are not v2's`);
  const prev = Object.values(m2).map((m) => m.previous);
  const stale = s2.keys.filter((k) => only1.has(k));
  if (stale.length) fail(`c: ${stale.length} files of v1 only still stored after the switch`);
  if (!s2.keys.every((k) => all2.has(k))) fail('c: files outside v2 stored after the switch');
  if (s2.stale) fail(`c: ${s2.stale} chunks refused after a consistent switch`);
  const px2 = await canvas(p2);
  const ref = await load(b, query(r, '&store=0'), { route: true });
  const d = pixelDiff(px2, await canvas(ref));
  if (d.differ) fail(`c: v2 with the store differs from v2 without it: ${d.differ} pixels`);
  if (!sameRoute(p2.route, ref.route)) fail(`c: v2 route ${routeText(p2.route)} != without the store ${routeText(ref.route)}`);
  if (g.native) {
    const dd = differences(p2.route, native(g.native, [p2.route])[0]);
    if (dd.length) fail(`c: v2 route differs from native: ${dd.join(', ')}`);
  }
  note(`after the switch: identities v2 (previous: ${prev.map((x) => (x || '-').slice(0, 8)).join(', ')}); ${s2.entries} files, none of v1 only: ${stale.length === 0}, ` +
    `all of v2: ${s2.keys.every((k) => all2.has(k))}; pixels = v2 without the store: ${d.differ === 0}; route = without the store: ${sameRoute(p2.route, ref.route)}, ` +
    `= native: ${g.native ? 'checked' : 'not checked'}; chunks refused: ${s2.stale}`);
  await ref.detach();
  await p2.detach();
  // Mid-session: a page holding v1's manifest when the server switches to v2.
  use('v1');
  const p3 = await load(b, query({ ...r, view: g.midView, route: null }), {});
  await p3.ev('__map.storeIdle()');
  use('v2');
  for (const v of g.panTo) {
    await p3.ev(`__map.setView(${v.join(',')})`);
    await p3.ev('__map.settled(5000)');
  }
  await sleep(500);
  await p3.ev('__map.storeIdle()');
  const staleMap = (await p3.ev('__map.store()')).stale;
  // A route on that page (strict mode) needs cells not fetched yet: their bytes are v2's,
  // the page's manifest v1's, so they are refused too (never loaded in the runtime).
  const f3 = await p3.ev(`(() => { const a = __map.project(${g.midRoute[0].join(',')}), b = __map.project(${g.midRoute[1].join(',')}); return [__map.screenToFrame(a[0], a[1]), __map.screenToFrame(b[0], b[1])]; })()`);
  await p3.ev(`__map.clearRouteLog(); __map.setRoute(${f3[0].join(',')}, ${f3[1].join(',')}) || 0`);
  await routeDone(p3, 1, 20000);
  await sleep(500);
  const r3 = (await routeLog(p3)).slice(-1)[0];
  await p3.ev('__map.storeIdle()');
  const s3 = await p3.ev('__map.store(true)');
  const st3 = s3; // the worker counts the refusals (every fetch goes through it)
  const staleCells = s3.stale - staleMap;
  if (!(staleCells > 0)) fail(`c: mid-session route: no routing chunk refused (the test did not exercise it)`);
  // Whatever route comes out (none, or one within the cells loaded before the switch),
  // it is the native graph's or none: compare with native when there is one.
  let r3text = 'none';
  if (r3 && r3[7] === 0 && g.native) {
    const d = differences(r3, native(g.native, [r3])[0]);
    r3text = `${routeText(r3)}, = native: ${d.length === 0}`;
  } else if (r3) r3text = routeText(r3);
  const bad = s3.keys.filter((k) => !all1.has(k) && !all2.has(k));
  if (!(st3.stale > 0)) fail(`c: mid-session switch: no chunk refused (stale ${st3.stale}); the test did not exercise it`);
  if (bad.length) fail(`c: ${bad.length} stored files are in neither version`);
  const err3 = (await realErrors(p3, false)).filter((e) => !/differ from the manifest|differs from the manifest|was rebuilt|routing: fetching routing data/.test(e));
  if (err3.length) fail(`c: mid-session errors ${JSON.stringify(err3).slice(0, 300)}`);
  note(`mid-session switch (page on v1, server on v2, then panning): ${st3.stale} chunks refused (bytes not those of the page's manifest), never drawn nor stored; ` +
    `stored files all of v1 or v2: ${bad.length === 0}; then a route needing new cells: ${staleCells} routing chunks refused, route ${r3text}`);
  await p3.detach();
  // Everything stored still hashes to its key.
  use('v2');
  const p4 = await load(b, query(r, '&storeverify=1'), { route: true });
  const s4 = await p4.ev('__map.store()');
  if (s4.corrupt) fail(`c: ${s4.corrupt} stored files do not hash to their key`);
  note(`reload on v2, every read hashed (storeverify=1): ${s4.hits} reads, ${s4.corrupt} damaged; route ${routeText(p4.route)}`);
  await p4.detach();
  await close(b);
  await stopServer();
  rmSync(profile, { recursive: true, force: true });
}

// e: a map updated on the server while a region of the version before is downloaded.
// The two ways to publish: use(version) switches the server, path(version) is the manifest.
const partOf = (f) => Number(/\.(\d{3})\.patches$/.exec(f)?.[1] ?? 0);
function publisher(kind) {
  const g = plan.regen;
  const dated = kind === 'dated';
  const data = (f) => join(plan.site, 'data', f);
  const link = (target, f) => {
    try { unlinkSync(data(f) + '.new'); } catch {}
    symlinkSync(target, data(f) + '.new');
    renameSync(data(f) + '.new', data(f));
  };
  for (const f of ['regen.map', 'regen.mapidx', 'regen.chunks', 'regen.rcellsidx']) try { unlinkSync(data(f)); } catch {}
  if (dated) for (const v of ['v1', 'v2', 'v3', 'v4']) for (const x of ['chunks', 'mapidx']) link(join(g.dated, `regen-${v}.${x}`), `regen-${v}.${x}`);
  // The patches between the versions: from their files, unlinked, or files of our own (idx,
  // set and chain make them of the content, whether it is the routing's, which part it is and
  // its name; null: none); parts: those cut into several files.
  const patches = (on, { idx, set, chain, parts } = {}) => {
    const all = (dir) => readdirSync(dir).filter((f) => /\.(patchchain|patchidx|patches)$/.test(f));
    for (const f of all(join(plan.site, 'data'))) if (/^regen/.test(f)) unlinkSync(data(f));
    const dir = parts ? join(g.dated, 'parts') : g.dated;
    for (const f of on ? all(dir) : []) {
      const own = f.endsWith('.patchchain') ? chain : f.endsWith('.patchidx') ? idx : set;
      if (own === null) continue;
      const file = join(dir, f), routing = !/^regen-/.test(f), part = partOf(f);
      const content = own ? own(readFileSync(file), routing, part, f) : undefined;
      if (content === null) continue;
      if (content) writeFileSync(data(f), content);
      else link(file, f);
    }
  };
  if (dated) patches(false);
  const path = (v) => (dated ? join(g.dated, `regen-${v}.map`) : join(g.dir, v, 'regen.map'));
  const cells = (v, f) => join(g.dir, v === 'v3' ? 'v1' : v, f);
  const use = (v) => {
    for (const f of ['regen.rcells', 'regen.rchunks']) link(cells(v, f), f);
    if (!dated) for (const f of ['regen.mapidx', 'regen.chunks']) link(join(g.dir, v, f), f);
    link(path(v), 'regen.map');
  };
  const of = (v) => ({ map: manifestKeys(path(v)), cells: manifestKeys(cells(v, 'regen.rcells')) });
  return { use, path, of, patches, link, id: (v) => manifestKeys(path(v)).identity };
}
const regenRoute = () => ({ map: 'data/regen.map', routing: 'data/regen.rcells', route: plan.regen.route, profile: 'foot' });
// Three views of the region, the last two not opened on v2 by the checks before the update.
const regionViews = () => [plan.regen.view, plan.regen.midView, [7.4320, 43.7395, 17]];
const mapIdentity = (p) => p.ev("Object.entries(__map.manifests).find(([u]) => u.endsWith('.map'))[1].identity");

// The views and the route: the pixels of each, whether all of it was there.
async function look(b, what, name, { offline = false, extra = '', id, n = 3, wait } = {}) {
  const out = [];
  for (const v of regionViews().slice(0, n)) {
    const open = () => load(b, query({ ...regenRoute(), view: v }, extra), { route: true, wait });
    const at = `${what} ${name}, view ${v}`;
    let p = await open(), pixels = null;
    // On a busy machine the page may give the label worker up and place the labels itself, not
    // to the pixel as the worker does: such a view is loaded again.
    for (let again = 0; p.state === 'ready'; again++) {
      pixels = await canvas(p);
      if (again === 2 || !(await realErrors(p, offline)).some((e) => /label worker: no answer for/.test(e))) break;
      note(`${at}: the label worker gave no answer in time, loaded again`);
      await p.detach();
      p = await open();
    }
    if (p.state !== 'ready') { fail(`${at}: ${p.state}`); await p.detach(); out.push({}); continue; }
    const st = await p.ev('__map.stats()');
    if (!p.settled || !st.complete) fail(`${at}: settled ${p.settled}, complete ${st.complete}`);
    if (!p.route || p.route[7] !== 0) fail(`${at}: no route (${routeText(p.route)})`);
    const err = await realErrors(p, offline);
    if (err.length) fail(`${at}: errors ${JSON.stringify(err).slice(0, 300)}`);
    const used = await mapIdentity(p);
    if (id && used !== id) fail(`${at}: map ${used.slice(0, 8)}, not ${id.slice(0, 8)}`);
    out.push({ pixels, route: p.route, complete: p.settled && st.complete });
    if (!/store=0/.test(extra)) await p.ev('__map.storeIdle()');
    await p.detach();
  }
  return out;
}
let dumped = 0;
function sameLook(what, name, a, b) {
  const diffs = a.map((x, i) => pixelDiff(x.pixels, b[i].pixels)), px = diffs.map((d) => d.differ);
  const routes = a.map((x, i) => !!sameRoute(x.route, b[i].route));
  // OFFLINE_DUMP=DIR: the two pictures of each view that differs, as raw RGBA.
  if (process.env.OFFLINE_DUMP) diffs.forEach((d, i) => {
    if (!d.differ || !a[i].pixels || !b[i].pixels) return;
    const f = join(process.env.OFFLINE_DUMP, `${process.pid}-${dumped++}-view${i}`);
    writeFileSync(`${f}-a.rgba`, Buffer.from(a[i].pixels.rgba, 'base64'));
    writeFileSync(`${f}-b.rgba`, Buffer.from(b[i].pixels.rgba, 'base64'));
  });
  if (px.some((d) => d)) fail(`${what} ${name}: pixels differ: ${px} (by at most ${diffs.map((d) => d.most ?? '?')} of 255)`);
  if (!routes.every((x) => x)) fail(`${what} ${name}: routes differ: ${a.map((x) => routeText(x.route))} / ${b.map((x) => routeText(x.route))}`);
  note(`${name}: ${px.filter((d) => d === 0).length} of ${px.length} views with the same pixels, ${routes.filter((x) => x).length} with the same route`);
}
// The user touches the page as soon as it starts (a key which does nothing).
const TOUCHED = `{ const t = setInterval(() => { dispatchEvent(new KeyboardEvent('keydown', { key: 'Shift' })); if (window.__map?.ready) clearInterval(t); }, 10); }`;
// Waits for an expression of a page that may be opened again meanwhile.
async function becomes(p, expr, timeout = 60000) {
  const t0 = Date.now();
  while (Date.now() - t0 < timeout) {
    if (await p.ev(expr, 10000).catch(() => false)) return true;
    await sleep(100);
  }
  return false;
}
// A region of v1 downloaded, and its look offline.
async function regionOfV1(b, what, pub) {
  pub.use('v1');
  await startServer();
  const p = await load(b, query({ ...regenRoute(), view: plan.regen.regionView }), { route: true });
  if (p.state !== 'ready') throw new Error(`${what}: v1 page: ${p.state}`);
  const dl = await p.ev("__map.downloadRegion('Monaco')");
  if (!dl.ok) fail(`${what}: download: ${dl.error}`);
  await p.ev('__map.storeIdle()');
  await shellCached(p);
  await p.detach();
  // A second visit, as in b: after the first one alone, the label worker's code is
  // sometimes missing from the service worker's cache.
  const again = await load(b, query({ ...regenRoute(), view: plan.regen.view }), { route: true });
  await shellCached(again);
  await again.detach();
  await stopServer();
  return look(b, what, 'v1 offline before the update', { offline: true, id: pub.id('v1') });
}

async function updated(kind) {
  const g = plan.regen;
  const dated = kind === 'dated';
  const what = dated ? 'e (i)' : 'e (ii)';
  report.push(`map updated with a region downloaded, ${dated ? '(i) data files under their own names' : '(ii) files replaced in place'}:`);
  const pub = publisher(kind);
  const { use } = pub;
  const id = { v1: pub.id('v1'), v2: pub.id('v2') };
  const profile = join(plan.work, `profile-update-${kind}`);
  rmSync(profile, { recursive: true, force: true });
  let b = await launch(profile);
  const before = await regionOfV1(b, what, pub);
  const plain = { ...regenRoute(), route: null };
  const last = regionViews()[2];

  // Online on v2, one view only: the rest of the region is not seen on v2.
  use('v2');
  await startServer();
  const ref2 = await look(b, what, 'v2 without the store', { extra: '&store=0' });
  const online = await look(b, what, 'online after the update', { id: id.v2, n: 1 });
  sameLook(what, 'online after the update = v2 without the store', online, ref2.slice(0, 1));
  // What the region needs is neither evicted nor cleared with the cache.
  const p0 = await load(b, query({ ...plain, view: g.view }));
  await sleep(500);
  await p0.ev('__map.storeCap(0.001)');
  await p0.ev("document.getElementById('btn-clear-cache').disabled = false; document.getElementById('btn-clear-cache').click()");
  await sleep(500);
  await p0.ev('__map.storeIdle()');
  const s0 = await p0.ev('__map.store()');
  if (s0.bytes !== s0.pinnedBytes) fail(`${what}: ${s0.bytes - s0.pinnedBytes} bytes left of the cache`);
  await p0.detach();
  await close(b);
  await stopServer();
  b = await launch(profile);
  sameLook(what, 'offline after the update, the cache cleared = v1 before it', await look(b, what, 'offline after the update', { offline: true, id: id.v1 }), before);

  // The network too slow, then the notice.
  // (Only the map's manifest: the store's own code comes from the server too.)
  await startServer(4000, '.map');
  const ps = await load(b, query({ ...plain, view: g.view }), { wait: 50, before: TOUCHED });
  if ((await mapIdentity(ps)) !== id.v1) fail(`${what}: slow network: not on the region's version`);
  const told = await becomes(ps, "!!document.querySelector('#notice .notice-reload')", 10000);
  if (!told) fail(`${what}: slow network: no notice of the newer version`);
  else {
    await ps.ev("document.querySelector('#notice .notice-reload').click()");
    if (!(await becomes(ps, `window.__map?.ready && Object.values(__map.manifests).some((m) => m.identity === '${id.v2}')`))) fail(`${what}: slow network: not on v2 after the notice's reload`);
  }
  note(`network slower than manifestwait: v1's region, notice ${told}, then v2`);
  await ps.detach();
  await stopServer();

  // The connection lost on v2, then a pan within the region.
  for (const route of [false, true]) {
    const name = `connection lost on v2${route ? ', with a route' : ''}`;
    if (!server) await startServer();
    const p = await load(b, query({ ...(route ? regenRoute() : plain), view: g.view }), { route });
    if (p.state !== 'ready') { fail(`${what} ${name}: ${p.state}`); await p.detach(); continue; }
    if ((await mapIdentity(p)) !== id.v2) fail(`${what} ${name}: the page is not on v2`);
    await shellCached(p);
    await p.ev('__map.storeIdle()');
    await stopServer();
    await p.ev('window.__before = true');
    await p.ev(`__map.setView(${last.join(',')})`);
    const camera = await p.ev('JSON.stringify([__map.unproject(0, 0), __map.unproject(800, 600)])');
    if (route) {
      const offered = await becomes(p, "!!document.querySelector('#notice .notice-reload')", 20000);
      if (!offered || !(await p.ev('!!window.__before'))) fail(`${what} ${name}: ${offered ? 'opened again by itself' : 'no notice'}`);
      if (offered) await p.ev("document.querySelector('#notice .notice-reload').click()");
    }
    const again = await becomes(p, 'window.__map?.ready && !window.__before');
    if (!again) { fail(`${what} ${name}: not opened again`); await p.detach(); continue; }
    const settled = await p.ev('__map.settled(60000)');
    const st = await p.ev('__map.stats()');
    if ((await mapIdentity(p)) !== id.v1) fail(`${what} ${name}: not on the region's version`);
    if (!settled || !st.complete) fail(`${what} ${name}: settled ${settled}, complete ${st.complete}`);
    const [c0, c1] = [JSON.parse(camera), await p.ev('[__map.unproject(0, 0), __map.unproject(800, 600)]')];
    const moved = Math.max(...c0.flat().map((x, i) => Math.abs(x - c1.flat()[i])));
    if (moved > 1e-6) fail(`${what} ${name}: the camera moved by ${moved} degrees`);
    let kept = '';
    if (route) {
      await routeDone(p);
      const e = (await routeLog(p)).slice(-1)[0];
      // The points went through degrees: the route, not the query.
      const same = e && ['route', 'points', 'arcs'].every((n) => e[5 + FIELDS.indexOf(n)] === before[2].route[5 + FIELDS.indexOf(n)]);
      if (!same) fail(`${what} ${name}: route ${routeText(e)} != ${routeText(before[2].route)}`);
      kept = `; route kept: ${same}`;
    }
    await sleep(2500);
    if (await p.ev("!!window.__before || !!document.querySelector('#notice')")) fail(`${what} ${name}: a notice or another reload after it`);
    note(`${name}: ${route ? 'offered, then ' : ''}opened again on v1, complete ${st.complete}, camera within ${moved.toExponential(1)} degrees${kept}`);
    await p.detach();
  }

  // The update, the browser killed on the way.
  await startServer(200);
  let p = await load(b, query({ ...plain, view: g.view }, '&rangemax=8192'));
  const size1 = await p.ev('__map.regionUpdate()');
  const puts = (await p.ev('__map.store()')).putBytes;
  if (!(size1 > 0)) fail(`${what}: no update offered (${size1})`);
  p.ev('__map.updateRegions()').catch(() => {});
  let got = 0;
  for (let i = 0; i < 200 && got < size1 / 4; i++) { await sleep(20); got = (await p.ev('__map.store()')).putBytes - puts; }
  await p.ev('__map.storeIdle()');
  b.proc.kill('SIGKILL');
  browsers.delete(b);
  await sleep(500);
  await stopServer();
  if (!(got > 0 && got < size1)) fail(`${what}: update not interrupted on the way (${got} of ${size1} bytes)`);
  b = await launch(profile);
  sameLook(what, 'offline, the update interrupted = v1', await look(b, what, 'offline, the update interrupted', { offline: true, id: id.v1 }), before);
  await startServer();
  p = await load(b, query({ ...plain, view: g.view }, '&rangemax=8192'));
  const size2 = await p.ev('__map.regionUpdate()');
  // The button, as a user.
  await p.ev("document.getElementById('btn-offline').click()");
  if (!(await becomes(p, "!!document.getElementById('btn-update-regions')", 20000))) fail(`${what}: no Update button`);
  const old = dated ? await load(b, query({ ...plain, view: g.view })) : null; // another tab, opened before the update
  const k1 = new Set((await p.ev('__map.store(true)')).keys);
  const mark = logLines().length;
  await p.ev("document.getElementById('btn-update-regions').click()");
  if (!(await becomes(p, `__map.regions().then((l) => l.length === 1 && l[0].version === '${id.v2}')`))) fail(`${what}: the region is not of v2 after the update`);
  const ranges = requestsSince(mark).filter((x) => x.range);
  const fetched = ranges.reduce((a, x) => a + x.bytes, 0);
  // What was stored may lie in the short gaps (rangemax / 4) that requests span.
  if (size2 > size1 - got + 2048 * ranges.length || size2 >= size1) fail(`${what}: ${size2} bytes to fetch after the interruption, ${size1} before, ${got} stored`);
  if (fetched !== size2) fail(`${what}: ${fetched} bytes fetched, ${size2} announced`);
  note(`update: ${kB(size1)} to fetch, killed with ${kB(got)} stored; then ${kB(size2)} to fetch, ${kB(fetched)} fetched (${k1.size} files were there)`);
  if (!(await becomes(p, "!document.getElementById('btn-update-regions')", 10000))) fail(`${what}: the update still offered after it`);
  await p.ev('__map.storeIdle()');
  await p.detach();
  if (old) {
    // It writes the index as it knew it: the region is whole all the same, in v1 or v2.
    await old.ev('__map.storeIdle()');
    await old.detach();
    await close(b);
    await stopServer();
    b = await launch(profile);
    const q = await load(b, query({ ...plain, view: g.view }));
    const now = await mapIdentity(q);
    await q.detach();
    const v = now === id.v2 ? 'v2' : 'v1';
    sameLook(what, `offline, another tab having written last = ${v}`, await look(b, what, 'offline, another tab having written last', { offline: true, id: id[v] }), v === 'v2' ? ref2 : before);
    await startServer();
    p = await load(b, query({ ...plain, view: g.view }));
    if ((await p.ev('__map.regionUpdate()')) !== null) {
      const res = await p.ev('__map.updateRegions()');
      if (typeof res !== 'number') fail(`${what}: update again: ${res}`);
    }
    await p.ev('__map.storeIdle()');
    await p.detach();
  }
  await close(b);
  await stopServer();
  b = await launch(profile);
  sameLook(what, 'offline, updated = v2 without the store', await look(b, what, 'offline, updated', { offline: true, id: id.v2 }), ref2);
  p = await load(b, query({ ...plain, view: g.view }));
  await becomes(p, '__map.store().then((s) => s.retired === 0)', 40000);
  await p.ev('__map.storeIdle()');
  const all2 = new Set(pub.of('v2').map.keys.concat(pub.of('v2').cells.keys));
  const left = (await p.ev('__map.store(true)')).keys.filter((k) => !all2.has(k));
  const files = await p.ev(`(async () => { const d = await (await (await navigator.storage.getDirectory()).getDirectoryHandle('osm-ng-store')).getDirectoryHandle('d'); const l = []; for await (const [n] of d.entries()) l.push(n); return l; })()`);
  if (left.length) fail(`${what}: ${left.length} files of v1 only left after the update`);
  if (files.some((f) => f.endsWith(id.v1))) fail(`${what}: v1's manifest left after the update: ${files}`);
  note(`after the update: files of v1 only left: ${left.length}; manifests: ${files.map((f) => f.slice(0, 5) + f.slice(33, 42)).join(' ')}`);
  await p.detach();

  // A third version (v1's content under another name) once the second (v1 again) was seen.
  if (dated) {
    for (const v of ['v1', 'v3']) {
      use(v);
      await startServer();
      p = await load(b, query({ ...plain, view: g.midView }));
      if ((await mapIdentity(p)) !== pub.id(v)) fail(`${what}: third version: not on ${v}`);
      await p.ev('__map.storeIdle()');
      if (v === 'v3') {
        await p.ev('__map.regionUpdate()');
        const res = await p.ev('__map.updateRegions()');
        if (typeof res !== 'number') fail(`${what}: update to a third version: ${res}`);
        await p.ev('__map.storeIdle()');
      }
      await p.detach();
      await stopServer();
      if (v === 'v1') sameLook(what, 'offline, another version seen = v2 still', await look(b, what, 'offline, another version seen', { offline: true, id: id.v2 }), ref2);
    }
    sameLook(what, 'offline, updated to the third version', await look(b, what, 'offline, updated to the third version', { offline: true, id: pub.id('v3') }), before);
  }
  await close(b);
  await stopServer();
  rmSync(profile, { recursive: true, force: true });
}

// j: the start of a visit without manifestwait, as a user's: on the stored version at once,
// then on the newest once the server has given it, by itself or with a notice.
const COUNT = `try { sessionStorage.setItem('loads', Number(sessionStorage.getItem('loads')) + 1); } catch {}
  { const t = setInterval(() => { if (window.__map?.ready) { window.__readyAt = performance.now(); clearInterval(t); } }, 5); }`;
async function startup() {
  const g = plan.regen, pub = publisher('dated'), id = (v) => pub.id(v), cells = (v) => pub.of(v).cells.identity;
  report.push('start on the stored version, then the newest:');
  const q = (extra = '') => `map=data/regen.map&view=${g.view.join(',')}&pois=0${extra}`;
  const quiet = 4000; // longer than the background check, 1.5 s after the start
  const NOTICE = "!!document.querySelector('#notice .notice-reload')";
  const ROUTED = '!!window.__map?.routingInfo';
  // What the page is on, and how often it was opened.
  const state = (p) => p.ev(`(() => { const of = (x) => { const e = Object.entries(__map.manifests).find(([u]) => u.endsWith(x)); return e ? e[1] : {}; };
    return { map: of('.map').identity, from: of('.map').origin, cells: of('.rcells').identity ?? null, loads: Number(sessionStorage.getItem('loads')), notice: ${NOTICE}, at: __map.unproject(0, 0), readyAt: Math.round(window.__readyAt) }; })()`);
  // Expects a page to be and stay so, all drawn.
  const expect = async (p, what, { map, routing = map, loads = 1, notice = false, from, offline = false }) => {
    if (p.state !== 'ready') { fail(`j ${what}: ${p.state}`); return {}; }
    if (loads > 1 && !(await becomes(p, `window.__map?.ready && Number(sessionStorage.getItem('loads')) === ${loads}`, 30000))) fail(`j ${what}: not opened again`);
    if (notice && !(await becomes(p, NOTICE, 30000))) fail(`j ${what}: no notice`);
    if (routing && !(await becomes(p, ROUTED, 20000))) fail(`j ${what}: no routing`);
    await p.ev('__map.settled(60000)');
    await sleep(quiet);
    const s = await state(p), st = await p.ev('__map.stats()');
    if (s.map !== id(map)) fail(`j ${what}: on ${s.map?.slice(0, 8)}, not ${map}`);
    if (s.cells !== (routing ? cells(routing) : null)) fail(`j ${what}: routing ${s.cells?.slice(0, 8)}, not ${routing}`);
    if (s.loads !== loads) fail(`j ${what}: opened ${s.loads} times, not ${loads}`);
    if (s.notice !== notice) fail(`j ${what}: notice ${s.notice}`);
    if (from && s.from !== from) fail(`j ${what}: manifest from the ${s.from}`);
    if (!st.complete) fail(`j ${what}: not complete`);
    const err = (await realErrors(p, offline)).filter((e) => routing || !/regen\.(rcells|routing)/.test(e));
    if (err.length) fail(`j ${what}: errors ${JSON.stringify(err).slice(0, 300)}`);
    note(`${what}: map ${map}, from the ${s.from}, routing ${routing}, opened ${s.loads} time(s), notice ${s.notice}, ready in ${s.readyAt} ms`);
    return s;
  };
  const visit = async (b, what, want, { extra = '', before = '', then } = {}) => {
    const p = await open(b, q(extra), { wait: null, before: COUNT + before });
    const s = await expect(p, what, want);
    s.pixels = await canvas(p);
    if (then) await then(p);
    await p.ev('__map.storeIdle()');
    if (!want.offline) await shellCached(p);
    await p.detach();
    return s;
  };
  const same = (what, a, b) => { const d = pixelDiff(a.pixels, b.pixels).differ; if (d) fail(`j ${what}: ${d} pixels differ`); };
  const click = (p) => p.ev("document.querySelector('#notice .notice-reload').click()");
  let profile = join(plan.work, 'profile-startup');
  rmSync(profile, { recursive: true, force: true });
  let b = await launch(profile);
  pub.use('v1');
  await startServer();
  const first = await visit(b, 'first visit', { map: 'v1', from: 'network' });
  const warm = await visit(b, 'second visit, nothing new', { map: 'v1', from: 'store' });
  same('second visit', first, warm);
  // Newer, the user busy: a notice, and the version kept aside is not used without the server.
  pub.use('v2');
  await visit(b, 'newer version, page touched', { map: 'v1', from: 'store', notice: true }, { before: TOUCHED });
  await stopServer();
  same('server unreachable', first, await visit(b, 'newer version seen, then server unreachable', { map: 'v1', from: 'store', offline: true }));
  // By itself, once; the page opened again does not wait for the server.
  await startServer(6000, '.map');
  const auto = await visit(b, 'newer version, page not touched, slow server', { map: 'v2', from: 'store', loads: 2 });
  if (!(auto.readyAt < 5000)) fail(`j: opened again in ${auto.readyAt} ms: it waited for the server`);
  if (Math.max(...auto.at.map((x, i) => Math.abs(x - first.at[i]))) > 1e-6) fail(`j: the view moved: ${first.at} / ${auto.at}`);
  await startServer();
  same('after the switch', auto, await visit(b, 'visit after it', { map: 'v2', from: 'store' }));
  // The notice, the server lost before its button: the stored version again.
  pub.use('v4');
  let p = await open(b, q(), { wait: null, before: COUNT + TOUCHED });
  await expect(p, 'newer version again, page touched', { map: 'v2', notice: true });
  await shellCached(p);
  await stopServer();
  await click(p);
  await expect(p, 'its button, the server unreachable', { map: 'v2', loads: 2, offline: true });
  await p.detach();
  // A downloaded region of v2: by itself once, then the notice at each visit.
  pub.use('v2');
  await startServer();
  await visit(b, 'region downloaded', { map: 'v2' }, { then: async (p) => {
    const dl = await p.ev("__map.downloadRegion('Monaco')");
    if (!dl.ok) fail(`j: download: ${dl.error}`);
  } });
  pub.use('v4');
  await visit(b, 'region held, newer version', { map: 'v4', from: 'store', loads: 2 });
  await visit(b, 'region held, the visit after', { map: 'v2', from: 'store', notice: true });
  p = await open(b, q(), { wait: null, before: COUNT });
  await expect(p, 'region held, and the one after', { map: 'v2', notice: true });
  await click(p);
  await expect(p, 'region held, the button', { map: 'v4', loads: 2 });
  await p.detach();
  await stopServer();
  await visit(b, 'region held, server unreachable', { map: 'v2', from: 'store', offline: true });
  await close(b);
  rmSync(profile, { recursive: true, force: true });

  // A region downloaded without the routing, then the routing of its version or none.
  profile = join(plan.work, 'profile-startup-unrouted');
  b = await launch(profile);
  pub.use('v1');
  await startServer();
  await visit(b, 'region downloaded without routing', { map: 'v1', routing: null }, { extra: '&routing=0', then: async (p) => {
    const dl = await p.ev("__map.downloadRegion('Monaco')");
    if (!dl.ok) fail(`j: download without routing: ${dl.error}`);
  } });
  pub.use('v2');
  await visit(b, 'region without routing, another version on the server', { map: 'v1', routing: null, notice: true }, { before: TOUCHED });
  pub.use('v1');
  await visit(b, 'region without routing, its version on the server', { map: 'v1' });
  pub.use('v2');
  await visit(b, 'then another version on the server', { map: 'v1', notice: true }, { before: TOUCHED });
  await close(b);
  await stopServer();
  rmSync(profile, { recursive: true, force: true });
}

// Cell packs that name their data (cch cell-split --name), as web/deploy_map.py publishes them,
// after one that does not: v1 without a name, v2 with one, v4 with one and in parts, the last
// two with an index. The files of all the versions stay; only the manifests are replaced.
async function namedRouting() {
  const what = 'e (named)';
  const g = plan.regen;
  report.push('cell packs that name their data, published over one that does not:');
  const pub = publisher('dated');
  const manifest = (v) => (v === 'v1' ? join(g.dir, 'v1', 'regen.rcells') : join(g.named, `regen-${v}.rcells`));
  const publish = (v) => {
    pub.use(v);
    pub.link(join(g.dir, 'v1', 'regen.rchunks'), 'regen.rchunks');
    pub.link(manifest(v), 'regen.rcells');
  };
  pub.patches(true);
  const files = readdirSync(g.named).filter((f) => !f.endsWith('.rcells'));
  for (const f of files) pub.link(join(g.named, f), f);
  if (!files.includes('regen-v4.001.rchunks') || !files.includes('regen-v4.rcellsidx')) fail(`${what}: not in parts, or without an index: ${files}`);
  const ofRouting = (rs) => rs.filter((x) => /\.(rchunks|rcellsidx)$/.test(x.path));
  const packIdentity = (p) => p.ev("Object.entries(__map.manifests).find(([u]) => u.endsWith('.rcells'))[1].identity");
  const profile = join(plan.work, 'profile-named'), copy = join(plan.work, 'profile-named-copy');
  for (const d of [profile, copy]) rmSync(d, { recursive: true, force: true });

  // A page open on a version goes on routing once the next one is published.
  let b = await launch(profile);
  await startServer();
  for (const [v, next, its] of [['v1', 'v2', /\/regen\.rchunks$/], ['v2', 'v4', /\/regen-v2\.(rchunks|rcellsidx)$/], ['v4', 'v1', /\/regen-v4\.(001\.|002\.|003\.)?(rchunks|rcellsidx)$/]]) {
    publish(v);
    const p = await load(b, query({ ...regenRoute(), route: null, view: g.view }, '&store=0'));
    if (p.state !== 'ready') { fail(`${what}: ${v}: ${p.state}`); await p.detach(); continue; }
    publish(next);
    const mark = logLines().length;
    const f = await p.ev(`(() => { const a = __map.project(${g.midRoute[0].join(',')}), b = __map.project(${g.midRoute[1].join(',')}); return [__map.screenToFrame(a[0], a[1]), __map.screenToFrame(b[0], b[1])]; })()`);
    await p.ev(`__map.clearRouteLog(); __map.setRoute(${f[0].join(',')}, ${f[1].join(',')}) || 0`);
    await routeDone(p, 1, 30000);
    const r = (await routeLog(p)).slice(-1)[0];
    const wrong = !r || r[7] !== 0 ? ['no route'] : g.native ? differences(r, native(g.native, [r])[0]) : ['no native pack'];
    if (wrong.length) fail(`${what}: a page of ${v}, ${next} published: ${wrong.join(', ')}`);
    const got = ofRouting(requestsSince(mark)), paths = new Set(got.map((x) => x.path));
    const others = got.filter((x) => !its.test(x.path) || x.status !== 206);
    if (!got.length || others.length) fail(`${what}: a page of ${v}: ${got.length} requests, of which wrong ${JSON.stringify(others).slice(0, 600)}`);
    if (v !== 'v1' && ![...paths].some((x) => x.endsWith('idx'))) fail(`${what}: a page of ${v}: no index read`);
    if (v === 'v4' && ![...paths].some((x) => /\.00\d\.rchunks$/.test(x))) fail(`${what}: a page of ${v}: one part only`);
    const err = await realErrors(p, false);
    if (err.length) fail(`${what}: a page of ${v}: errors ${JSON.stringify(err).slice(0, 300)}`);
    note(`a page open on ${v} when ${next} is published: route ${routeText(r)}, = native: ${!wrong.length}, from ${[...paths].map((x) => x.split('/').pop()).join(', ')}`);
    await p.detach();
  }
  await stopServer();

  // A region of the version without a name, updated.
  const before = await regionOfV1(b, what, { use: publish, id: pub.id });
  const ref = {};
  await startServer();
  for (const v of ['v2', 'v4']) {
    publish(v);
    ref[v] = await look(b, what, `${v} without the store`, { extra: '&store=0' });
  }
  await stopServer();
  await close(b);
  cpSync(profile, copy, { recursive: true });
  const update = async (dir, v, old) => {
    b = await launch(dir);
    publish(v);
    sameLook(what, `${v} published: offline = ${old.name}`, await look(b, what, `offline, ${v} published`, { offline: true, id: old.id, n: 1 }), old.look.slice(0, 1));
    await startServer();
    const p = await load(b, query({ ...regenRoute(), route: null, view: g.view }));
    const size = await p.ev('__map.regionUpdate()');
    const mark = logLines().length;
    const res = await p.ev('__map.updateRegions()');
    if (typeof res !== 'number') fail(`${what}: update to ${v}: ${res}`);
    await p.ev('__map.storeIdle()');
    const got = requestsSince(mark).filter((x) => x.range), id = manifestKeys(manifest(v)).identity;
    const patches = got.filter((x) => x.path.includes(`/regen-${v}.${id}.`) && x.path.endsWith('.patches'));
    if (sum(got) !== size || got.some((x) => x.status !== 206)) fail(`${what}: update to ${v}: ${sum(got)} bytes fetched, ${size} announced`);
    if (!patches.length) fail(`${what}: update to ${v}: no patch of the routing`);
    const err = await realErrors(p, false);
    if (err.length) fail(`${what}: update to ${v}: errors ${JSON.stringify(err).slice(0, 300)}`);
    await p.detach();
    await stopServer();
    const seen = await look(b, what, `updated to ${v}`, { offline: true, id: pub.id(v) });
    sameLook(what, `updated from ${old.name} to ${v}: offline = ${v} without the store`, seen, ref[v]);
    const q = await load(b, query({ ...regenRoute(), view: g.view }));
    if ((await packIdentity(q)) !== id) fail(`${what}: updated to ${v}: another cell pack offline`);
    await q.detach();
    await close(b);
    note(`update from ${old.name} to ${v}: ${kB(size)}, patches of the routing ${kB(sum(patches))} in ${patches.length} requests, whole routing chunks ${kB(sum(ofRouting(got)))}`);
  };
  await update(profile, 'v2', { name: 'v1', id: pub.id('v1'), look: before });
  await update(profile, 'v4', { name: 'v2', id: pub.id('v2'), look: ref.v2 });
  await update(copy, 'v4', { name: 'v1', id: pub.id('v1'), look: before });
  pub.patches(false);
  for (const f of files) try { unlinkSync(join(plan.site, 'data', f)); } catch {}
  for (const d of [profile, copy]) rmSync(d, { recursive: true, force: true });
}

// g: several regions, by the drawer's buttons: the update of two at once, then a new
// region downloaded while they are of an older version, which updates them with it.
async function severalRegions(patches = false) {
  const what = patches ? 'h (g)' : 'g';
  report.push(`several regions of a map updated${patches ? ', with patches' : ''}:`);
  const pub = publisher('dated');
  pub.patches(patches);
  const mark = logLines().length;
  const box = (x0, x1) => ({ box: [x0, 43.72, x1, 43.755], rings: [[[x0, 43.72], [x1, 43.72], [x1, 43.755], [x0, 43.755], [x0, 43.72]]] });
  const named = [['West', 7.405, 7.419], ['Middle', 7.419, 7.427], ['East', 7.427, 7.445]];
  const json = join(plan.site, 'data', 'regen.regions.json');
  writeFileSync(json, JSON.stringify({ regions: named.map(([name, x0, x1], i) => ({ id: i + 1, name, level: 8, ...box(x0, x1) })) }));
  const profile = join(plan.work, 'profile-several');
  rmSync(profile, { recursive: true, force: true });
  let b = await launch(profile);
  const page = async (v) => {
    if (!browsers.has(b)) b = await launch(profile);
    const p = await load(b, query({ ...regenRoute(), route: null, view: [7.4225, 43.7342, 15] }));
    if ((await mapIdentity(p)) !== pub.id(v)) fail(`${what}: not on ${v}`);
    if (!(await becomes(p, '__map.availableRegions().length === 3'))) fail(`${what}: no named regions`);
    await p.ev("document.getElementById('btn-offline').click()");
    return p;
  };
  const get = async (p, name) => {
    await p.ev(`(() => { const f = document.querySelector('#offline-drawer input'); f.value = '${name}'; f.dispatchEvent(new Event('input')); })()`);
    const button = `[...document.querySelectorAll('#offline-drawer .region-row')].filter((r) => r.querySelector('.region-name').textContent === '${name}').flatMap((r) => [...r.querySelectorAll('button')]).find((x) => x.className === 'primary' && !x.disabled)`;
    if (!(await becomes(p, `!!(${button})`, 20000))) throw new Error(`${what}: no Download button for ${name}`);
    await p.ev(`(${button}).click()`);
    if (!(await becomes(p, `__map.regions().then((l) => l.some((r) => r.name === '${name}'))`))) fail(`${what}: ${name} not downloaded`);
  };
  const versions = async (p, names, v, step) => {
    const l = await p.ev('__map.regions()');
    if (l.map((r) => r.name).sort().join() !== names.slice().sort().join() || l.some((r) => r.version !== pub.id(v) || r.routingVersion !== pub.of(v).cells.identity || !r.complete))
      fail(`${what}: ${step}: ${JSON.stringify(l.map((r) => [r.name, r.version.slice(0, 8), r.complete]))}, not ${names} of ${v}`);
  };
  const offlineOn = async (v, names, step) => {
    await stopServer();
    b = await launch(profile);
    for (const [name, x0, x1] of named.filter(([n]) => names.includes(n))) {
      // With patches, every file read again and hashed.
      const p = await load(b, query({ ...regenRoute(), route: null, view: [(x0 + x1) / 2, 43.7375, 18] }, patches ? '&storeverify=1' : ''));
      const st = await p.ev('__map.stats()');
      const { corrupt } = await p.ev('__map.store()');
      if (corrupt) fail(`${what}: ${step}, offline, ${name}: ${corrupt} damaged files`);
      // The view and the margin loaded around it (10%) must be inside the region.
      const [w, e] = await p.ev('[__map.unproject(-80, 300)[0], __map.unproject(880, 300)[0]]');
      if (w < x0 || e > x1) fail(`${what}: ${name}: the view, ${w} to ${e}, leaves the region`);
      if ((await mapIdentity(p)) !== pub.id(v) || !p.settled || !st.complete) fail(`${what}: ${step}, offline, ${name}: settled ${p.settled}, complete ${st.complete}`);
      await p.detach();
    }
    note(`${step}: ${names.join(', ')} opened offline on ${v}`);
  };
  // An update from a version to the next, by the keys stored before and after: the chunks whose patch has
  // a reference that was not there, at the edges, fetched whole, the others from their patches.
  const count = { whole: 0, patched: 0 };
  const edges = (from, to, held, now, requests) => {
    const old = mapChunks(pub.path(from)), chunks = mapChunks(pub.path(to));
    const items = patchedItems(join(plan.regen.dated, `regen-${to}.${pub.id(from)}.patchidx`));
    const asked = (ext, { offset, length }) => requests.some((x) => {
      const [, a, b] = /(\d+)-(\d+)/.exec(x.range) ?? [];
      return x.status === 206 && x.path.includes(`/regen-${to}.`) && x.path.endsWith(ext) && +a <= offset && offset + length - 1 <= +b;
    });
    const before = { ...count };
    for (const [i, c] of chunks.entries()) {
      const patch = items.get(i);
      if (!patch || held.has(c.key) || !now.has(c.key)) continue;
      const whole = patch.references.some((r) => !held.has(old[r].key));
      count[whole ? 'whole' : 'patched']++;
      if (whole ? !asked('.chunks', c) : !asked('.patches', patch)) fail(`${what}: chunk ${i} of ${to}, ${whole ? 'a reference missing, not fetched whole' : 'its references there, its patch not fetched'}`);
    }
    note(`${from} to ${to}: ${count.patched - before.patched} chunks from patches, ${count.whole - before.whole} fetched whole, a reference missing`);
  };
  const done = async (p) => { await p.ev('__map.storeIdle()'); await shellCached(p); await p.detach(); await close(b); };

  pub.use('v1');
  await startServer();
  await (await page('v1')).detach();
  let p = await page('v1');
  await get(p, 'West');
  await get(p, 'Middle');
  await versions(p, ['West', 'Middle'], 'v1', 'downloaded');
  await done(p);
  pub.use('v2');
  p = await page('v2');
  await done(p);
  await offlineOn('v1', ['West', 'Middle'], 'v2 seen');
  await startServer();
  p = await page('v2');
  if (!(await becomes(p, "!!document.getElementById('btn-update-regions')", 20000))) fail(`${what}: no Update button`);
  if (plan.shot) {
    const { data } = await b.cdp.send('Page.captureScreenshot', { format: 'png' }, p.s);
    writeFileSync(plan.shot, Buffer.from(data, 'base64'));
  }
  const stored = async () => { await p.ev('__map.storeIdle()'); return new Set((await p.ev('__map.store(true)')).keys); };
  let held = await stored(), clicked = logLines().length;
  await p.ev("document.getElementById('btn-update-regions').click()");
  if (!(await becomes(p, `__map.regions().then((l) => l.every((r) => r.version === '${pub.id('v2')}'))`))) fail(`${what}: not updated`);
  if (patches) edges('v1', 'v2', held, await stored(), requestsSince(clicked));
  await versions(p, ['West', 'Middle'], 'v2', 'updated');
  await done(p);
  await offlineOn('v2', ['West', 'Middle'], 'updated');
  pub.use('v3');
  await startServer();
  p = await page('v3');
  held = await stored();
  clicked = logLines().length;
  await get(p, 'East');
  if (patches) edges('v2', 'v3', held, await stored(), requestsSince(clicked));
  if (patches && (!count.whole || !count.patched)) fail(`${what}: ${count.whole} chunks fetched whole for a reference missing, ${count.patched} from patches`);
  await versions(p, ['West', 'Middle', 'East'], 'v3', 'a region added');
  await done(p);
  await offlineOn('v3', ['West', 'Middle', 'East'], 'a region added on a newer version');
  const made = requestsSince(mark).filter((x) => x.path.endsWith('.patches') && x.status === 206);
  if (patches ? !['regen-v2.', 'regen-v3.', `regen.${pub.of('v2').cells.identity}.`, `regen.${pub.of('v3').cells.identity}.`].every((v) => made.some((x) => x.path.includes(v))) : made.length) fail(`${what}: ${made.length} requests for patches`);
  pub.patches(false);
  await close(b);
  rmSync(profile, { recursive: true, force: true });
  rmSync(json, { force: true });
}

// h: an update through patches, each case from a copy of the same profile.
const sum = (rs) => rs.reduce((a, x) => a + x.bytes, 0);
async function throughPatches(part) {
  const what = 'h';
  // The cases of a part, after those that it compares with; all of them without one.
  const of = (...parts) => !part || parts.includes(part);
  report.push('a region updated through patches:');
  const pub = publisher('dated');
  const id = { v1: pub.id('v1'), v2: pub.id('v2'), v4: pub.id('v4') };
  const old = { v2: pub.of('v2'), v4: pub.of('v4') };
  const base = join(plan.work, 'profile-patches');
  rmSync(base, { recursive: true, force: true });
  let b = await launch(base);
  const before = await regionOfV1(b, what, pub);
  // What the regions must look like once updated; the routes are the native graph's.
  const ref = {};
  await startServer();
  for (const v of ['v2', 'v4']) {
    pub.use(v);
    ref[v] = await look(b, what, `${v} without the store`, { extra: '&store=0' });
    const wrong = plan.regen.native ? differences(ref[v][0].route, native(plan.regen.native, [ref[v][0].route])[0]) : ['no native pack'];
    if (wrong.length) fail(`${what}: ${v} route differs from native: ${wrong.join(', ')}`);
  }
  await close(b);
  await stopServer();
  const plain = { ...regenRoute(), route: null };
  const page = (b, extra = '') => load(b, query({ ...plain, view: plan.regen.view }, extra));
  // The requests for the map and the cell pack of a version and their patches.
  const seen = (mark) => {
    const rs = requestsSince(mark); // (serve.py logs a missing file as -1 byte, without a range)
    const of = (re) => rs.filter((x) => re.test(x.path));
    return { all: rs.filter((x) => x.range), chain: of(/\.patchchain$/), idx: of(/\.patchidx$/), patches: of(/\.patches$/), chunks: of(/regen-v\d\.chunks$/), cells: of(/regen\.rchunks$/), ofRouting: of(/regen\.[^/]*\.patches$/), pages: of(/regen-v\d\.mapidx$/) };
  };
  const check = async (b, name, v = 'v2') => {
    let p = await page(b);
    await becomes(p, '__map.store().then((s) => s.retired === 0)', 40000);
    await p.ev('__map.storeIdle()');
    const all2 = new Set(old[v].map.keys.concat(old[v].cells.keys));
    const left = (await p.ev('__map.store(true)')).keys.filter((k) => !all2.has(k));
    if (left.length) fail(`${what} ${name}: ${left.length} files of the versions before left`);
    const l = await p.ev('__map.regions()');
    if (l.length !== 1 || l[0].version !== id[v] || !l[0].complete) fail(`${what} ${name}: regions ${JSON.stringify(l)}`);
    await p.detach();
    await close(b);
    await stopServer();
    b = await launch(join(plan.work, 'profile-patches-run'));
    sameLook(what, `${name}: offline = ${v} without the store`, await look(b, what, name, { offline: true, id: id[v] }), ref[v]);
    // Every file read again and hashed.
    p = await page(b, '&storeverify=1');
    const s = await p.ev('__map.store()');
    if (s.corrupt) fail(`${what} ${name}: ${s.corrupt} damaged files`);
    await p.detach();
    await close(b);
  };
  const run = async (name, publish, expect, v = 'v2') => {
    progress(`h: ${name}`);
    const profile = join(plan.work, 'profile-patches-run');
    rmSync(profile, { recursive: true, force: true });
    cpSync(base, profile, { recursive: true });
    pub.use(v);
    publish();
    await startServer();
    const b = await launch(profile);
    const p = await page(b);
    const mark = logLines().length;
    const size = await p.ev('__map.regionUpdate()');
    const looked = seen(mark);
    const mark2 = logLines().length;
    const res = await p.ev('__map.updateRegions()');
    if (typeof res !== 'number') fail(`${what} ${name}: update: ${res}`);
    await p.ev('__map.storeIdle()');
    const got = seen(mark2);
    const err = await realErrors(p, false);
    if (err.filter((e) => !/(404|416) .*\.(patches|patchidx|patchchain)/.test(e)).length) fail(`${what} ${name}: errors ${JSON.stringify(err).slice(0, 300)}`);
    await p.detach();
    // Of the map and of the routing: one each for the chain, then one for the index of each step
    // (a second one for an index cut after its head).
    if (looked.chain.length !== 2 || looked.idx.length > (v === 'v2' && name !== 'an index cut short' ? 2 : 4) || got.chain.length || got.idx.length) fail(`${what} ${name}: ${looked.chain.length} and ${got.chain.length} requests for the chain of the patches, ${looked.idx.length} and ${got.idx.length} for their indexes`);
    note(`${name}: ${kB(size)} announced, ${kB(sum(got.all))} fetched (patches ${kB(sum(got.patches.filter((x) => x.status === 206)))} in ${got.patches.length} requests, ${kB(sum(got.ofRouting.filter((x) => x.status === 206)))} of the routing; whole map chunks ${kB(sum(got.chunks))} in ${got.chunks.length}, routing ${kB(sum(got.cells))} in ${got.cells.length}); before, index pages ${kB(sum(looked.pages))}, patches of pages ${kB(sum(looked.patches.filter((x) => x.status === 206)))}, their indexes ${kB(sum(looked.idx.filter((x) => x.status === 206)))} in ${looked.idx.length}`);
    expect({ size, got, looked, fetched: sum(got.all.filter((x) => x.status === 206)) });
    await check(b, name, v);
    return { size, got, looked };
  };
  const flipped = (s) => { const t = Buffer.from(s); for (let i = 1000; i < t.length; i += 1500) t[i] ^= 0x55; return t; };
  const exact = (name, r) => { if (r.fetched !== r.size) fail(`${what} ${name}: ${r.fetched} bytes fetched, ${r.size} announced`); };
  const whole = of(1, 2, 3) && await run('no patches on the server', () => pub.patches(false), (r) => {
    exact('no patches on the server', r);
    if (r.got.patches.length || !r.got.chunks.length || !r.got.cells.length) fail(`${what}: no patches on the server, but ${r.got.patches.length} requests for them`);
  });
  const wholeMap = whole && sum(whole.got.chunks), wholeCells = whole && sum(whole.got.cells);
  const good = of(1, 2) && await run('patches', () => pub.patches(true), (r) => {
    exact('patches', r);
    const cells = sum(r.got.ofRouting) + sum(r.got.cells);
    const map = sum(r.got.patches) + sum(r.got.chunks) + sum(r.got.cells) - cells;
    if (r.got.patches.length === r.got.ofRouting.length || map > wholeMap / 2) fail(`${what}: ${map} bytes for the map with patches, ${wholeMap} without`);
    if (!r.got.ofRouting.length || cells > wholeCells / 2) fail(`${what}: ${cells} bytes for the routing with patches, ${wholeCells} without`);
  });
  // The requests for the patches of the map, and those for the routing's.
  const split = (rs, r) => [rs.filter((x) => !r.got.ofRouting.includes(x)), rs.filter((x) => r.got.ofRouting.includes(x))];
  if (of(1)) {
    await run('damaged patches', () => pub.patches(true, { set: flipped }), (r) => {
      if (r.size !== good.size) fail(`${what}: damaged patches: ${r.size} announced`);
      if (!r.got.patches.length || !r.got.chunks.length || sum(r.got.chunks) > wholeMap) fail(`${what}: damaged patches: ${r.got.chunks.length} requests for whole chunks`);
      if (sum(r.got.cells) <= sum(good.got.cells) || sum(r.got.cells) > wholeCells) fail(`${what}: damaged patches: ${sum(r.got.cells)} bytes of whole routing chunks`);
    });
    await run('damaged patches of the routing only', () => pub.patches(true, { set: (s, routing) => (routing ? flipped(s) : s) }), (r) => {
      if (sum(r.got.chunks) !== sum(good.got.chunks) || sum(r.got.cells) <= sum(good.got.cells)) fail(`${what}: damaged patches of the routing: ${sum(r.got.chunks)} and ${sum(r.got.cells)} bytes of whole chunks`);
    });
    await run('no file of patches', () => pub.patches(true, { set: null }), (r) => {
      // One request to each file is enough to know.
      if (r.got.patches.length < 2 || new Set(r.got.patches.map((x) => x.path)).size !== r.got.patches.length || r.got.patches.some((x) => x.bytes !== -1) || sum(r.got.chunks) !== wholeMap || sum(r.got.cells) !== wholeCells) fail(`${what}: no file of patches: ${r.got.patches.length} requests for it, ${sum(r.got.chunks)} bytes of whole chunks`);
    });
    // The patches of one of the two are no less used without those of the other.
    await run('no file of patches of the map', () => pub.patches(true, { set: (s, routing) => (routing ? s : null) }), (r) => {
      if (sum(r.got.chunks) !== wholeMap || sum(r.got.cells) !== sum(good.got.cells) || sum(r.got.ofRouting) !== sum(good.got.ofRouting)) fail(`${what}: no file of patches of the map: ${sum(r.got.chunks)} bytes of whole map chunks, ${sum(r.got.cells)} of the routing`);
    });
    await run('no patches of the routing', () => pub.patches(true, { idx: (s, routing) => (routing ? null : s) }), (r) => {
      exact('no patches of the routing', r);
      if (r.got.ofRouting.length || sum(r.got.cells) !== wholeCells || sum(r.got.chunks) !== sum(good.got.chunks)) fail(`${what}: no patches of the routing: ${sum(r.got.chunks)} bytes of whole map chunks, ${sum(r.got.cells)} of the routing`);
    });
    await run('truncated patches', () => pub.patches(true, { set: (s) => s.subarray(0, s.length / 2) }), (r) => {
      if (!r.got.chunks.length) fail(`${what}: truncated patches: no whole chunk fetched`);
    });
  }
  if (of(2)) {
    // In parts: as many bytes as announced, so no request across two; then one part of the map
    // and one of the routing lost or bad, whose patches only are replaced by whole chunks.
    const parted = await run('patches in parts', () => pub.patches(true, { parts: true }), (r) => {
      exact('patches in parts', r);
      if (sum(r.got.chunks) !== sum(good.got.chunks) || sum(r.got.cells) !== sum(good.got.cells)) fail(`${what}: patches in parts: ${sum(r.got.chunks)} and ${sum(r.got.cells)} bytes of whole chunks`);
      const counts = split(r.got.patches, r).map((rs) => new Set(rs.map((x) => x.path)).size);
      if (counts.some((n) => n < 3) || r.got.patches.some((x) => x.status !== 206)) fail(`${what}: patches in parts: files ${counts}`);
      note(`  ${counts[0]} files of patches of the map, ${counts[1]} of the routing`);
    });
    // The second part that each asks for (the region does not need them all).
    const lost = split(parted.got.patches, parted).map((rs) => [...new Set(rs.map((x) => partOf(x.path)))].sort((a, b) => a - b)[1]);
    for (const [name, bad] of [['a part missing', () => null], ['a part cut short', (s) => s.subarray(0, s.length / 2)], ['a part damaged', (s) => { const t = Buffer.from(s); for (let i = 5; i < t.length; i += 100) t[i] ^= 0x55; return t; }]])
      await run(name, () => pub.patches(true, { parts: true, set: (s, routing, k) => (k === lost[+routing] ? bad(s) : s) }), (r) => {
        if (r.size !== parted.size) fail(`${what}: ${name}: ${r.size} announced`);
        const [map, cells] = [sum(r.got.chunks), sum(r.got.cells)];
        if (map <= sum(parted.got.chunks) || map >= wholeMap) fail(`${what}: ${name}: ${map} bytes of whole map chunks`);
        if (cells <= sum(parted.got.cells) || cells >= wholeCells) fail(`${what}: ${name}: ${cells} bytes of whole routing chunks`);
        // The other parts: the same requests. This one, when missing: a single one each.
        const list = (r) => JSON.stringify(split(r.got.patches, r).map((rs, i) => rs.filter((x) => partOf(x.path) !== lost[i]).map((x) => [x.path, x.bytes]).sort()));
        if (list(r) !== list(parted)) fail(`${what}: ${name}: the other parts: ${list(r).slice(0, 300)}`);
        const asked = split(r.got.patches, r).map((rs, i) => rs.filter((x) => partOf(x.path) === lost[i]).length);
        if (name === 'a part missing' && asked.some((n) => n !== 1)) fail(`${what}: ${name}: ${asked} requests for it`);
      });
  }
  if (of(3)) {
    for (const [name, idx] of [['a damaged index', (s) => { const t = Buffer.from(s); t[100] ^= 1; return t; }], ['an index cut short', (s) => s.subarray(0, 90)], ['another file as index', () => Buffer.from('<!DOCTYPE html>'.repeat(100))]])
      await run(name, () => pub.patches(true, { idx }), (r) => {
        exact(name, r);
        if (r.got.patches.length || sum(r.got.chunks) !== wholeMap || sum(r.got.cells) !== wholeCells) fail(`${what}: ${name}: ${r.got.patches.length} requests for patches`);
      });

    await run('a damaged chain', () => pub.patches(true, { chain: (s) => { const t = Buffer.from(s); t[t.length - 3] ^= 1; return t; } }), (r) => {
      exact('a damaged chain', r);
      if (r.looked.idx.length || r.got.patches.length || sum(r.got.chunks) !== wholeMap || sum(r.got.cells) !== wholeCells) fail(`${what}: a damaged chain: ${r.looked.idx.length} requests for indexes, ${r.got.patches.length} for patches`);
    });
  }

  if (of(4)) {
    // From v1 to v4, through v2, which the client has never seen.
    const step = (v, routing) => (routing ? `regen.${pub.of(v).cells.identity}.` : `regen-${v}.`);
    const last = (f, routing) => f.startsWith(step('v4', routing));
    const whole4 = await run('two steps, no chain', () => pub.patches(true, { chain: null }), (r) => {
      exact('two steps, no chain', r);
      if (r.looked.idx.length || r.got.patches.length) fail(`${what}: two steps, no chain: ${r.got.patches.length} requests for patches`);
    }, 'v4');
    const [map4, cells4] = [sum(whole4.got.chunks), sum(whole4.got.cells)];
    const two = await run('two steps', () => pub.patches(true), (r) => {
      exact('two steps', r);
      const [map, cells] = split(r.got.patches, r);
      for (const [name, rs, routing] of [['the map', map, false], ['the routing', cells, true]])
        for (const v of ['v2', 'v4']) if (!rs.some((x) => x.path.split('/').pop().startsWith(step(v, routing)))) fail(`${what}: two steps: no patches of ${name} to ${v}`);
      if (sum(map) + sum(r.got.chunks) > 0.8 * map4 || sum(cells) + sum(r.got.cells) > 0.8 * cells4) fail(`${what}: two steps: ${sum(map)} and ${sum(r.got.chunks)} bytes for the map, ${map4} without patches; ${sum(cells)} and ${sum(r.got.cells)} for the routing, ${cells4} without`);
      const twice = r.got.patches.map((x) => `${x.path} ${x.range}`);
      if (new Set(twice).size !== twice.length) fail(`${what}: two steps: a request made twice`);
    }, 'v4');
    // The first of the two steps lost or damaged: the chunks that need it are fetched whole.
    for (const [name, bad] of [['the first of two steps missing', () => null], ['the first of two steps damaged', (s) => { const t = Buffer.from(s); for (let i = 200; i < t.length; i += 5000) t[i] ^= 0x55; return t; }]])
      await run(name, () => pub.patches(true, { set: (s, routing, k, f) => (last(f, routing) ? s : bad(s)) }), (r) => {
        if (r.size !== two.size) fail(`${what}: ${name}: ${r.size} announced`);
        const [map, cells] = [sum(r.got.chunks), sum(r.got.cells)];
        if (map <= sum(two.got.chunks) || map > map4 || cells <= sum(two.got.cells) || cells > cells4) fail(`${what}: ${name}: ${map} and ${cells} bytes of whole chunks`);
        if (name.endsWith('damaged') && (map >= map4 || cells >= cells4)) fail(`${what}: ${name}: every chunk fetched whole`);
      }, 'v4');
    await run('the index of the first of two steps missing', () => pub.patches(true, { idx: (s, routing, k, f) => (last(f, routing) ? s : null) }), (r) => {
      exact('the index of the first of two steps missing', r);
      if (r.got.patches.length || sum(r.got.chunks) !== map4 || sum(r.got.cells) !== cells4) fail(`${what}: the index of the first of two steps missing: ${r.got.patches.length} requests for patches`);
    }, 'v4');
    for (const [name, none] of [['the routing', true], ['the map', false]])
      await run(`two steps, no chain of ${name}`, () => pub.patches(true, { chain: (s, routing) => (routing === none ? null : s) }), (r) => {
        exact(`two steps, no chain of ${name}`, r);
        if (sum(r.got.chunks) !== (none ? sum(two.got.chunks) : map4) || sum(r.got.cells) !== (none ? cells4 : sum(two.got.cells))) fail(`${what}: two steps, no chain of ${name}: ${sum(r.got.chunks)} and ${sum(r.got.cells)} bytes of whole chunks`);
      }, 'v4');
    pub.use('v2');
  }

  if (of(3)) {
    // The server lost, then the browser killed, on the way.
    progress('h: interrupted');
    const profile = join(plan.work, 'profile-patches-run');
    rmSync(profile, { recursive: true, force: true });
    cpSync(base, profile, { recursive: true });
    pub.patches(true);
    const part = async (stop) => {
      await startServer(200, '.patches');
      b = await launch(profile);
      const p = await page(b, '&rangemax=2048');
      const size = await p.ev('__map.regionUpdate()');
      const puts = (await p.ev('__map.store()')).puts;
      const mark = logLines().length;
      await p.ev('void (window.__done = null, __map.updateRegions().then((r) => { window.__done = r; }))');
      let got = 0;
      // The first time among the patches of the map, the second among those of the routing.
      const enough = () => (stop === 'server lost' ? got >= 10 : seen(mark).ofRouting.length > 3);
      for (let i = 0; i < 1500 && !enough(); i++) { await sleep(20); got = (await p.ev('__map.store()')).puts - puts; }
      if (!enough()) fail(`${what}: ${stop}: too early`);
      if (!got || (await p.ev('window.__done')) !== null) fail(`${what}: ${stop}: not interrupted on the way (${got} chunks)`);
      if (stop === 'server lost') {
        await stopServer();
        if (!(await becomes(p, "typeof window.__done === 'string'"))) fail(`${what}: ${stop}: no error`);
        if (seen(mark).chunks.length) fail(`${what}: ${stop}: whole chunks fetched`);
        await p.ev('__map.storeIdle()');
        await p.detach();
        await close(b);
      } else {
        await p.ev('__map.storeIdle()');
        b.proc.kill('SIGKILL');
        browsers.delete(b);
        await sleep(500);
        await stopServer();
      }
      b = await launch(profile);
      sameLook(what, `${stop} on the way: offline = v1`, await look(b, what, stop, { offline: true, id: id.v1 }), before);
      await close(b);
      note(`${stop}: ${kB(size)} announced, ${got} chunks made`);
      return size;
    };
    const size1 = await part('server lost'), size2 = await part('browser killed');
    await startServer();
    b = await launch(profile);
    const p = await page(b, '&rangemax=2048');
    const mark = logLines().length;
    const size3 = await p.ev('__map.regionUpdate()');
    const mark2 = logLines().length;
    const res = await p.ev('__map.updateRegions()');
    if (typeof res !== 'number') fail(`${what}: resumed: ${res}`);
    await p.ev('__map.storeIdle()');
    await p.detach();
    const got = seen(mark2);
    if (!(size1 > size2 && size2 > size3)) fail(`${what}: ${size1}, ${size2}, then ${size3} bytes to fetch after interruptions`);
    if (sum(got.all) !== size3) fail(`${what}: resumed: ${sum(got.all)} bytes fetched, ${size3} announced`);
    note(`resumed: ${kB(size3)} to fetch, as fetched`);
    await check(b, 'resumed');
    pub.patches(false);
    await stopServer();
  }
  for (const d of [base, join(plan.work, 'profile-patches-run')]) rmSync(d, { recursive: true, force: true });
}

// i: a small update installed by itself, each case from a copy of the same profile.
async function installedByItself(part) {
  const what = 'i';
  const of = (n) => !part || part === n; // the cases of a part, or all of them
  report.push('a small update installed by itself:');
  const pub = publisher('dated');
  const g = plan.regen;
  const id = { v1: pub.id('v1'), v2: pub.id('v2'), v4: pub.id('v4') };
  const base = join(plan.work, 'profile-auto'), profile = join(plan.work, 'profile-auto-run');
  rmSync(base, { recursive: true, force: true });
  let b = await launch(base);
  const before = await regionOfV1(b, what, pub);
  await startServer();
  const ref = {};
  for (const v of ['v4', 'v2']) {
    pub.use(v);
    ref[v] = await look(b, what, `${v} without the store`, { extra: '&store=0' });
  }
  await close(b);
  await stopServer();
  const plain = { ...regenRoute(), route: null };
  const page = async (extra = '', opts = {}) => {
    const p = await load(b, query({ ...plain, view: opts.view ?? g.view }, extra), opts);
    if (p.state !== 'ready') throw new Error(`${what}: ${p.state}`);
    // What is shown over the map from now on, however briefly.
    await p.ev(`(() => { window.__shown = []; const see = () => { for (const e of document.querySelectorAll('#notice, #region-cta.visible, #map-toast.visible, dialog[open]')) { const t = e.id + ' ' + e.textContent; if (!__shown.includes(t)) __shown.push(t); } };
      see(); new MutationObserver(see).observe(document.body, { subtree: true, childList: true, attributes: true, attributeFilter: ['class', 'open'] }); })()`);
    return p;
  };
  const fresh = async () => {
    rmSync(profile, { recursive: true, force: true });
    cpSync(base, profile, { recursive: true });
    b = await launch(profile);
  };
  const isOf = (v) => `__map.regions().then((l) => l.length > 0 && l.every((r) => r.version === '${id[v]}' && r.complete))`;
  // A check ended, whatever it did.
  const checked = '(() => { const a = __map.autoUpdate(); return !a.checking && a.next > 0; })()';
  const updating = '__map.autoUpdate().updating';
  // The files of the new version, its patches included.
  const data = (mark) => requestsSince(mark).filter((x) => x.range && /\.(chunks|mapidx|rchunks|rcellsidx|patches|patchidx)$/.test(x.path));
  const twice = (rs) => { const l = rs.filter((x) => x.status === 206).map((x) => `${x.path} ${x.range}`); return l.length - new Set(l).size; };
  const online = (p) => p.ev("void window.dispatchEvent(new Event('online'))");
  // Nothing shown: no notice, no progress over the map, no message.
  const silent = async (p, name) => {
    const shown = await p.ev('window.__shown');
    if (shown.length) fail(`${what} ${name}: shown: ${shown}`);
  };
  const drawer = (p) => p.ev("document.getElementById('btn-offline').click()");
  const offered = async (p, name) => {
    await drawer(p);
    if (!(await becomes(p, "!!document.getElementById('btn-update-regions')", 20000))) fail(`${what} ${name}: no Update button`);
    if (!(await p.ev(isOf('v1')))) fail(`${what} ${name}: the region is no longer of v1`);
  };
  const errors = async (p, name, but = /^$/) => {
    const err = (await realErrors(p, false)).filter((e) => !but.test(e));
    if (err.length) fail(`${what} ${name}: errors ${JSON.stringify(err).slice(0, 300)}`);
  };
  // Every page closed: offline the region is v2's, whole; then online, v1's files go.
  const whole = async (name, { n = 1, v = 'v2' } = {}) => {
    if (browsers.has(b)) await close(b);
    await stopServer();
    b = await launch(profile);
    sameLook(what, `${name}: offline = ${v} without the store`, await look(b, what, name, { offline: true, id: id[v], n }), ref[v].slice(0, n));
    await startServer();
    const mark = logLines().length;
    const p = await page('&storeverify=1');
    await becomes(p, `(${checked}) && __map.store().then((s) => s.retired === 0)`, 40000);
    await p.ev('__map.storeIdle()');
    const all2 = new Set(pub.of(v).map.keys.concat(pub.of(v).cells.keys));
    const s = await p.ev('__map.store(true)');
    const left = s.keys.filter((k) => !all2.has(k));
    if (left.length || s.retired || s.corrupt) fail(`${what} ${name}: ${left.length} files of the versions before left, ${s.retired} retired, ${s.corrupt} damaged`);
    if (data(mark).length) fail(`${what} ${name}: ${data(mark).length} requests for data on the next visit`);
    if (!(await p.ev(isOf(v)))) fail(`${what} ${name}: the region is not of ${v} on the next visit`);
    await p.detach();
    await close(b);
    await stopServer();
  };
  // Once its writes are on disk: the regions are of the new version a little before the index is.
  const leave = async (p) => { await p.ev('__map.storeIdle()'); await p.detach(); };
  const step = (name) => progress(`i: ${name}`);

  // The limit of mobile data, and the settings. Chrome gives no type on a computer.
  const on = (type, more = '') => ({ before: `{ const c = Object.assign(new EventTarget(), { type: '${type}', saveData: false }); Object.defineProperty(navigator, 'connection', { value: c, configurable: true }); } ${more}` });
  const network = (p, type) => p.ev(`(navigator.connection.type = '${type}', void navigator.connection.dispatchEvent(new Event('change')))`);
  // 'on', 'off', or 'hidden'.
  const setting = (p, key) => p.ev(`(() => { const e = document.getElementById('${key}'); return !e?.offsetParent ? 'hidden' : e.getAttribute('aria-pressed') === 'true' ? 'on' : 'off'; })()`);
  const settings = async (p, name, auto, mobile) => {
    if (!(await p.ev("document.getElementById('offline-drawer').className === 'open'"))) await drawer(p);
    await becomes(p, "document.querySelector('#offline-drawer .region-row')", 20000);
    const got = [await setting(p, 'auto-update'), await setting(p, 'auto-update-mobile')];
    if (got[0] !== auto || got[1] !== mobile) fail(`${what} ${name}: settings ${got}, not ${[auto, mobile]}`);
  };
  const press = (p, key) => p.ev(`document.getElementById('${key}').click()`);
  const visible = { before: "Object.defineProperty(document, 'hidden', { get: () => false })" };
  // On the way: a slow server, small requests.
  let mark0 = 0; // once the update has started
  const slowly = async (name, extra = '', opts = {}) => {
    step(name);
    await stopServer();
    await fresh();
    pub.patches(false);
    await startServer(500, 'chunks');
    const p = await page('&rangemax=2048' + extra, opts);
    if (!(await becomes(p, updating))) fail(`${what} ${name}: no update`);
    mark0 = logLines().length;
    const puts = (await p.ev('__map.store()')).puts;
    await becomes(p, `__map.store().then((s) => s.puts > ${puts + 5})`);
    if (!(await p.ev(updating))) fail(`${what} ${name}: over too soon`);
    return p;
  };
  const row = "[...document.querySelectorAll('#offline-drawer .region-row')].find((r) => r.querySelector('.region-progress'))";
  let p, mark, got;
  pub.patches(true);

  if (of(1)) {
    // The page open on v1 when v2 is published.
    step('by itself');
    await fresh();
    pub.use('v1');
    await startServer();
    p = await page();
    if (!(await becomes(p, checked))) fail(`${what}: no check after the start`);
    mark = logLines().length;
    pub.use('v2');
    await p.ev('window.__same = true');
    await online(p);
    if (!(await becomes(p, isOf('v2')))) fail(`${what}: not updated by itself`);
    await silent(p, 'by itself');
    got = data(mark);
    if (!got.some((x) => x.path.endsWith('.patches')) || twice(got)) fail(`${what}: ${got.length} requests, ${twice(got)} made twice, ${got.filter((x) => x.path.endsWith('.patches')).length} for patches`);
    if ((await mapIdentity(p)) !== id.v1 || !(await p.ev('window.__same'))) fail(`${what}: the page changed version`);
    await errors(p, 'by itself');
    // The version after: not by itself, v1's files being kept for this page.
    pub.use('v3');
    await sleep(1000);
    await online(p);
    await sleep(500);
    await becomes(p, checked);
    if (!(await p.ev(isOf('v2')))) fail(`${what}: a second update by itself while v1 is kept`);
    pub.use('v2');
    // It goes on in v1, without the network too.
    await p.ev('__map.storeIdle()');
    await stopServer();
    for (const [i, v] of regionViews().entries()) {
      await p.ev(`__map.setView(${v.join(',')})`);
      const settled = await p.ev('__map.settled(20000)');
      const st = await p.ev('__map.stats()');
      if (!settled || !st.complete) fail(`${what}: the page on v1 after the update, offline, view ${v}: settled ${settled}, complete ${st.complete}`);
      if (i === 0) await sleep(500);
    }
    const f = await p.ev(`(() => { const a = __map.project(${g.route[0].join(',')}), b = __map.project(${g.route[1].join(',')}); return [__map.screenToFrame(a[0], a[1]), __map.screenToFrame(b[0], b[1])]; })()`);
    await p.ev(`__map.clearRouteLog(); __map.setRoute(${f[0].join(',')}, ${f[1].join(',')}) || 0`);
    await routeDone(p);
    const e = (await routeLog(p)).slice(-1)[0];
    if (!e || e[7] !== 0) fail(`${what}: no route on the page on v1 after the update, offline: ${routeText(e)}`);
    if (!(await p.ev('window.__same'))) fail(`${what}: the page on v1 was opened again`);
    note(`by itself: ${kB(sum(got))} in ${got.length} requests; the page goes on in v1 offline (route ${routeText(e)}, ${routeText(before[0].route)} before)`);
    await leave(p);
    await whole('by itself', { n: 3 });

    // Two versions published since the last visit: through the patches of both, one after the
    // other.
    step('two versions behind');
    await fresh();
    pub.use('v4');
    await startServer();
    mark = logLines().length;
    p = await page();
    if (!(await becomes(p, isOf('v4')))) fail(`${what}: two versions behind: not updated by itself`);
    await silent(p, 'two versions behind');
    got = data(mark);
    const through = ['regen-v2.', 'regen-v4.', `regen.${pub.of('v2').cells.identity}.`, `regen.${pub.of('v4').cells.identity}.`];
    if (!through.every((v) => got.some((x) => x.path.endsWith('.patches') && x.path.includes(v))) || twice(got)) fail(`${what}: two versions behind: ${got.filter((x) => x.path.endsWith('.patches')).length} requests for patches, ${twice(got)} made twice`);
    await errors(p, 'two versions behind');
    note(`two versions behind: ${kB(sum(got))} in ${got.length} requests`);
    await leave(p);
    await whole('two versions behind', { v: 'v4' });
    pub.use('v2');

    // The page on the version held, the network having been slow at the start.
    step('on the version held');
    await fresh();
    await startServer(3000, '.map');
    p = await page('', { wait: 50, before: TOUCHED });
    if ((await mapIdentity(p)) !== id.v1) fail(`${what} on the version held: not on v1`);
    if (!(await becomes(p, isOf('v2')))) fail(`${what} on the version held: not updated`);
    const said = await p.ev('window.__shown');
    if (said.length !== 1 || !said[0].startsWith('notice')) fail(`${what} on the version held: shown: ${said}`);
    await p.ev('__map.storeIdle()');
    await stopServer();
    for (const v of regionViews()) {
      await p.ev(`__map.setView(${v.join(',')})`);
      if (!(await p.ev('__map.settled(20000)')) || !(await p.ev('__map.stats()')).complete) fail(`${what} on the version held: after the update, offline, view ${v}: not complete`);
    }
    note('the page on the version held (slow network): updated, it goes on in v1 offline');
    await leave(p);
    await whole('on the version held');

    // Above the limit; below it as announced, but not once the patches are found damaged.
    const flipped = (s) => { const t = Buffer.from(s); for (let i = 1000; i < t.length; i += 1500) t[i] ^= 0x55; return t; };
    step('above the limit');
    await fresh();
    await startServer();
    mark = logLines().length;
    p = await page('&autoupdate=0.001');
    if (!(await becomes(p, checked))) fail(`${what} above the limit: no check`);
    await silent(p, 'above the limit');
    got = data(mark).filter((x) => /\.(patches|rchunks)$/.test(x.path) && x.bytes > 20000);
    if (got.length) fail(`${what} above the limit: ${got.length} requests for data`);
    await offered(p, 'above the limit');
    const announced = await p.ev('__map.regionUpdate()');
    note(`above the limit: only offered (${kB(announced)})`);
    await leave(p);
    await close(b);
    await fresh();
    pub.patches(true, { set: flipped });
    const limit = (1.2 * announced / 1048576).toFixed(4);
    mark = logLines().length;
    p = await page(`&autoupdate=${limit}`);
    await becomes(p, checked);
    await silent(p, 'damaged patches');
    // (The page itself is on v2: what it loaded came before the patches.)
    got = data(mark);
    got = got.slice(got.findIndex((x) => x.path.endsWith('.patches') && x.bytes > 20000));
    if (!got.length || got.some((x) => /chunks$/.test(x.path)) || sum(got) > announced) fail(`${what} damaged patches: ${kB(sum(got))} fetched for ${kB(announced)} announced, ${got.filter((x) => /chunks$/.test(x.path)).length} requests for whole chunks`);
    await offered(p, 'damaged patches');
    note(`damaged patches: stopped after ${kB(sum(got))}, then only offered`);
    await leave(p);
    await close(b);
    pub.patches(true);

    const tight = `&autoupdate=${limit},0.001`; // over mobile data, only what is asked for
    step('mobile data');
    await fresh();
    p = await page(tight, on('cellular'));
    if (!(await becomes(p, checked))) fail(`${what} mobile data: no check`);
    await silent(p, 'mobile data');
    await offered(p, 'mobile data');
    await settings(p, 'mobile data', 'on', 'off');
    await network(p, 'wifi');
    if (!(await becomes(p, isOf('v2')))) fail(`${what} mobile data: not updated once on Wi-Fi: ${JSON.stringify(await p.ev('__map.autoUpdate()'))}`);
    await errors(p, 'mobile data');
    await leave(p);
    await close(b);
    await fresh();
    // Below its limit; nor does the browser store anything for the page.
    p = await page(`&autoupdate=1,${limit}`, on('cellular', "Object.defineProperty(window, 'localStorage', { get() { throw new Error('denied'); } });"));
    if (!(await becomes(p, isOf('v2')))) fail(`${what} mobile data: not updated below the limit`);
    await settings(p, 'without localStorage', 'on', 'off');
    await leave(p);
    await close(b);
    await fresh();
    p = await page(tight, on('cellular'));
    await becomes(p, checked);
    await offered(p, 'mobile data, before the option');
    await press(p, 'auto-update-mobile');
    if (!(await becomes(p, isOf('v2')))) fail(`${what} mobile data: not updated with the option`);
    await leave(p);
    p = await page(tight, on('cellular'));
    await settings(p, 'option remembered', 'on', 'on');
    if (plan.shot) {
      await leave(p);
      for (const theme of ['light', 'dark']) {
        p = await page('', { ...on('cellular'), width: 360, height: 740 });
        await b.cdp.send('Emulation.setEmulatedMedia', { features: [{ name: 'prefers-color-scheme', value: theme }] }, p.s);
        await settings(p, theme, 'on', 'on');
        await p.ev('__map.settled(20000)');
        await sleep(500);
        const { data: png } = await b.cdp.send('Page.captureScreenshot', { format: 'png' }, p.s);
        writeFileSync(plan.shot.replace(/(\.png)?$/, `-${theme}.png`), Buffer.from(png, 'base64'));
        if (theme === 'light') await leave(p);
      }
    }
    await leave(p);
    await close(b);
    note('mobile data: only offered above its limit, made once on Wi-Fi or with the option; made below it');

    step('saveData, hidden');
    await fresh();
    mark = logLines().length;
    p = await page('', { before: "Object.defineProperty(navigator, 'connection', { value: { saveData: true }, configurable: true })" });
    await sleep(6000);
    const asked = requestsSince(mark).filter((x) => /patch(chain|idx)$/.test(x.path)).length;
    if (asked || !(await p.ev(checked))) fail(`${what} saveData: an update looked for (${asked} requests)`);
    await silent(p, 'saveData');
    await offered(p, 'saveData');
    await p.ev("document.getElementById('btn-update-regions').click()");
    if (!(await becomes(p, isOf('v2')))) fail(`${what} saveData: the button did not update`);
    await leave(p);
    await close(b);
    await fresh();
    p = await page('', { before: "window.__hidden = true; Object.defineProperty(document, 'hidden', { get: () => window.__hidden })" });
    await sleep(6000);
    if (!(await p.ev(isOf('v1')))) fail(`${what} hidden: updated`);
    await p.ev("window.__hidden = false; void document.dispatchEvent(new Event('visibilitychange'))");
    if (!(await becomes(p, isOf('v2')))) fail(`${what} hidden: not updated once visible`);
    note('saveData: only offered, then updated by the button; hidden: only once visible');
    await leave(p);
    await close(b);
  }

  if (of(2)) {
    // Two tabs on v1 when v2 is published. Both take themselves for visible.
    step('two tabs');
    await stopServer();
    await fresh();
    pub.use('v1');
    await startServer(50);
    const tabs = [await page('', visible), await page('', visible)];
    for (const t of tabs) if (!(await becomes(t, checked))) fail(`${what} two tabs: no check`);
    mark = logLines().length;
    pub.use('v2');
    await Promise.all(tabs.map(online));
    const did = [false, false];
    for (let i = 0; i < 1200; i++) {
      const now = await Promise.all(tabs.map((t) => t.ev('__map.autoUpdate()')));
      if (now.every((x) => x.updating)) fail(`${what} two tabs: both at once`);
      now.forEach((x, k) => { did[k] ||= x.updating; });
      if (did.some((x) => x) && now.every((x) => !x.checking)) break;
      await sleep(20);
    }
    if (did.filter((x) => x).length !== 1) fail(`${what} two tabs: ${did} have updated`);
    const other = tabs[did[0] ? 1 : 0], first = tabs[did[0] ? 0 : 1];
    got = data(mark);
    if (!got.length || twice(got)) fail(`${what} two tabs: ${twice(got)} of ${got.length} requests made twice`);
    // The other one goes on in v1, and writes the index last.
    await b.cdp.send('Page.bringToFront', {}, other.s); // else it draws no frame
    for (const v of regionViews()) {
      await other.ev(`__map.setView(${v.join(',')})`);
      if (!(await other.ev('__map.settled(20000)')) || !(await other.ev('__map.stats()')).complete) fail(`${what} two tabs: the other one, on v1, view ${v}: not complete`);
    }
    await first.ev('__map.storeIdle()');
    await first.detach();
    await sleep(500);
    await other.ev('__map.storeIdle()');
    if (!(await other.ev(isOf('v2')))) fail(`${what} two tabs: the other one did not learn of the update`);
    // A third, opened beside the old one, has nothing to do.
    const mark3 = logLines().length;
    const third = await page('', visible);
    await becomes(third, checked);
    const again = data(mark3);
    if (again.length || !(await third.ev(isOf('v2')))) fail(`${what} two tabs: ${again.length} requests by a third one`);
    await third.ev('__map.storeIdle()');
    await third.detach();
    await errors(other, 'two tabs');
    await sleep(500);
    await other.ev('__map.storeIdle()');
    await other.detach();
    note(`two tabs: one update, ${kB(sum(got))} in ${got.length} requests, none twice; the other tab goes on in v1, writes last, and keeps it; a third one asks for nothing`);
    await whole('two tabs');

    p = await slowly('server lost');
    const cut = b.cdp.send('Network.enable', {}, p.s).then(() => (offline) =>
      b.cdp.send('Network.emulateNetworkConditions', { offline, latency: 0, downloadThroughput: -1, uploadThroughput: -1 }, p.s));
    await (await cut)(true);
    await stopServer();
    if (!(await becomes(p, `!${updating} && __map.autoUpdate().failures === 1`))) fail(`${what} server lost: ${JSON.stringify(await p.ev('__map.autoUpdate()'))}`);
    if (!(await p.ev(isOf('v1')))) fail(`${what} server lost: not on v1`);
    await silent(p, 'server lost');
    await startServer();
    mark = logLines().length;
    await (await cut)(false);
    if (!(await becomes(p, isOf('v2')))) fail(`${what} server lost: not finished once back: ${JSON.stringify(await p.ev('__map.autoUpdate()'))}`);
    got = data(mark);
    await silent(p, 'server back');
    // By its keys: what was stored before is not fetched again.
    const cells = (rs) => new Set(rs.filter((x) => x.status === 206 && /\.(chunks|rchunks)$/.test(x.path)).map((x) => `${x.path} ${x.range}`));
    const after = cells(got), kept = [...cells(data(mark0))].filter((x) => !after.has(x));
    if (!kept.length) fail(`${what} server lost: nothing kept`);
    note(`server lost: silent, then finished once back (${kB(sum(got))} more, ${kept.length} requests of before not made again)`);
    await leave(p);
    await whole('server lost');

    p = await slowly('tab closed');
    await leave(p);
    b.proc.kill('SIGKILL');
    browsers.delete(b);
    await sleep(500);
    await stopServer();
    b = await launch(profile);
    sameLook(what, 'closed on the way: offline = v1', await look(b, what, 'closed on the way', { offline: true, id: id.v1, n: 1 }), before.slice(0, 1));
    await startServer();
    p = await page();
    if (!(await becomes(p, isOf('v2')))) fail(`${what} tab closed: not finished on the next visit`);
    await leave(p);
    await whole('tab closed');

    // Asked for during it: the same update goes on, now shown.
    p = await slowly('asked for');
    mark = logLines().length;
    const res = await p.ev('__map.updateRegions()');
    if (typeof res !== 'number' || !(await p.ev(isOf('v2')))) fail(`${what} asked for: ${res}`);
    if (twice(data(mark))) fail(`${what} asked for: ${twice(data(mark))} requests made twice`);
    await leave(p);
    await whole('asked for');
  }

  if (of(3)) {
    p = await slowly('cancelled');
    await drawer(p);
    if (!(await becomes(p, `/\\d \\/ \\d/.test((${row})?.querySelector('.region-progress').textContent)`))) fail(`${what} cancelled: no progress in the drawer`);
    if (await p.ev("document.getElementById('region-cta').className")) fail(`${what} cancelled: progress over the map`);
    await p.ev(`(${row}).querySelector('button').click()`);
    if (!(await becomes(p, `!${updating} && __map.autoUpdate().off`))) fail(`${what} cancelled: not stopped`);
    if (!(await becomes(p, "!!document.getElementById('btn-update-regions')"))) fail(`${what} cancelled: no Update button`);
    await sleep(1500); // the requests given up are logged once answered
    mark = logLines().length;
    await online(p);
    await sleep(6000);
    if (data(mark).length || !(await p.ev(isOf('v1')))) fail(`${what} cancelled: started again`);
    await p.ev("document.getElementById('btn-update-regions').click()");
    if (!(await becomes(p, isOf('v2')))) fail(`${what} cancelled: the button did not update`);
    note('cancelled in the drawer: not started again by itself, the button does it');
    await leave(p);
    await whole('cancelled');

    // The network becomes mobile during it: it stops if what is left is above the limit.
    p = await slowly('to mobile data', '&autoupdate=1,0.001', on('wifi'));
    await network(p, 'cellular');
    if (!(await becomes(p, `!${updating}`, 5000)) || !(await p.ev(isOf('v1')))) fail(`${what} to mobile data: not stopped`);
    await sleep(1500);
    mark = logLines().length;
    await online(p);
    await becomes(p, checked);
    if (data(mark).some((x) => /chunks$/.test(x.path))) fail(`${what} to mobile data: started again`);
    await silent(p, 'to mobile data');
    await network(p, 'wifi');
    if (!(await becomes(p, isOf('v2')))) fail(`${what} to mobile data: not finished back on Wi-Fi: ${JSON.stringify(await p.ev('__map.autoUpdate()'))}`);
    await leave(p);
    await whole('to mobile data');
    p = await slowly('to mobile data, little left', '&autoupdate=1,0.9', on('wifi'));
    await network(p, 'cellular');
    await sleep(500);
    if (!(await p.ev(updating)) && !(await p.ev(isOf('v2')))) fail(`${what} to mobile data, little left: stopped`);
    if (!(await becomes(p, isOf('v2')))) fail(`${what} to mobile data, little left: not finished`);
    await leave(p);
    await close(b);
    note('to mobile data during it: stopped, then finished back on Wi-Fi; it goes on if little is left');
  }

  if (of(4)) {
    // Turned off, in this tab or another one, and on again.
    p = await slowly('turned off', '', visible);
    const tab = await page('', visible);
    await settings(tab, 'turned off', 'on', 'hidden');
    await press(tab, 'auto-update');
    if (!(await becomes(p, `!${updating} && __map.autoUpdate().off`))) fail(`${what} turned off: not stopped by the other tab`);
    await settings(tab, 'turned off', 'off', 'hidden');
    await tab.detach();
    await leave(p);
    mark = logLines().length;
    p = await page('&rangemax=2048', on('cellular'));
    await sleep(6000);
    if (requestsSince(mark).some((x) => /patchidx$/.test(x.path)) || !(await p.ev(isOf('v1')))) fail(`${what} turned off: looked for, or updated`);
    await silent(p, 'turned off');
    await settings(p, 'off remembered', 'off', 'hidden');
    await press(p, 'auto-update');
    await settings(p, 'on again', 'on', 'off');
    if (!(await becomes(p, updating))) fail(`${what} turned off: no update once on again`);
    await p.ev(`(${row})?.querySelector('button').click()`);
    if (!(await becomes(p, `!${updating} && __map.autoUpdate().off`))) fail(`${what} turned off: not cancelled`);
    await press(p, 'auto-update');
    await press(p, 'auto-update');
    if (!(await becomes(p, isOf('v2')))) fail(`${what} turned off: no update after "Cancel", off and on: ${JSON.stringify(await p.ev('__map.autoUpdate()'))}`);
    await leave(p);
    await whole('turned off');
    note('turned off: stopped, in every tab, and nothing looked for on the next visit; on again: done, even after "Cancel"');

    // Another region downloaded during it, and one removed in another tab.
    const json = join(plan.site, 'data', 'regen.regions.json');
    writeFileSync(json, JSON.stringify({ regions: [{ id: 1, name: 'East', level: 8, box: [7.427, 43.72, 7.445, 43.755], rings: [[[7.427, 43.72], [7.445, 43.72], [7.445, 43.755], [7.427, 43.755], [7.427, 43.72]]] }] }));
    p = await slowly('another region', '', { view: [7.436, 43.7375, 17] });
    await drawer(p);
    const get = "[...document.querySelectorAll('#offline-drawer .region-row')].filter((r) => r.querySelector('.region-name').textContent === 'East').flatMap((r) => [...r.querySelectorAll('button')]).find((x) => x.className === 'primary' && !x.disabled)";
    if (!(await becomes(p, `!!(${get})`, 20000))) fail(`${what} another region: no Download button during the update`);
    else await p.ev(`(${get}).click()`);
    if (!(await becomes(p, `__map.regions().then((l) => l.length === 2 && l.every((r) => r.version === '${id.v2}' && r.complete))`))) fail(`${what} another region: ${JSON.stringify(await p.ev('__map.regions()'))}`);
    note('another region downloaded during it: both of v2');
    await leave(p);
    await whole('another region');
    rmSync(json, { force: true });

    p = await slowly('removed', '', visible);
    const q = await page('', visible);
    await drawer(q);
    const del = "document.querySelector('#offline-drawer .region-row button.danger')";
    if (!(await becomes(q, `!!${del}`))) fail(`${what} removed: no Delete button`);
    await q.ev(`${del}.click()`);
    await becomes(q, '__map.regions().then((l) => l.length === 0)');
    if (!(await becomes(q, "!document.getElementById('auto-update').offsetParent", 10000))) fail(`${what} removed: the settings are shown without a region`);
    if (!(await p.ev(updating))) fail(`${what} removed: too late`);
    if (!(await becomes(p, `!${updating}`))) fail(`${what} removed: the update goes on`);
    for (const t of [p, q]) {
      await t.ev('__map.storeIdle()');
      const l = await t.ev('__map.regions()');
      if (l.length) fail(`${what} removed: the region came back: ${JSON.stringify(l)}`);
      await t.detach();
    }
    note('removed in another tab during it: it does not come back');
    await close(b);
  }
  await stopServer();
  for (const d of [base, profile]) rmSync(d, { recursive: true, force: true });
}

// h, measured: a map downloaded whole, then its next version.
async function pairMeasured() {
  const { old, next, view, views, dir, routing } = plan.pair;
  const what = 'h (pair)';
  report.push(`the update of a whole map, ${old} to ${next}:`);
  const data = (f) => join(plan.site, 'data', f);
  for (const f of readdirSync(dir)) { try { unlinkSync(data(f)); } catch {} symlinkSync(join(dir, f), data(f)); }
  const put = (target, f) => { try { unlinkSync(data(f)); } catch {} if (existsSync(target)) symlinkSync(target, data(f)); };
  const use = (f) => {
    put(join(dir, f), 'pair.map');
    if (!routing) return;
    const from = f === old ? routing.old : routing.next;
    for (const x of readdirSync(from)) put(join(from, x), x);
  };
  const q = (v, extra = '') => `map=data/pair.map${routing ? '&routing=data/pair.rcells' : ''}&view=${v.join(',')}${extra}`;
  // A view with a route, of another profile for each.
  const routed = (i) => (routing ? `&route=${routing.route.map((p) => p.join(',')).join(';')}&profile=${['car', 'foot', 'bicycle'][i % 3]}` : '');
  const base = join(plan.work, 'profile-pair');
  use(old);
  await startServer();
  let b = await launch(base);
  let p = await load(b, q(view));
  const dl = await p.ev("__map.downloadRegion('all')", 600000);
  if (!dl.ok) fail(`${what}: download: ${dl.error}`);
  await p.ev('__map.storeIdle()');
  await p.detach();
  await close(b);
  use(next);
  const ref = [];
  b = await launch(join(plan.work, 'profile-pair-ref'));
  for (const [i, v] of views.entries()) {
    const x = await load(b, q(v, `&store=0${routed(i)}`), { route: !!routing });
    if (routing) {
      if (!x.route || x.route[7] !== 0) fail(`${what}: no route: ${routeText(x.route)}`);
      const d = routing.native ? differences(x.route, native(routing.native, [x.route])[0]) : [];
      if (d.length) fail(`${what}: route differs from native: ${d.join(', ')}`);
    }
    ref.push({ pixels: await canvas(x), route: x.route });
    await x.detach();
  }
  await close(b);
  note(`the region: ${dl.bytes} bytes, ${dl.missing} not stored; ${dl.fetched} fetched (with the gaps between the chunks: tails) in ${(dl.ms / 1000).toFixed(1)} s`);
  for (const patches of [false, true]) {
    const profile = join(plan.work, 'profile-pair-run');
    rmSync(profile, { recursive: true, force: true });
    cpSync(base, profile, { recursive: true });
    for (const f of readdirSync(dir).filter((f) => /\.(patchchain|patchidx|patches)$/.test(f))) { try { unlinkSync(data(f)); } catch {} if (patches) symlinkSync(join(dir, f), data(f)); }
    b = await launch(profile);
    p = await load(b, q(view));
    // The worker's heap (the OCaml values are there), garbage included.
    let peak = 0, worker = null;
    const listener = (msg) => { if (msg.method === 'Target.attachedToTarget' && /patch_worker/.test(msg.params.targetInfo.url)) worker = msg.params.sessionId; if (msg.method === 'Target.detachedFromTarget' && msg.params.sessionId === worker) worker = null; };
    b.cdp.listeners.push(listener);
    await b.cdp.send('Target.setAutoAttach', { autoAttach: true, waitForDebuggerOnStart: false, flatten: true }, p.s);
    await p.ev("void (window.__long = [], new PerformanceObserver((l) => { for (const e of l.getEntries()) __long.push(e.duration); }).observe({ entryTypes: ['longtask'] }))");
    const m0 = logLines().length;
    const t0 = Date.now();
    const size = await p.ev('__map.regionUpdate()', 600000);
    const t1 = Date.now();
    const m1 = logLines().length;
    await p.ev('void (window.__done = null, __map.updateRegions().then((r) => { window.__done = r; }))');
    let done = null;
    while (done === null && Date.now() - t1 < 600000) {
      if (worker) { const h = await bounded(b.cdp.send('Runtime.getHeapUsage', {}, worker), 5000, 'heap').catch(() => null); if (h) peak = Math.max(peak, h.usedSize + (h.backingStorageSize || 0)); }
      done = await p.ev('window.__done');
      await sleep(20);
    }
    const t2 = Date.now();
    if (typeof done !== 'number') fail(`${what}: ${done}`);
    const long = await p.ev('Math.max(0, ...__long)');
    b.cdp.listeners = b.cdp.listeners.filter((l) => l !== listener);
    await p.ev('__map.storeIdle()');
    await p.detach();
    const all = requestsSince(m0), after = requestsSince(m1).filter((x) => x.range);
    const by = (re) => { const l = all.filter((x) => re.test(x.path) && x.bytes >= 0); return `${sum(l)} (${l.length})`; };
    // (Through several steps, the patches of a page may be longer than the page.)
    if (patches && plan.pair.steps === 1 && by(/\.(mapidx|rcellsidx)$/) !== '0 (0)') fail(`${what}: whole index pages fetched: ${by(/\.(mapidx|rcellsidx)$/)}`);
    if (sum(after) !== size) fail(`${what}: ${sum(after)} bytes fetched, ${size} announced`);
    note(`${patches ? 'patches' : 'whole chunks'}: ${size} bytes announced; in all (requests) patches ${by(/\.patches$/)}, their index ${by(/\.patchidx$/)}, whole chunks ${by(/\.r?chunks$/)}, index pages ${by(/\.(mapidx|rcellsidx)$/)}`);
    if (routing) note(`  of which the routing: patches ${by(/\/pair\.[^/]*\.patches$/)}, their index ${by(/\/pair\.[^/]*\.patchidx$/)}, whole chunks ${by(/\.rchunks$/)}, index pages ${by(/\.rcellsidx$/)}; all range requests ${all.filter((x) => x.range).length}`);
    note(`  ${((t1 - t0) / 1000).toFixed(1)} s to know it, ${((t2 - t1) / 1000).toFixed(1)} s to update; the page's longest task ${long ? `${long.toFixed(0)} ms` : 'under 50 ms'}${patches ? `; the worker's heap at most ${MB(peak)}` : ''}`);
    await close(b);
    await stopServer();
    b = await launch(profile);
    const px = [];
    for (const [i, v] of views.entries()) {
      const x = await load(b, q(v, routed(i)), { route: !!routing });
      const st = await x.ev('__map.stats()');
      if (!st.complete) fail(`${what}: offline, view ${v}: not complete`);
      if (routing && !sameRoute(x.route, ref[i].route)) fail(`${what}: offline, view ${v}: route ${routeText(x.route)}, not ${routeText(ref[i].route)}`);
      px.push(pixelDiff(await canvas(x), ref[i].pixels).differ);
      await x.detach();
    }
    if (px.some((d) => d)) fail(`${what}: offline, pixels differ: ${px}`);
    note(`  offline: ${px.filter((d) => !d).length} of ${px.length} views with the pixels of the new map without the store${routing ? `, and its routes${routing.native ? ', the native ones' : ''}` : ''}`);
    await close(b);
    await startServer();
  }
  await stopServer();
}

// e, the stores of before regions had a version: the index and d/ as they were then.
// newer: v2's manifests had already replaced those of the region.
async function oldStore(newer) {
  const what = `e (older store, ${newer ? "newer manifests" : "the region's manifests"})`;
  report.push(`region of an older store, the manifests stored being ${newer ? 'newer ones' : "the region's"}:`);
  const pub = publisher('dated');
  const profile = join(plan.work, 'profile-old');
  rmSync(profile, { recursive: true, force: true });
  let b = await launch(profile);
  const before = await regionOfV1(b, what, pub);
  await startServer();
  pub.use(newer ? 'v2' : 'v1');
  const p = await load(b, query({ ...regenRoute(), route: null, view: plan.regen.view }, '&store=0'));
  const n = await p.ev(`(async () => {
    const root = await (await navigator.storage.getDirectory()).getDirectoryHandle('osm-ng-store'), d = await root.getDirectoryHandle('d');
    const index = JSON.parse(await (await (await root.getFileHandle('index.json')).getFile()).text());
    const names = [];
    for await (const [name] of d.entries()) names.push(name);
    const write = async (dir, name, data) => { const w = await (await dir.getFileHandle(name, { create: true })).createWritable(); await w.write(data); await w.close(); };
    for (const name of names) if (name.includes('.')) await d.removeEntry(name);
    if (${newer}) for (const [url, x] of Object.entries(index.datasets)) {
      const h = [index.held[url]?.map, ...Object.values(index.held).map((h) => h.routing)].find((v) => v && v.identity === x.identity);
      await write(d, h.file.split('.')[0], await (await fetch(url)).arrayBuffer());
      x.identity = url.endsWith('.map') ? '${pub.id('v2')}' : '${pub.of('v2').cells.identity}';
      x.keys = [];
    }
    delete index.held; delete index.retired;
    for (const r of Object.values(index.regions)) { delete r.complete; r.map = 'data/regen.map'; r.routing = 'data/regen.rcells'; }
    await write(root, 'index.json', JSON.stringify(index));
    return names.length;
  })()`);
  await p.detach();
  pub.use('v2');
  if (!newer) {
    // Opened on v2 first, as after an update of the app and of the map.
    await look(b, what, 'online on v2', { id: pub.id('v2'), n: 1 });
    await close(b);
    await stopServer();
    b = await launch(profile);
    sameLook(what, 'offline after the update = v1 before it', await look(b, what, 'offline after the update', { offline: true, id: pub.id('v1') }), before);
    const q = await load(b, query({ ...regenRoute(), route: null, view: plan.regen.view }));
    if (!(await becomes(q, '__map.regions().then((l) => l[0].complete)', 15000))) fail(`${what}: the region is not known to be complete`);
    await q.detach();
    await startServer();
  }
  const ref2 = await look(b, what, 'v2 without the store', { extra: '&store=0' });
  const q = await load(b, query({ ...regenRoute(), route: null, view: plan.regen.view }));
  const size = await q.ev('__map.regionUpdate()');
  if (!(size > 0)) fail(`${what}: no update offered (${size})`);
  const res = await q.ev('__map.updateRegions()');
  if (typeof res !== 'number') fail(`${what}: update: ${res}`);
  await q.ev('__map.storeIdle()');
  await q.detach();
  await stopServer();
  sameLook(what, 'offline, updated = v2 without the store', await look(b, what, 'offline, updated', { offline: true, id: pub.id('v2') }), ref2);
  note(`${n} manifest files set back; update of ${kB(size)}`);
  await close(b);
  rmSync(profile, { recursive: true, force: true });
}

// d: a small cap.
async function smallCap() {
  const r = plan.cap;
  const profile = join(plan.work, 'profile-cap');
  rmSync(profile, { recursive: true, force: true });
  await startServer();
  const b = await launch(profile);
  report.push(`small cap (${r.capMb} MB, ${r.name}):`);
  const extra = `&storecap=${r.capMb}`;
  const ref = await load(b, query(r, '&store=0'), { route: true });
  const refPixels = await canvas(ref);
  await ref.detach();
  const p = await load(b, query(r, extra), { route: true });
  // The first route, set again as the test will set it after eviction (clear, then both
  // points): its strict-mode cells (around the snapped endpoints) all loaded now; the
  // route given in the URL may have loaded fewer (cells fetched as the route needs them).
  const setRoute1 = async () => {
    const f = await p.ev(`(() => { const a = __map.project(${r.route[0].join(',')}), b = __map.project(${r.route[1].join(',')}); return [__map.screenToFrame(a[0], a[1]), __map.screenToFrame(b[0], b[1])]; })()`);
    await p.ev(`__map.clearRoute(); __map.clearRouteLog(); __map.setRoute(${f[0].join(',')}, ${f[1].join(',')}) || 0`);
    await routeDone(p, 1);
    return (await routeLog(p)).slice(-1)[0];
  };
  await setRoute1();
  for (const v of r.path) {
    await p.ev(`__map.setView(${v.join(',')})`);
    await p.ev('__map.settled(60000)');
  }
  // A second route elsewhere (more routing chunks).
  if (r.route2) {
    const xy = await p.ev(`[__map.project(${r.route2[0].join(',')}), __map.project(${r.route2[1].join(',')})]`);
    const f = await p.ev(`[__map.screenToFrame(${xy[0].join(',')}), __map.screenToFrame(${xy[1].join(',')})]`);
    await p.ev(`__map.clearRouteLog(); __map.setRoute(${f[0].join(',')}, ${f[1].join(',')}) || 0`);
    await routeDone(p, 1);
  }
  await p.ev('__map.storeIdle()');
  const s = await p.ev('__map.store()');
  if (!(s.evictions > 0)) fail(`d: no eviction under a ${r.capMb} MB cap (${MB(s.bytes)} stored)`);
  if (s.bytes > r.capMb * 1048576) fail(`d: ${MB(s.bytes)} stored, over the cap`);
  note(`after ${r.path.length} views and a route: ${s.evictions} files evicted (${MB(s.evictedBytes)}), ${s.entries} files, ${MB(s.bytes)} stored (cap ${r.capMb} MB)`);
  // The first route again on the same page: its routing chunks were evicted from the
  // store, but the runtime holds its own copies (why eviction needs no rt_cells_unload):
  // the same route, no routing request.
  {
    const before = (await p.ev('__map.routeState()')).cells;
    const m0 = logLines().length;
    // Cleared first: setRoute moves one point then the other, and the route between the
    // new origin and the old destination would fetch cells of its own.
    const e = await setRoute1();
    const rr = rangeRequests(requestsSince(m0), '.rchunks').length + rangeRequests(requestsSince(m0), '.rcellsidx').length;
    // The query points went through the screen: compare the route, not the query.
    const same = e && ['route', 'cost', 'length_dm', 'points', 'arcs'].every((n) => e[5 + FIELDS.indexOf(n)] === ref.route[5 + FIELDS.indexOf(n)]);
    if (!same) fail(`d: the first route again on the same page: ${routeText(e)} != ${routeText(ref.route)}`);
    if (rr) {
      const after = (await p.ev('__map.routeState()')).cells;
      fail(`d: the first route again on the same page made ${rr} routing requests: ${JSON.stringify(rangeRequests(requestsSince(m0), '.rchunks').map((x) => x.range))}; ` +
        `cells before ${JSON.stringify(before)}, after ${JSON.stringify(after)}`);
    }
    note(`the first route again on the same page, its cells evicted from the store: same route ${same}, ${rr} routing range requests (the runtime keeps its copies)`);
  }
  // Back to the first view and route, on a new page.
  await p.ev(`__map.setView(${r.view.join(',')})`);
  await p.ev('__map.settled(60000)');
  await p.detach();
  const mark = logLines().length;
  const again = await load(b, query(r, extra), { route: true });
  const req = requestsSince(mark);
  const d = pixelDiff(await canvas(again), refPixels);
  if (!again.settled) fail('d: first view not settled after eviction');
  if (d.differ) fail(`d: first view after eviction differs from the reference: ${d.differ} pixels`);
  if (!sameRoute(again.route, ref.route)) fail(`d: route after eviction ${routeText(again.route)} != ${routeText(ref.route)}`);
  const err = await realErrors(again, false);
  if (err.length) fail(`d: errors ${JSON.stringify(err).slice(0, 300)}`);
  const s2 = await again.ev('__map.store()');
  note(`reload of the first view and route: pixels = reference: ${d.differ === 0}; route = reference: ${sameRoute(again.route, ref.route)} (${routeText(again.route)}); ` +
    `${rangeRequests(req, '.chunks').length} map and ${rangeRequests(req, '.rchunks').length} routing range requests (refetched what was evicted); ` +
    `store ${MB(s2.bytes)}, ${s2.evictions} evictions in this page`);
  await again.detach();
  await close(b);
  await stopServer();
  rmSync(profile, { recursive: true, force: true });
}

// Routes between pairs of [lon, lat] on a new page, cycling through the profiles: the
// route log entries, the routes not computed, the errors (offline noise apart).
async function routesOn(b, query, pairs) {
  const pr = await load(b, query, {});
  await routeDone(pr, 0);
  const nprof = await pr.ev("document.getElementById('profile').options.length");
  const entries = [];
  let missing = 0;
  for (let i = 0; i < pairs.length; i++) {
    const [a, c] = pairs[i];
    const fa = await pr.ev(`(() => { const p = __map.project(${a[0]}, ${a[1]}), q = __map.project(${c[0]}, ${c[1]}); return [__map.screenToFrame(p[0], p[1]), __map.screenToFrame(q[0], q[1])]; })()`);
    await pr.ev(`(() => { const sel = document.getElementById('profile'); if (sel.value !== '${i % nprof}') { sel.value = '${i % nprof}'; sel.dispatchEvent(new Event('change')); } __map.clearRouteLog(); __map.setRoute(${fa[0].join(',')}, ${fa[1].join(',')}); return 0; })()`);
    await routeDone(pr, 1, 30000);
    const lg = await routeLog(pr);
    if (!lg.length) { missing++; entries.push(null); continue; }
    entries.push(lg[lg.length - 1]);
  }
  const errors = await realErrors(pr, true);
  await pr.detach();
  return { entries: entries.filter((e) => e), missing, errors };
}

// f: region download, then offline.
async function region() {
  const r = plan.region;
  const profile = join(plan.work, 'profile-region');
  rmSync(profile, { recursive: true, force: true });
  await startServer();
  let b = await launch(profile);
  report.push(`region download (${r.name}, view ${r.view.join(',')}):`);
  const q = `map=${r.map}&routing=${r.routing}&view=${r.view.join(',')}`;
  const p = await load(b, q, {});
  await routeDone(p, 0);
  const plan0 = await p.ev('__map.regionPlan()');
  const mark = logLines().length;
  const t0 = Date.now();
  // Through the panel, as a user: the size first, then the download and its progress.
  const panel = "document.getElementById('offline')";
  await p.ev(`${panel}.querySelectorAll('button')[0].click()`);
  await becomes(p, `/MB to download/.test(${panel}.querySelector('span').textContent)`);
  const sizeText = await p.ev(`${panel}.querySelector('span').textContent`);
  await p.ev(`${panel}.querySelectorAll('button')[1].click()`);
  const progress = [];
  let last = '';
  while (Date.now() - t0 < 300000) {
    last = await p.ev(`${panel}.querySelector('span').textContent`);
    if (/^downloading/.test(last) && progress[progress.length - 1] !== last) progress.push(last);
    if (/^kept for offline use|^download failed/.test(last)) break;
    await sleep(20);
  }
  const req = requestsSince(mark);
  if (!/^kept for offline use/.test(last)) fail(`f: download failed: ${last}`);
  if (!/MB to download/.test(sizeText)) fail(`f: no size shown before the download: ${sizeText}`);
  if (!progress.length) fail('f: no progress shown during the download');
  const announced = /([\d.]+) MB to download/.exec(sizeText)?.[1];
  const totals = [...new Set(progress.map((x) => /\/ ([\d.]+) MB/.exec(x)?.[1]))];
  if (totals.join() !== announced) fail(`f: ${announced} MB announced, then progress out of ${totals.join(', ')} MB`);
  note(`panel: before "${sizeText}"; during ${progress.length} distinct progress texts (${progress.slice(0, 2).concat(progress.slice(-1)).map((x) => `"${x}"`).join(', ')}...); after "${last}"`);
  await p.ev('__map.storeIdle()');
  // Everything the plan named is stored now (label sets of points of interest included).
  const plan1 = await p.ev('__map.regionPlan()');
  if (plan1.missingBytes > 0) fail(`f: after the download, ${MB(plan1.missingBytes)} of the region still not stored`);
  const regions = await p.ev('__map.regions()');
  note(`plan: ${plan0.mapChunks} map + ${plan0.routingChunks} routing chunks, ${MB(plan0.bytes)} (${MB(plan0.missingBytes)} not stored); ` +
    `downloaded in ${Date.now() - t0} ms, ${req.length} requests, ${MB(req.reduce((a, x) => a + Math.max(0, x.bytes), 0))}; regions: ${JSON.stringify(regions.map((x) => [x.name, x.keys, MB(x.bytes)]))}`);
  // Points of interest eligible at the views of r.pois and more, online: offline, the
  // same views must have the same (their label chunks, every label set's, in the store).
  const poiRef = {};
  if (r.pois)
    for (const v of r.views)
      if (v[2] >= r.pois) {
        await p.ev(`__map.setView(${v[0]}, ${v[1]}, ${v[2]})`);
        await p.ev('__map.settled(20000)');
        poiRef[v.join(',')] = (await p.ev('__map.labelStats()')).poiCandidates;
      }
  await p.detach();
  const box = plan0.box;
  let seed = 12345;
  const rnd = () => { seed ^= seed << 13; seed >>>= 0; seed ^= seed >>> 17; seed ^= seed << 5; seed >>>= 0; return seed / 4294967296; };
  const pt = () => [box[0] + (0.1 + 0.8 * rnd()) * (box[2] - box[0]), box[1] + (0.1 + 0.8 * rnd()) * (box[3] - box[1])];
  const pairs = Array.from({ length: r.pairs }, () => [pt(), pt()]);
  const onlineStrict = await routesOn(b, `map=${r.map}&routing=${r.routing}&view=${r.view.join(',')}&store=0`, pairs);
  await close(b);
  await stopServer();
  b = await launch(profile);
  // Views inside the region, offline.
  for (const v of r.views) {
    const pv = await load(b, `map=${r.map}&routing=${r.routing}&view=${v.join(',')}`, {});
    const st = pv.stats;
    const err = await realErrors(pv, true);
    if (pv.state !== 'ready' || !pv.settled || !st.complete) fail(`f: offline view ${v}: ${pv.state}, settled ${pv.settled}, complete ${st.complete}`);
    if (err.length) fail(`f: offline view ${v}: errors ${JSON.stringify(err).slice(0, 300)}`);
    // Pan around inside the region.
    let panned = 0;
    const [nw, se] = await pv.ev('[__map.unproject(0, 0), __map.unproject(800, 600)]');
    const hw = (se[0] - nw[0]) / 2, hh = Math.abs(nw[1] - se[1]) / 2;
    for (const [dx, dy] of [[-0.3, 0], [0.3, 0.2], [0, -0.3]]) {
      const c = await pv.ev(`__map.unproject(${400 + dx * 800}, ${300 + dy * 600})`);
      // Only views wholly inside the region.
      if (c[0] - hw < box[0] || c[0] + hw > box[2] || c[1] - hh < box[1] || c[1] + hh > box[3]) continue;
      await pv.ev(`__map.setView(${c[0]}, ${c[1]}, ${v[2]})`);
      const ok = await pv.ev('__map.settled(20000)');
      const s2 = await pv.ev('__map.stats()');
      if (!ok || !s2.complete) fail(`f: offline pan to ${c} (z ${v[2]}) not complete`);
      panned++;
    }
    // Points of interest (maps with label sets, r.pois): placed offline, as many eligible
    // as online, so their label chunks (the set loaded from zoom 16.5 included, at r.pois
    // or more) came from the store.
    let pois = '';
    if (r.pois && v[2] >= r.pois) {
      await pv.ev(`__map.setView(${v[0]}, ${v[1]}, ${v[2]})`);
      await pv.ev('__map.settled(20000)');
      const ls = await pv.ev('__map.labelStats()');
      if (!(ls.pois > 0)) fail(`f: offline view ${v}: no point of interest placed (${JSON.stringify(ls).slice(0, 200)})`);
      if (ls.poiCandidates !== poiRef[v.join(',')])
        fail(`f: offline view ${v}: ${ls.poiCandidates} points of interest eligible, ${poiRef[v.join(',')]} online`);
      pois = `; ${ls.pois} points of interest placed of ${ls.poiCandidates} (online ${poiRef[v.join(',')]})`;
    }
    const err2 = r.pois ? await realErrors(pv, true) : [];
    if (err2.length) fail(`f: offline view ${v}: errors after the pans ${JSON.stringify(err2).slice(0, 300)}`);
    note(`offline view ${v.join(',')}: settled ${pv.settled}, tier ${st.tier} complete ${st.complete}, ${st.drawnChunks} chunks drawn; ${panned} pans inside the region settled${pois}`);
    await pv.detach();
  }
  // Routes inside the region, offline (pairs drawn before going offline): hybrid mode
  // against the native full graph; strict mode (routes kept in the cells loaded around
  // the endpoints, so not always the full graph's, by design) against the same pairs in
  // strict mode online.
  for (const mode of ['hybrid', 'strict']) {
    const o = await routesOn(b, `map=${r.map}&routing=${r.routing}&view=${r.view.join(',')}` + (mode === 'hybrid' ? '&routemode=hybrid' : ''), pairs);
    const ref = native(r.native, o.entries);
    let equal = 0, unequal = 0;
    o.entries.forEach((e, i) => {
      const d = differences(e, ref[i]);
      if (!d.length) equal++;
      else { unequal++; if (mode === 'hybrid' && unequal <= 3) fail(`f: offline ${mode} route ${i} differs from native: ${d.join(', ')}`); }
    });
    if (o.errors.length) fail(`f: ${mode} routes: errors ${JSON.stringify(o.errors).slice(0, 300)}`);
    let vsOnline = '';
    if (mode === 'strict') {
      const same = o.entries.filter((e, i) => sameRoute(e, onlineStrict.entries[i])).length;
      if (same !== o.entries.length || o.entries.length !== onlineStrict.entries.length)
        fail(`f: offline strict routes differ from online strict: ${same} of ${o.entries.length} equal`);
      vsOnline = `; = the same pairs in strict mode online: ${same} of ${o.entries.length}`;
    }
    if (o.missing) fail(`f: ${mode}: ${o.missing} routes not computed`);
    note(`offline routes (${mode}), ${pairs.length} random pairs inside the region: ${equal} = native full graph, ${unequal} differ, ${o.missing} not computed${vsOnline}`);
  }
  await close(b);
  rmSync(profile, { recursive: true, force: true });
}

// The frame-time effect of the store: the same cold benchmark path with the chunks from
// the network (store=0) and from a warm store.
async function benchStore() {
  for (const r of plan.bench) {
    const profile = join(plan.work, 'profile-bench');
    rmSync(profile, { recursive: true, force: true });
    await startServer();
    const b = await launch(profile);
    report.push(`benchmark ${r.path} (cold mode: the GPU cache emptied, chunks loaded during the run), ${plan.gl}:`);
    const run = async (extra, what, fromStore) => {
      const mark = logLines().length;
      const p = await load(b, `map=${r.map}&routing=0${extra}`, {});
      const res = await p.ev(`__map.bench({ name: '${r.path}', mode: 'cold' })`, benchTimeout);
      const st = await p.ev('__map.stats()');
      const ranges = rangeRequests(requestsSince(mark), '.chunks').length + rangeRequests(requestsSince(mark), '.mapidx').length;
      // The warm rounds must read everything from the store, or they compare nothing.
      if (fromStore && ranges) fail(`bench ${r.path}: ${ranges} range requests in a warm-store round`);
      if (!fromStore && !ranges) fail(`bench ${r.path}: no range request in a network round`);
      note(`${what}: frame p50 ${res.frameMs.p50.toFixed(1)} p95 ${res.frameMs.p95.toFixed(1)} max ${res.frameMs.max.toFixed(1)} ms, dropped ${res.dropped}, ` +
        `CPU/frame p95 ${res.cpuMs.p95.toFixed(2)} ms, settled ${res.settleMs.toFixed(0)} ms after the path, ${MB(res.fetchedBytes)} loaded, ` +
        `${st.uploads} chunks, read+upload ${(st.uploadMs / Math.max(1, st.uploads)).toFixed(2)} ms/chunk; ${ranges} range requests`);
      await p.detach();
      return res;
    };
    // Fill the store, then measure: network, store, network, store...
    const warm = await load(b, `map=${r.map}&routing=0`, {});
    await warm.ev(`__map.bench({ name: '${r.path}', mode: 'cold' })`, benchTimeout);
    await warm.ev('__map.storeIdle()');
    await warm.detach();
    for (let i = 0; i < r.rounds; i++) {
      await run('&store=0', `network (store=0), round ${i + 1}`, false);
      await run('', `warm store, round ${i + 1}`, true);
    }
    await close(b);
    await stopServer();
    rmSync(profile, { recursive: true, force: true });
  }
}

// ---- Main ----

if (!candidates(plan).length) { console.log('SKIP: no browser'); process.exit(2); }
const running = new Map(); // the processes of the parts, and when each has ended
const finish = (code) => {
  if (server) server.kill('SIGKILL');
  for (const b of browsers) if (b.proc.exitCode === null) b.proc.kill('SIGKILL');
  // At once: a process that ends does not wait for a pipe.
  writeSync(1, `${report.join('\n')}\n${failures.length ? `FAILED: ${failures.length} problems` : 'ok'}\n`);
  process.exit(code ?? (failures.length ? 1 : 0));
};
const deadline = plan.timeout_s ?? 5400;
// The processes of the parts give their report so far, and end.
let stopping = false;
const stop = async (why) => {
  if (stopping) return;
  stopping = true;
  for (const c of running.keys()) c.kill('SIGTERM');
  await Promise.race([Promise.all(running.values()), sleep(10000)]);
  collect();
  fail(why);
  finish(1);
};
setTimeout(() => stop(`the run did not end in ${deadline} s: stopped (the report so far above)`), deadline * 1000).unref();
for (const signal of ['SIGTERM', 'SIGINT']) process.on(signal, () => stop(`stopped (${signal})`));

// What can run on its own, in the order of the report: name, function, how long it takes
// (roughly, in seconds, on a busy machine), whether anything may run beside it (not beside what is measured).
const parts = [];
const part = (check, data, name, run, cost, alone = false) => { if (plan.checks.includes(check) && data) parts.push({ name, run, cost, alone }); };
const onDemand = (f) => async () => { byItself = false; try { await f(); } finally { byItself = true; } };
for (const r of plan.regions) part('a', true, `a, b: ${r.name}`, async () => { if ((await warmAndOffline(r)) === 'nobrowser') { console.log('SKIP: no browser'); finish(2); } }, 55);
part('b', plan.regions.length, 'b: control', () => swControl(plan.regions[0]), 25);
part('c', plan.regen, 'c', regenerated, 70);
part('d', plan.cap, 'd', smallCap, 20);
for (const kind of ['dated', 'replaced']) part('e', plan.regen, `e: ${kind}`, onDemand(() => updated(kind)), kind === 'dated' ? 140 : 120);
part('e', plan.regen, 'e: named', onDemand(namedRouting), 130);
part('g', plan.regen, 'g', onDemand(() => severalRegions()), 40);
for (const newer of [false, true]) part('e', plan.regen, `e: older store${newer ? ', newer manifests' : ''}`, onDemand(() => oldStore(newer)), 90);
// h and i: in several parts when there are several processes, which make their profile each.
const several = (n) => (plan.jobs > 1 ? Array.from({ length: n }, (_, i) => i + 1) : [0]);
for (const n of several(4)) part('h', plan.regen, n ? `h (${n} of 4)` : 'h', onDemand(() => throughPatches(n)), 250);
part('h', plan.regen, 'h: several regions', onDemand(() => severalRegions(true)), 80);
for (const n of several(4)) part('i', plan.regen, n ? `i (${n} of 4)` : 'i', () => installedByItself(n), 300);
part('f', plan.region, 'f', region, 85);
part('j', plan.regen, 'j', onDemand(startup), 150);
part('h', plan.pair, 'h: pair', onDemand(pairMeasured), 600, true);
part('bench', plan.bench, 'bench', benchStore, 600, true);

const collect = () => {
  for (const p of parts) {
    report.push(...(p.report ?? []));
    if (p.failed) fail(p.failed);
  }
};

// A part in a process of its own, with a server, a site, a log and profiles of its own.
async function inProcess(p, i) {
  const work = join(plan.work, `part${i}`), site = join(work, 'site');
  mkdirSync(work);
  cpSync(plan.site, site, { recursive: true, verbatimSymlinks: true });
  const port = Number(execFileSync('python3', [join(here, 'free_port.py')], { encoding: 'utf8' }));
  writeFileSync(join(work, 'plan.json'), JSON.stringify({ ...plan, work, site, port, base: `http://127.0.0.1:${port}/`, log: join(work, 'http.log'), part: p.name }));
  const t0 = Date.now();
  const child = spawn(process.execPath, [fileURLToPath(import.meta.url), join(work, 'plan.json')], { stdio: ['ignore', 'pipe', 'inherit'] });
  let ended;
  running.set(child, new Promise((r) => (ended = r)));
  let out = '';
  child.stdout.on('data', (d) => (out += d));
  const code = await new Promise((r) => child.once('close', r));
  progress(`${p.name}: ${code === 0 ? 'ok' : `exit code ${code}`}, ${((Date.now() - t0) / 1000).toFixed(0)} s`);
  rmSync(work, { recursive: true, force: true });
  const lines = out.trimEnd().split('\n'), last = lines.pop();
  p.report = lines;
  if (code !== 0 || last !== 'ok') p.failed = `${p.name}: ${last || 'no report'} (exit code ${code})`;
  running.delete(child);
  ended();
}

try {
  if (plan.part !== undefined) {
    const p = parts.find((p) => p.name === plan.part);
    if (!p) throw new Error(`no part ${plan.part}`);
    await p.run();
  } else if (plan.jobs > 1) {
    // The longest ones first; then, one by one, those that are measured.
    const queue = parts.map((p, i) => [p, i]).filter(([p]) => !p.alone).sort(([a], [b]) => b.cost - a.cost);
    // On a busy machine (other tests, other worktrees) four at a time: with more,
    // everything is slower and checks time out; with fewer, on a machine that others keep
    // busy, the run takes most of an hour.
    const busy = () => running.size >= 4 && loadavg()[0] > 1.5 * availableParallelism();
    const worker = async (_, i) => {
      await sleep(1000 * i);
      while (queue.length && !stopping) {
        if (busy()) await sleep(3000);
        else await inProcess(...queue.shift());
      }
    };
    await Promise.all(Array.from({ length: plan.jobs }, worker));
    for (const [i, p] of parts.entries()) if (p.alone && !stopping) await inProcess(p, i);
    if (stopping) await sleep(20000); // stop() ends the process
    collect();
  } else for (const p of parts) { progress(p.name); await p.run(); }
} catch (e) {
  fail(`exception: ${e.stack || e}`);
}
finish();
