// The benchmark matrix of M6c (PLAN.md) on a browser we attach to: Chrome on a phone
// through `adb forward` (web/test/phone.sh sets it up), or a desktop Chrome started with
// --remote-debugging-port (DESKTOP=1 web/test/phone.sh). Every run is a fresh tab on
// `?map=...&bench=PATH&benchmode=...&dpr=...` (the page's benchmark mode, web/bench.mli),
// whose result (window.__map.benchResult) is collected. (M6c compared fill paths with
// it; only coded triangles are left, so variants are now maps and decoders.)
//
//   node web/test/phone.mjs [--cdp 9222] [--base http://127.0.0.1:8790/] [--out DIR]
//     [--variants coded,ocaml,NAME,DIR/...]
//     [--paths lux-pan,lux-zoom,lux-mid,lux-country,lux-region,lux-city,lux-street,
//              paris-pan,paris-zoom,paris-mid,paris-city,paris-street]
//     [--dpr native,1] [--modes warm] [--reps 3] [--frames N] [--target wasm|js]
//     [--maps lux=luxembourg,paris=paris] [--emulate 412x915x2.625]
//     [--adb] [--thermal-max 0] [--thermal-wait 180] [--timeout 300] [--query K=V&...]
//
// Runs: for each mode, path and pixel ratio, `reps` rounds of every variant, the order
// rotating from round to round (A B C D, B C D A, ...), so that a drift (heat, other
// load) spreads over the variants. A variant whose map is missing on the server is
// skipped (said once). A variant: `coded` is the map <base> (from --maps by the path's
// prefix) with the Rust decoder, `ocaml` the same map with `decoder=ocaml`, any other
// NAME the map <base>-NAME (e.g. `unjoined`: a map built with --no-join-lines), and
// `DIR/` (a trailing slash) the map <base> of the directory data/DIR/, with the Rust
// decoder (e.g. `v3/`: the same maps in format 3; manifests name their chunk files
// without a directory, so a variant built under the same name lives in its own one).
// A variant may end with `?K=V&...`: parameters for its runs only (e.g. `v3/?K=V` against
// `v3/`, interleaved, for a parameter of the page).
//
// With --adb (a phone; ADB=program, default adb): before each run, the screen must be
// awake (else a wake key event), Chrome in the foreground (else the run is refused), and
// the thermal status (dumpsys thermalservice) at most --thermal-max: else it waits up to
// --thermal-wait seconds, then runs and flags the row "throttled". Device model, Android
// and Chrome versions go to the header of the table. Without --adb, the load average of
// this machine is recorded instead.
//
// --emulate WxHxDPR (desktop only): the tab gets a viewport of W x H CSS pixels at that
// pixel ratio (412x915x2.625: a Pixel 8a), so that "native" means the phone's pixels.
//
// --query K=V&...: more parameters for every run's URL (e.g. storeclear=1: the cold runs
// start with an empty offline store, which a fresh tab of the same origin keeps otherwise).
// After each run, the WebGL error flags and context loss of the page's canvases are read
// (gl_errors) and the browser's warnings and errors (CDP Log domain, where WebGL errors
// are reported) counted (browser_log); both are in runs.jsonl.
//
// Output in --out (default a new directory under /tmp): runs.tsv (one row per run,
// appended as it goes), runs.jsonl (the full results), table.md (medians over the
// rounds); the table is also printed. Exit 0, or 1 if a run failed.

import { execFileSync } from 'node:child_process';
import { appendFileSync, mkdirSync, mkdtempSync, writeFileSync } from 'node:fs';
import { loadavg, tmpdir } from 'node:os';
import { join } from 'node:path';
import { Cdp, attach, evaluate, sleep } from './cdp.mjs';

const args = process.argv.slice(2);
const opt = (name, def) => {
  const i = args.indexOf(`--${name}`);
  return i >= 0 && i + 1 < args.length ? args[i + 1] : def;
};
const flag = (name) => args.includes(`--${name}`);
const list = (s) => s.split(',').map((x) => x.trim()).filter(Boolean);

const cfg = {
  cdp: opt('cdp', '9222'),
  base: opt('base', 'http://127.0.0.1:8790/').replace(/\/?$/, '/'),
  variants: list(opt('variants', 'coded')),
  paths: list(opt('paths', 'lux-pan,lux-zoom,lux-mid,lux-country,lux-region,lux-city,lux-street,paris-pan,paris-zoom,paris-city,paris-street')),
  dprs: list(opt('dpr', 'native,1')),
  modes: list(opt('modes', 'warm')),
  reps: Number(opt('reps', '3')),
  frames: opt('frames', null),
  target: opt('target', 'wasm'),
  maps: Object.fromEntries(list(opt('maps', 'lux=luxembourg,paris=paris')).map((kv) => kv.split('='))),
  emulate: opt('emulate', null),
  adb: flag('adb'),
  thermalMax: Number(opt('thermal-max', '0')),
  thermalWait: Number(opt('thermal-wait', '180')),
  timeout: Number(opt('timeout', '300')) * 1000,
  query: opt('query', null),
  out: opt('out', null) || mkdtempSync(join(tmpdir(), 'osm-ng-phone-')),
};
mkdirSync(cfg.out, { recursive: true });
const ADB = process.env.ADB || 'adb';

// ---- The phone, through adb ----

const sh = (cmd) => execFileSync(ADB, ['shell', ...cmd.split(' ')], { encoding: 'utf8', timeout: 15000 });
const getprop = (p) => { try { return sh(`getprop ${p}`).trim(); } catch { return '?'; } };

// The thermal status: "Thermal Status: N" of dumpsys thermalservice (0 none, 1 light,
// 2 moderate, 3 severe, 4 critical, 5 emergency, 6 shutdown); -1 when unreadable.
function thermal() {
  try {
    const out = sh('dumpsys thermalservice');
    const m = out.match(/Thermal Status:\s*(-?\d+)/);
    const temps = (out.match(/Temperature\{[^}]*mType=0[^}]*\}/g) || []).slice(0, 3).map((t) => (t.match(/mValue=([\d.]+)/) || [])[1]).join('/');
    return { status: m ? Number(m[1]) : -1, raw: m ? m[0] : out.split('\n').slice(0, 2).join(' | '), cpu: temps };
  } catch (e) {
    return { status: -1, raw: `error: ${String(e.message).slice(0, 80)}`, cpu: '' };
  }
}

function phoneState() {
  try {
    const wake = (sh('dumpsys power').match(/mWakefulness=(\w+)/) || [])[1] || '?';
    const top = (sh('dumpsys activity activities').match(/ResumedActivity: ActivityRecord\{\S+ \S+ (\S+)/) || [])[1] || '?';
    return { wake, top };
  } catch (e) {
    return { wake: '?', top: `error: ${String(e.message).slice(0, 80)}` };
  }
}

const chromeInFront = (top) => /^com\.(android\.chrome|chrome\.(beta|dev|canary))\//.test(top);

// Before a run: awake, Chrome in front, not throttled. { ok, state, thermal, note }.
async function readyPhone() {
  let st = phoneState();
  if (st.wake !== 'Awake') {
    try { sh('input keyevent KEYCODE_WAKEUP'); } catch {}
    await sleep(1500);
    st = phoneState();
  }
  for (let i = 0; i < 10 && !chromeInFront(st.top); i++) {
    await sleep(2000);
    st = phoneState();
  }
  if (!chromeInFront(st.top)) return { ok: false, state: st, thermal: thermal(), note: `Chrome not in the foreground (${st.top})` };
  let th = thermal();
  const t0 = Date.now();
  while (th.status > cfg.thermalMax && Date.now() - t0 < cfg.thermalWait * 1000) {
    console.log(`  thermal status ${th.status} (${th.raw}): waiting`);
    await sleep(10000);
    th = thermal();
  }
  return { ok: true, state: st, thermal: th, note: th.status > cfg.thermalMax ? 'throttled' : '' };
}

// A new tab in front, on a blank page of the server. On Android, neither
// Target.activateTarget nor Page.bringToFront shows a tab made by Target.createTarget
// (Chrome 159: it says it is visible but gets no animation frame, and the benchmark never
// ends); a tab opened by an intent is shown.
let tabs = 0;
async function newTab() {
  if (!cfg.adb) return (await cdp.send('Target.createTarget', { url: 'about:blank' })).targetId;
  const url = `${cfg.base}icon.svg?tab=${process.pid}-${++tabs}`;
  const top = phoneState().top;
  const pkg = chromeInFront(top) ? top.split('/')[0] : 'com.android.chrome';
  sh(`am start -a android.intent.action.VIEW -d '${url}' ${pkg}`);
  for (let i = 0; i < 40; i++) {
    await sleep(250);
    const { targetInfos } = await cdp.send('Target.getTargets');
    const t = targetInfos.find((t) => t.type === 'page' && t.url === url);
    if (t) return t.targetId;
  }
  throw new Error('the tab did not open on the phone');
}

// ---- Runs ----

const variantQuery = (variant) => (variant.includes('?') ? variant.slice(variant.indexOf('?') + 1) : null);
const mapOf = (path, v) => {
  const variant = v.split('?')[0];
  const base = cfg.maps[path.split('-')[0]];
  if (!base) return null;
  if (variant.endsWith('/')) return `data/${variant}${base}.map`;
  return `data/${base}${variant === 'coded' || variant === 'ocaml' ? '' : '-' + variant}.map`;
};
const exists = new Map();
async function mapExists(m) {
  if (!exists.has(m)) {
    let ok = false;
    try { ok = (await fetch(cfg.base + m, { method: 'HEAD' })).ok; } catch {}
    exists.set(m, ok);
    if (!ok) console.log(`  (no ${cfg.base}${m}: its runs are skipped)`);
  }
  return exists.get(m);
}

let cdp;
let current = null;
for (const sig of ['SIGINT', 'SIGTERM'])
  process.on(sig, async () => {
    if (current) try { await cdp.send('Target.closeTarget', { targetId: current }); } catch {}
    process.exit(130);
  });

async function run({ mode, path, dpr, variant, round }) {
  const map = mapOf(path, variant);
  const query = [
    `map=${map}`, 'routing=0', ...(variant.split('?')[0] === 'ocaml' ? ['decoder=ocaml'] : []), `bench=${path}`, `benchmode=${mode}`, 'hud=0',
    ...(dpr === 'native' ? [] : [`dpr=${dpr}`]), ...(cfg.frames ? [`frames=${cfg.frames}`] : []),
    ...(cfg.target === 'js' ? ['target=js'] : []), ...(cfg.query ? [cfg.query] : []),
    ...(variantQuery(variant) ? [variantQuery(variant)] : []),
  ].join('&');
  const pre = cfg.adb ? await readyPhone() : { ok: true, state: {}, thermal: {}, note: '' };
  const row = { round, mode, path, dpr, variant, map, query, before: pre, load: loadavg().map((l) => l.toFixed(1)).join(' ') };
  if (!pre.ok) return { ...row, error: pre.note };
  const targetId = await newTab();
  current = targetId;
  const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
  const errors = [];
  // The browser's own warnings and errors (WebGL errors come this way, not through the
  // console API), kept apart from the page's errors.
  const log = [];
  const listener = (msg) => {
    if (msg.sessionId !== sessionId) return;
    if (msg.method === 'Log.entryAdded' && msg.params.entry.level !== 'verbose' && msg.params.entry.level !== 'info')
      log.push(`${msg.params.entry.level} ${msg.params.entry.source}: ${String(msg.params.entry.text).slice(0, 200)}`);
    if (msg.method === 'Runtime.consoleAPICalled' && msg.params.type === 'error')
      errors.push(msg.params.args.map((a) => a.value ?? a.description).join(' '));
    if (msg.method === 'Runtime.exceptionThrown') errors.push(msg.params.exceptionDetails.exception?.description || msg.params.exceptionDetails.text);
  };
  cdp.listeners.push(listener);
  let result = null, failed = null, gl = null;
  try {
    await cdp.send('Runtime.enable', {}, sessionId);
    await cdp.send('Page.enable', {}, sessionId);
    await cdp.send('Log.enable', {}, sessionId);
    if (cfg.emulate) {
      const [w, h, d] = cfg.emulate.split('x').map(Number);
      await cdp.send('Emulation.setDeviceMetricsOverride', { width: w, height: h, deviceScaleFactor: d, mobile: true }, sessionId);
    }
    try { await cdp.send('Target.activateTarget', { targetId }); } catch {}
    try { await cdp.send('Page.bringToFront', {}, sessionId); } catch {}
    await cdp.send('Page.navigate', { url: `${cfg.base}?${query}` }, sessionId);
    const t0 = Date.now();
    let drawn = !cfg.adb;
    while (Date.now() - t0 < cfg.timeout) {
      await sleep(500);
      const s = await evaluate(cdp, sessionId,
        'window.__map ? (window.__map.benchResult ? JSON.stringify(window.__map.benchResult) : (window.__map.failed || null)) : null').catch(() => null);
      if (s && s.startsWith('{')) { result = JSON.parse(s); break; }
      if (s) { failed = s; break; }
      if (!drawn && Date.now() - t0 > 10000) {
        // A tab that is not shown gets no frame: say so now, not after the timeout.
        drawn = await evaluate(cdp, sessionId,
          'new Promise((r) => { requestAnimationFrame(() => r(true)); setTimeout(() => r(false), 3000); })').catch(() => true);
        if (!drawn) { failed = 'the tab gets no animation frame: not in front on the phone?'; break; }
      }
    }
    if (!result && !failed) failed = `no result after ${cfg.timeout / 1000} s`;
    // The WebGL error flags (getContext returns the page's own context) and context loss.
    // The page's own record (__map.errors(): its checks, which consume the flags) too.
    gl = await evaluate(cdp, sessionId, `JSON.stringify({ canvases: [...document.querySelectorAll('canvas')].map((c) => {
        const g = c.getContext('webgl2'); if (!g) return null;
        const e = []; for (let k = 0, x; k < 8 && (x = g.getError()) !== 0; k++) e.push(x);
        return { errors: e, lost: g.isContextLost() }; }).filter(Boolean),
      page: window.__map && window.__map.errors ? [...window.__map.errors()] : null })`).then(JSON.parse).catch(() => null);
  } finally {
    cdp.listeners = cdp.listeners.filter((l) => l !== listener);
    try { await cdp.send('Target.closeTarget', { targetId }); } catch {}
    current = null;
  }
  const after = cfg.adb ? { thermal: thermal(), state: phoneState() } : {};
  return { ...row, after, result, errors, log, gl, error: failed };
}

// ---- Output ----

const g = (o, k) => (o && o[k] !== undefined && o[k] !== null ? o[k] : NaN);
const glErrors = (gl) => gl.canvases.reduce((n, c) => n + c.errors.length + (c.lost ? 1 : 0), 0) + (gl.page || []).length;
const f1 = (x) => (Number.isFinite(x) ? x.toFixed(1) : 'NA');
const f2 = (x) => (Number.isFinite(x) ? x.toFixed(2) : 'NA');
const columns = [
  ['round', (r) => r.round], ['mode', (r) => r.mode], ['path', (r) => r.path], ['dpr', (r) => r.dpr], ['variant', (r) => r.variant],
  ['decoder', (r) => r.result?.decoder ?? ''], ['valid', (r) => (r.result ? (r.result.valid ? 1 : 0) : '')],
  ['error', (r) => (r.error ? String(r.error).replace(/\s+/g, ' ').slice(0, 120) : '')],
  ['frames', (r) => g(r.result, 'frames')], ['refresh_ms', (r) => f2(g(r.result, 'refreshMs'))],
  ...['p50', 'p90', 'p95', 'p99', 'max'].map((p) => [`frame_${p}`, (r) => f2(g(r.result?.frameMs, p))]),
  ['dropped', (r) => g(r.result, 'dropped')],
  ...['p50', 'p95', 'max'].map((p) => [`cpu_${p}`, (r) => f2(g(r.result?.cpuMs, p))]),
  ...['p50', 'p95', 'max'].map((p) => [`gpu_${p}`, (r) => f2(g(r.result?.gpuMs, p))]),
  ['gpu_timer', (r) => r.result?.gpu ?? ''],
  ['draws_p50', (r) => g(r.result?.drawCalls, 'p50')], ['triangles_p50', (r) => g(r.result?.triangles, 'p50')],
  ['incomplete', (r) => g(r.result, 'incompleteFrames')], ['settle_ms', (r) => f1(g(r.result, 'settleMs'))],
  ['chunks', (r) => g(r.result, 'chunks')], ['read_p50', (r) => f2(g(r.result?.chunkReadMs, 'p50'))],
  ['decode_p50', (r) => f2(g(r.result?.chunkDecodeMs, 'p50'))], ['decode_p95', (r) => f2(g(r.result?.chunkDecodeMs, 'p95'))],
  ['decode_max', (r) => f2(g(r.result?.chunkDecodeMs, 'max'))], ['upload_p50', (r) => f2(g(r.result?.chunkUploadMs, 'p50'))],
  ['upload_p95', (r) => f2(g(r.result?.chunkUploadMs, 'p95'))],
  ['fetched_mb', (r) => f2(g(r.result, 'fetchedBytes') / 1048576)], ['gpu_cache_mb', (r) => f1(g(r.result, 'gpuBytesCached') / 1048576)],
  ['canvas', (r) => (r.result ? `${r.result.canvas.width}x${r.result.canvas.height}` : '')], ['dpr_actual', (r) => g(r.result, 'dpr')],
  ['build', (r) => (r.result ? `${r.result.build}/${r.result.profile}` : '')],
  ['thermal_before', (r) => r.before?.thermal?.status ?? ''], ['thermal_after', (r) => r.after?.thermal?.status ?? ''],
  ['cpu_temp_after', (r) => r.after?.thermal?.cpu ?? ''], ['note', (r) => r.before?.note ?? ''],
  ['visibility', (r) => (r.result ? `${r.result.visibilityBefore}/${r.result.visibilityAfter}` : '')],
  ['load', (r) => r.load], ['errors', (r) => (r.errors || []).length],
  ['gl_errors', (r) => (r.gl ? glErrors(r.gl) : 'NA')],
  ['browser_log', (r) => (r.log || []).length],
];
const tsv = join(cfg.out, 'runs.tsv');
writeFileSync(tsv, columns.map(([c]) => c).join('\t') + '\n');

const median = (a) => {
  const s = a.filter(Number.isFinite).sort((x, y) => x - y);
  return s.length ? (s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2) : NaN;
};

function table(rows, header) {
  const cells = new Map();
  for (const r of rows) {
    const k = [r.mode, r.path, r.dpr, r.variant].join('|');
    if (!cells.has(k)) cells.set(k, []);
    cells.get(k).push(r);
  }
  const lines = [...header, '',
    '| mode | path | dpr | variant | runs | frame p50 | p95 | p99 | max | dropped | CPU p95 | GPU p50 | GPU p95 | draws | decode p50 / max | MB fetched | GPU MB | canvas | notes |',
    '| :-- | :-- | :-- | :-- | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | :-- | :-- |'];
  for (const [k, rs] of cells) {
    const [mode, path, dpr, variant] = k.split('|');
    const ok = rs.filter((r) => r.result);
    const m = (f) => median(ok.map(f));
    const notes = [
      ...new Set(rs.flatMap((r) => [
        r.error ? `error: ${String(r.error).slice(0, 40)}` : null, r.result && !r.result.valid ? 'invalid (loaded while warm)' : null,
        r.before?.note || null, r.result && r.result.decoder !== (variant.split('?')[0] === 'ocaml' ? 'ocaml' : 'wasm') ? `decoder ${r.result.decoder}` : null,
        r.result && r.result.gpu && !r.result.gpu.startsWith('EXT') ? r.result.gpu : null, r.errors?.length ? 'console errors' : null,
        r.gl && glErrors(r.gl) ? 'WebGL errors' : null, r.log?.length ? 'browser warnings' : null,
      ].filter(Boolean))),
    ].join('; ');
    lines.push(`| ${mode} | ${path} | ${dpr} | ${variant} | ${ok.length}/${rs.length} | ${f1(m((r) => r.result.frameMs.p50))} | ${f1(m((r) => r.result.frameMs.p95))} | ` +
      `${f1(m((r) => r.result.frameMs.p99))} | ${f1(m((r) => r.result.frameMs.max))} | ${f1(m((r) => r.result.dropped))} | ${f2(m((r) => r.result.cpuMs.p95))} | ` +
      `${f2(m((r) => r.result.gpuMs.p50))} | ${f2(m((r) => r.result.gpuMs.p95))} | ${f1(m((r) => r.result.drawCalls.p50))} | ` +
      `${f2(m((r) => r.result.chunkDecodeMs.p50))} / ${f2(m((r) => r.result.chunkDecodeMs.max))} | ${f2(m((r) => r.result.fetchedBytes / 1048576))} | ` +
      `${f1(m((r) => r.result.gpuBytesCached / 1048576))} | ${ok[0] ? `${ok[0].result.canvas.width}x${ok[0].result.canvas.height}@${ok[0].result.dpr}` : ''} | ${notes} |`);
  }
  return lines.join('\n');
}

// ---- Main ----

// A connection whose close fails the calls waiting on it (else the caller hangs, and
// node exits on the unsettled await).
async function connect(timeout_ms) {
  const c = new Cdp((await attach(cfg.cdp, { timeout_ms })).ws);
  await c.open();
  c.ws.onclose = () => {
    for (const { reject } of c.pending.values()) reject(new Error('CDP connection closed'));
    c.pending.clear();
  };
  return c;
}
cdp = await connect(15000);
const version = await cdp.send('Browser.getVersion');
const header = [
  `# Benchmark matrix: ${new Date().toISOString()}`, '',
  `- browser: ${version.product} (${version.userAgent})`,
  cfg.adb ? `- device: ${getprop('ro.product.manufacturer')} ${getprop('ro.product.model')}, Android ${getprop('ro.build.version.release')} (SDK ${getprop('ro.build.version.sdk')})` : `- desktop, attached at ${cfg.cdp}; load average at start ${loadavg().map((l) => l.toFixed(1)).join(' ')}`,
  `- server: ${cfg.base}; build target ${cfg.target}; ${cfg.emulate ? `emulated viewport ${cfg.emulate}` : 'device viewport'}`,
  `- ${cfg.reps} rounds per cell, variants interleaved in rotating order; values are medians over the rounds of each run's statistic (frame times from requestAnimationFrame, ms)`,
];
console.log(header.join('\n'));
const rows = [];
let failures = 0;
try {
  matrix: for (const mode of cfg.modes)
    for (const path of cfg.paths)
      for (const dpr of cfg.dprs) {
        const variants = [];
        for (const v of cfg.variants) if (mapOf(path, v) && (await mapExists(mapOf(path, v)))) variants.push(v);
        for (let round = 0; round < cfg.reps; round++)
          for (let i = 0; i < variants.length; i++) {
            const variant = variants[(i + round) % variants.length];
            // A watchdog: a DevTools call that gets no answer fails the run instead of
            // stalling the matrix; the connection is then opened again for the next run.
            // (On the Pixel 8a the harness stopped twice on an unsettled await: once
            // unexplained, once as the phone left Chrome for the launcher and then
            // disconnected.) The limit covers the waits of readyPhone too.
            let r, stalled = false, watchdog;
            try {
              r = await Promise.race([
                run({ mode, path, dpr, variant, round }),
                new Promise((_, reject) => {
                  watchdog = setTimeout(() => { stalled = true; reject(new Error('no answer from the browser')); }, cfg.timeout + cfg.thermalWait * 1000 + 120000);
                }),
              ]);
            } catch (e) {
              r = { round, mode, path, dpr, variant, error: `harness: ${String(e.message).slice(0, 200)}` };
            } finally {
              clearTimeout(watchdog);
            }
            if (stalled) try { cdp.ws.close(); } catch {}
            let lost = false;
            if (stalled || cdp.ws.readyState !== WebSocket.OPEN) {
              console.log('  CDP connection lost: attaching again');
              try {
                cdp = await connect(30000);
                // The stalled run's tab (ours), if it is still there.
                if (current) try { await cdp.send('Target.closeTarget', { targetId: current }); } catch {}
                current = null;
              } catch (e) {
                // No browser any more (phone unplugged): the table of the runs so far.
                console.log(`  cannot attach again (${String(e.message).slice(0, 120)}): stopping`);
                lost = true;
              }
            }
            rows.push(r);
            if (r.error || !r.result) failures++;
            appendFileSync(tsv, columns.map(([, f]) => String(f(r)).replace(/\t/g, ' ')).join('\t') + '\n');
            appendFileSync(join(cfg.out, 'runs.jsonl'), JSON.stringify(r) + '\n');
            const x = r.result;
            console.log(`${mode} ${path} dpr ${dpr} ${variant} #${round}: ` + (x
              ? `frame p50 ${f1(x.frameMs.p50)} p95 ${f1(x.frameMs.p95)} p99 ${f1(x.frameMs.p99)} max ${f1(x.frameMs.max)}, ${x.dropped} dropped, ` +
                `CPU p95 ${f2(x.cpuMs.p95)}, GPU p50 ${f2(x.gpuMs.p50)} p95 ${f2(x.gpuMs.p95)} ms, ${x.canvas.width}x${x.canvas.height}${x.valid ? '' : ' INVALID'}` +
                (r.before?.note ? ` [${r.before.note}]` : '') + (cfg.adb ? ` thermal ${r.before?.thermal?.status}->${r.after?.thermal?.status}` : ` load ${r.load}`)
              : `FAILED: ${r.error}`));
            if (lost) { failures++; break matrix; }
          }
      }
} finally {
  try { cdp.ws.close(); } catch {}
}
const md = table(rows, header);
writeFileSync(join(cfg.out, 'table.md'), md + '\n');
console.log('\n' + md + `\n\nwrote ${tsv}, ${join(cfg.out, 'runs.jsonl')}, ${join(cfg.out, 'table.md')}`);
process.exit(failures ? 1 : 0);
