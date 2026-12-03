// Headless tests and measurements of chunked maps (M6b).
//
//   node chunks.mjs PLAN.json
//
// PLAN.json: { "base": "http://127.0.0.1:8770/", "slow_base": "http://127.0.0.1:8771/" (same
//   site, served with a latency), "tmp": "dir", "out": "web/screenshots" or null,
//   "gl": ["gpu", "swiftshader"], "suites": [ ... ] }, each suite one of:
//  { "kind": "equivalence", "pack": "data/monaco.pack", "map": "data/monaco.map",
//    "views": [[name, lon, lat, zoom], ...], "max_far": 0.002 }
//      The chunked renderer (layering off: the M6a drawing order) against the M6a
//      renderer, whole canvases compared pixel by pixel: a pixel differs when its RGB
//      distance (sum of absolute differences) exceeds 24; a differing pixel is "far from
//      an edge" when the 5x5 neighbourhood is uniform in the M6a image. Fails when that
//      share exceeds max_far, or on any error.
//  { "kind": "path", "map": "data/luxembourg.map", "cache_mb": 48, "steps": [[lon, lat, zoom], ...],
//    "fast_pan": { "from": [lon, lat], "to": [lon, lat], "zoom": 16.5, "moves": 24 } }
//      On the slow server: loads the first view, waits until settled, then follows the
//      path (one setView per step, then a short wait), checking at every step that the
//      frame is not blank (chunks drawn, all visible ones of the tier or a complete
//      fallback tier), the cache stays under its limit (unless one view needs more), no
//      error; then pans fast (no wait between moves) and checks that requests were
//      aborted. Prints the tiers, fallbacks, bytes and requests.
//  { "kind": "views", "map": ..., "fill": "triangles"|"stencil", "views": [[name, lon, lat, zoom], ...],
//    "frames": 20, "shots": true }
//      A fresh page per view (fast server): time to the settled frame, bytes fetched,
//      requests, chunks, draw calls, GPU time per frame (EXT_disjoint_timer_query_webgl2,
//      median of frames), CPU time to issue a frame, time to completion (bench: readPixels).
//    ("size": [w, h] for another canvas size; "fill": "stencil-multi" for the WEBGL_multi_draw fans)
//  { "kind": "compare_fill", "maps": {"triangles": url, "stencil": url}, "views": [...], "max_far": 0.001 }
//      The two fill paths at the same views: pixel comparison as for equivalence.
//  { "kind": "compare", "a": [map, fill], "b": [map, fill], "views": [...], "exact": true, "max_far": 0.001 }
//      Any two (map, fill) pairs at the same views: with exact, every pixel must be equal
//      (the same points and the same triangles: a map built with --fill all, drawn with
//      fill=triangles and fill=triangles-coded); else as compare_fill.
//  { "kind": "tiers", "map": ..., "full": 3, "views": [[name, lon, lat, zoom, tier], ...] }
//      A coarse tier against the full data at the same view (measured, no threshold).
// "equivalence" also takes "points": [[lon, lat, [r, g, b], what, min_zoom], ...]: known
// colours that both renderers must show there (e.g. sea and land).
// Prints a report; exit 1 on failure, 2 without a browser.

import { readFileSync, writeFileSync } from 'node:fs';
import { loadavg as osLoad } from 'node:os';
import { join } from 'node:path';
import { Cdp, evaluate, openPage, sleep, start, stop } from './cdp.mjs';

const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));
const failures = [];
const report = [];
const fail = (msg) => { failures.push(msg); report.push(`  FAIL ${msg}`); };
const note = (msg) => report.push(`  ${msg}`);
const loadavg = () => osLoad().map((l) => l.toFixed(1)).join(' ');
const mb = (b) => (b / 1048576).toFixed(2);
const median = (a) => { const s = [...a].sort((x, y) => x - y); return s.length ? s[Math.floor(s.length / 2)] : NaN; };

async function open(cdp, base, query, w = 800, h = 600) {
  const page = await openPage(cdp, `${base}?${query}`, { width: w, height: h, timeout_ms: 120000 });
  if (page.state !== 'ready') fail(`${query}: page not ready: ${page.state}`);
  return page;
}

async function canvas(cdp, s) {
  const c = await evaluate(cdp, s, '__map.readCanvas()');
  return { w: c.width, h: c.height, px: Buffer.from(c.rgba, 'base64') };
}

function compare(a, b) {
  const { w, h } = a;
  let differ = 0, far = 0;
  const at = (img, x, y) => 4 * (y * w + x);
  const dist = (i) => Math.abs(a.px[i] - b.px[i]) + Math.abs(a.px[i + 1] - b.px[i + 1]) + Math.abs(a.px[i + 2] - b.px[i + 2]);
  for (let y = 0; y < h; y++)
    for (let x = 0; x < w; x++) {
      const i = at(a, x, y);
      if (dist(i) <= 24) continue;
      differ++;
      let uniform = true;
      for (let dy = -2; dy <= 2 && uniform; dy++)
        for (let dx = -2; dx <= 2; dx++) {
          const xx = Math.min(w - 1, Math.max(0, x + dx)), yy = Math.min(h - 1, Math.max(0, y + dy));
          const j = at(a, xx, yy);
          if (Math.abs(a.px[i] - a.px[j]) + Math.abs(a.px[i + 1] - a.px[j + 1]) + Math.abs(a.px[i + 2] - a.px[j + 2]) > 6) { uniform = false; break; }
        }
      if (uniform) far++;
    }
  return { differ: differ / (w * h), far: far / (w * h) };
}

async function shot(cdp, s, name) {
  if (!plan.out) return;
  await evaluate(cdp, s, '__map.pixelStats() && 0');
  const d = await cdp.send('Page.captureScreenshot', { format: 'png' }, s);
  writeFileSync(join(plan.out, `${name}.png`), Buffer.from(d.data, 'base64'));
  note(`  screenshot ${join(plan.out, name + '.png')}`);
}

async function errorsOf(cdp, page) {
  return page.errors.concat(await evaluate(cdp, page.sessionId, '__map.errors ? __map.errors() : []'));
}

// ---- Suites ----

async function equivalence(cdp, su) {
  report.push(`equivalence: ${su.map} (chunked, layering off) against ${su.pack} (M6a)`);
  for (const [name, lon, lat, zoom] of su.views) {
    const view = `hud=0&view=${lon},${lat},${zoom}`;
    const p1 = await open(cdp, plan.base, `pack=${su.pack}&routing=0&${view}`);
    const a = await canvas(cdp, p1.sessionId);
    const e1 = await errorsOf(cdp, p1);
    await p1.detach();
    const p2 = await open(cdp, plan.base, `map=${su.map}&routing=0&layering=0&${view}`);
    const settled = await evaluate(cdp, p2.sessionId, '__map.settled(60000)');
    await evaluate(cdp, p2.sessionId, '__map.pixelStats() && 0');
    const st = await evaluate(cdp, p2.sessionId, '__map.stats()');
    const b = await canvas(cdp, p2.sessionId);
    // Known colours (e.g. sea and land) at given places, in both renderers.
    for (const [lon, lat, rgb, what, minZoom] of su.points || []) {
      if (zoom < (minZoom ?? 0)) continue;
      const xy = await evaluate(cdp, p2.sessionId, `__map.project(${lon}, ${lat})`);
      if (xy[0] < 0 || xy[1] < 0 || xy[0] >= b.w || xy[1] >= b.h) continue;
      for (const [img, who] of [[a, 'M6a'], [b, 'chunked']]) {
        const i = 4 * ((b.h - 1 - Math.floor(xy[1])) * b.w + Math.floor(xy[0]));
        const c = [img.px[i], img.px[i + 1], img.px[i + 2]];
        if (Math.abs(c[0] - rgb[0]) + Math.abs(c[1] - rgb[1]) + Math.abs(c[2] - rgb[2]) > 30)
          fail(`${name}: ${who}: ${what} at ${lon}, ${lat} is ${c}, expected ${rgb}`);
        else note(`  ${who}: ${what} at ${lon}, ${lat}: ${c}`);
      }
    }
    const e2 = await errorsOf(cdp, p2);
    await p2.detach();
    const c = compare(a, b);
    if (plan.dump) { writeFileSync(join(plan.tmp, `${name}-a.rgba`), a.px); writeFileSync(join(plan.tmp, `${name}-b.rgba`), b.px); }
    note(`${name} (z ${zoom}): tier ${st.tier}, ${st.drawnChunks} chunks, ${st.drawCalls} draw calls; pixels differing ${(100 * c.differ).toFixed(3)}%, ` +
      `of which far from an edge ${(100 * c.far).toFixed(3)}%`);
    if (!settled) fail(`${name}: not settled`);
    if (st.tier !== su.tier) fail(`${name}: tier ${st.tier}, expected ${su.tier}`);
    if (c.far > su.max_far) fail(`${name}: ${(100 * c.far).toFixed(3)}% of the pixels differ away from edges`);
    if (e1.length || e2.length) fail(`${name}: errors ${JSON.stringify(e1.concat(e2)).slice(0, 300)}`);
  }
}

async function path(cdp, su) {
  report.push(`path: ${su.map} on the slow server, cache ${su.cache_mb} MB, ${su.steps.length} steps`);
  const [lon0, lat0, z0] = su.steps[0];
  const page = await open(cdp, plan.slow_base, `map=${su.map}&routing=0&cache=${su.cache_mb}&view=${lon0},${lat0},${z0}`);
  const s = page.sessionId;
  const settled = await evaluate(cdp, s, '__map.settled(120000)');
  if (!settled) fail('path: first view not settled');
  let blank = 0, over = 0, maxCache = 0, fallbacks = 0, tiers = new Set(), minNonBg = 1;
  for (let i = 0; i < su.steps.length; i++) {
    const [lon, lat, z] = su.steps[i];
    await evaluate(cdp, s, `__map.setView(${lon}, ${lat}, ${z})`);
    await sleep(su.wait_ms ?? 60);
    const st = await evaluate(cdp, s, '__map.stats()');
    tiers.add(st.tier);
    if (st.fallback >= 0) fallbacks++;
    maxCache = Math.max(maxCache, st.cachedBytes);
    const ok = st.drawnChunks > 0 && (st.complete || st.fallback >= 0);
    if (!ok) { blank++; if (blank <= 3) fail(`path step ${i} (${lon}, ${lat}, z ${z}): blank frame: ${JSON.stringify(st)}`); }
    if (st.cachedBytes > st.limitBytes) over++;
    if (i % 8 === 0) {
      const p = await evaluate(cdp, s, '__map.pixelStats()');
      minNonBg = Math.min(minNonBg, p.nonBackground);
      if (p.nonBackground < 0.02) fail(`path step ${i}: canvas nearly blank (${p.nonBackground})`);
    }
  }
  let st = await evaluate(cdp, s, '__map.stats()');
  note(`tiers drawn ${[...tiers].sort().join(', ')}; ${fallbacks} of ${su.steps.length} steps drew a fallback tier underneath; ` +
    `blank frames ${blank}; non-background share at least ${(100 * minNonBg).toFixed(0)}%`);
  note(`cache at most ${mb(maxCache)} MB of ${mb(st.limitBytes)} (over the limit at ${over} steps); fetched ${mb(st.fetchedBytes)} MB in ` +
    `${st.requests} requests, ${st.aborted} aborted; ${st.uploads} chunks uploaded, ${(st.uploadMs / Math.max(1, st.uploads)).toFixed(2)} ms each (max ${st.uploadMaxMs.toFixed(1)})`);
  if (over) fail(`path: cache over its limit at ${over} steps`);
  if (blank) fail(`path: ${blank} blank frames`);
  // Fast pan: moves with no wait; requests for chunks left behind must be aborted.
  if (su.fast_pan) {
    const f = su.fast_pan;
    const a0 = st.aborted, r0 = st.requests;
    for (let i = 0; i <= f.moves; i++) {
      const t = i / f.moves;
      await evaluate(cdp, s, `__map.setView(${f.from[0] + t * (f.to[0] - f.from[0])}, ${f.from[1] + t * (f.to[1] - f.from[1])}, ${f.zoom})`);
      await sleep(10);
    }
    await evaluate(cdp, s, '__map.settled(120000)');
    st = await evaluate(cdp, s, '__map.stats()');
    const log = await evaluate(cdp, s, '__map.requestLog()');
    note(`fast pan: ${f.moves} moves, ${st.requests - r0} requests, ${st.aborted - a0} aborted (${log.filter((r) => r[3] === 2).length} in the log); settled with tier ${st.tier} complete: ${st.complete}`);
    if (st.aborted - a0 < 1) fail('fast pan: no request aborted');
    if (!st.complete) fail('fast pan: not complete after settling');
  }
  const errs = await errorsOf(cdp, page);
  if (errs.length) fail(`path: errors ${JSON.stringify(errs).slice(0, 400)}`);
  await page.detach();
}

async function views(cdp, su) {
  const fill = su.fill || 'triangles';
  report.push(`views: ${su.map}, ${fill} fill, ${(su.size || [800, 600]).join('x')} (load ${loadavg()})`);
  const total = su.data_length;
  const rows = [];
  for (const [name, lon, lat, zoom] of su.views) {
    const [cw, ch] = su.size || [800, 600];
    const page = await open(cdp, plan.base, `map=${su.map}&routing=0&fill=${fill}&hud=${su.shots ? 1 : 0}&view=${lon},${lat},${zoom}`, cw, ch);
    const s = page.sessionId;
    const settled = await evaluate(cdp, s, '__map.settled(120000)');
    const t = await evaluate(cdp, s, 'performance.now()');
    // stats() describes the last frame drawn: draw one with every chunk in.
    await evaluate(cdp, s, '__map.pixelStats() && 0');
    const st = await evaluate(cdp, s, '__map.stats()');
    if (!settled) fail(`${name}: not settled`);
    const frames = su.frames || 20;
    const gpu = await evaluate(cdp, s, `__map.gpuBench(${frames})`);
    const cpu = [];
    for (let k = 0; k < 5; k++) cpu.push(await evaluate(cdp, s, '(() => { const t0 = performance.now(); __map.setView(' + `${lon}, ${lat}, ${zoom}` + '); return performance.now() - t0; })()'));
    const bench = [];
    for (let k = 0; k < 3; k++) bench.push(await evaluate(cdp, s, '__map.bench(5)'));
    const r = {
      name, zoom, tier: st.tier, chunks: st.drawnChunks, requests: st.requests, fetched: st.fetchedBytes,
      share: total ? st.fetchedBytes / total : NaN, settle_ms: t, draw_calls: st.drawCalls, triangles: st.triangles, segments: st.segments,
      gpu_ms: gpu && gpu.ms ? median(gpu.ms.slice(2)) : null, gpu_disjoint: !!(gpu && gpu.disjoint),
      cpu_ms: Math.min(...cpu), bench_ms: Math.min(...bench), upload_ms: st.uploadMs / Math.max(1, st.uploads), upload_max_ms: st.uploadMaxMs,
    };
    rows.push(r);
    note(`${name} (z ${zoom}): tier ${r.tier}, ${r.chunks} chunks drawn, ${r.requests} requests, ${mb(r.fetched)} MB fetched` +
      (total ? ` (${(100 * r.share).toFixed(2)}% of ${mb(total)} MB)` : '') + `, settled at ${r.settle_ms.toFixed(0)} ms; ` +
      `${r.draw_calls} draw calls, ${r.triangles} triangles, ${r.segments} segments; GPU ${r.gpu_ms === null ? 'n/a' : r.gpu_ms.toFixed(2) + ' ms'} (median of ${frames - 2}), ` +
      `CPU to issue ${r.cpu_ms.toFixed(1)} ms (min of 5), to completion ${r.bench_ms.toFixed(1)} ms (min of 3 x mean of 5); upload ${r.upload_ms.toFixed(2)} ms/chunk (max ${r.upload_max_ms.toFixed(1)})`);
    if (su.shots) await shot(cdp, s, `${su.shot_prefix || ''}${name}`);
    const errs = await errorsOf(cdp, page);
    if (errs.length) fail(`${name}: errors ${JSON.stringify(errs).slice(0, 400)}`);
    await page.detach();
  }
  return rows;
}

async function compareFill(cdp, su) {
  report.push(`fill comparison: ${su.maps.triangles} (triangles) against ${su.maps.stencil} (stencil)`);
  for (const [name, lon, lat, zoom] of su.views) {
    const imgs = {};
    for (const fill of ['triangles', 'stencil']) {
      const page = await open(cdp, plan.base, `map=${su.maps[fill]}&routing=0&fill=${fill}&hud=0&view=${lon},${lat},${zoom}`);
      await evaluate(cdp, page.sessionId, '__map.settled(120000)');
      imgs[fill] = await canvas(cdp, page.sessionId);
      if (su.shots && plan.out) await shot(cdp, page.sessionId, `${su.shot_prefix || ''}${name}-${fill}`);
      const errs = await errorsOf(cdp, page);
      if (errs.length) fail(`${name} ${fill}: errors ${JSON.stringify(errs).slice(0, 300)}`);
      await page.detach();
    }
    const c = compare(imgs.triangles, imgs.stencil);
    note(`${name} (z ${zoom}): pixels differing ${(100 * c.differ).toFixed(3)}%, far from an edge ${(100 * c.far).toFixed(3)}%`);
    if (su.max_far !== undefined && c.far > su.max_far) fail(`${name}: fills differ away from edges: ${(100 * c.far).toFixed(3)}%`);
  }
}

async function compareAny(cdp, su) {
  report.push(`comparison: ${su.a.join(' ')} against ${su.b.join(' ')}${su.exact ? ' (pixel for pixel)' : ''}`);
  for (const [name, lon, lat, zoom] of su.views) {
    const imgs = [];
    for (const [map, fill] of [su.a, su.b]) {
      const page = await open(cdp, plan.base, `map=${map}&routing=0&fill=${fill}&hud=0&view=${lon},${lat},${zoom}`);
      await evaluate(cdp, page.sessionId, '__map.settled(120000)');
      const f = await evaluate(cdp, page.sessionId, '__map.fill');
      if (f !== fill) fail(`${name}: ${map} drew ${f}, not ${fill}`);
      imgs.push(await canvas(cdp, page.sessionId));
      const errs = await errorsOf(cdp, page);
      if (errs.length) fail(`${name} ${map} ${fill}: errors ${JSON.stringify(errs).slice(0, 300)}`);
      await page.detach();
    }
    const [x, y] = imgs;
    let equal = 0;
    for (let i = 0; i < x.px.length; i += 4) if (x.px[i] === y.px[i] && x.px[i + 1] === y.px[i + 1] && x.px[i + 2] === y.px[i + 2]) equal++;
    const unequal = x.px.length / 4 - equal;
    const c = compare(x, y);
    note(`${name} (z ${zoom}): ${unequal} pixels not equal of ${x.px.length / 4}; differing beyond AA tolerance ${(100 * c.differ).toFixed(3)}%, far from an edge ${(100 * c.far).toFixed(3)}%`);
    if (su.exact && unequal) fail(`${name}: ${unequal} pixels differ`);
    if (su.max_far !== undefined && c.far > su.max_far) fail(`${name}: differ away from edges: ${(100 * c.far).toFixed(3)}%`);
  }
}

// Simplification artefacts, measured: a coarse tier against the full data (the last
// tier) at the same view, near the coarse tier's most detailed zoom.
async function tiers(cdp, su) {
  report.push(`tiers against the full data: ${su.map}`);
  for (const [name, lon, lat, zoom, tier] of su.views) {
    const imgs = [];
    for (const k of [tier, su.full]) {
      const page = await open(cdp, plan.base, `map=${su.map}&routing=0&hud=0&tier=${k}&view=${lon},${lat},${zoom}`);
      await evaluate(cdp, page.sessionId, '__map.settled(120000)');
      imgs.push(await canvas(cdp, page.sessionId));
      if (su.shots && plan.out) await shot(cdp, page.sessionId, `${su.shot_prefix || ''}${name}-tier${k}`);
      await page.detach();
    }
    const c = compare(imgs[1], imgs[0]);
    note(`${name} (z ${zoom}): tier ${tier} against tier ${su.full}: pixels differing ${(100 * c.differ).toFixed(2)}%, far from an edge ${(100 * c.far).toFixed(2)}%`);
  }
}

// ---- Main ----

let browser = null;
const tried = [];
for (const gl of plan.gl) {
  browser = await start(plan, tried, gl);
  if (!browser) continue;
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  const page = await openPage(cdp, `${plan.base}?pack=data/monaco.pack&routing=0`, { width: 200, height: 150, timeout_ms: 60000 });
  const renderer = page.state === 'ready' ? await evaluate(cdp, page.sessionId, '__map.renderer') : null;
  await page.detach();
  if (page.state === 'ready') { browser.cdp = cdp; browser.renderer = renderer; break; }
  tried.push(`${gl}: ${page.state}`);
  await stop(browser);
  browser = null;
}
if (!browser) { console.log(`SKIP: no headless browser with WebGL2: ${JSON.stringify(tried)}`); process.exit(2); }
const results = {};
try {
  const version = await browser.cdp.send('Browser.getVersion');
  console.log(`browser: ${version.product}, GL: ${browser.gl}, renderer: ${browser.renderer}`);
  for (const su of plan.suites) {
    if (su.kind === 'equivalence') await equivalence(browser.cdp, su);
    else if (su.kind === 'path') await path(browser.cdp, su);
    else if (su.kind === 'views') results[su.name || su.map + ':' + (su.fill || 'triangles')] = await views(browser.cdp, su);
    else if (su.kind === 'compare_fill') await compareFill(browser.cdp, su);
    else if (su.kind === 'compare') await compareAny(browser.cdp, su);
    else if (su.kind === 'tiers') await tiers(browser.cdp, su);
  }
} finally {
  await stop(browser);
}
console.log(report.join('\n'));
if (plan.results) writeFileSync(plan.results, JSON.stringify({ renderer: browser.renderer, results }, null, 2));
console.log(failures.length ? `FAILED: ${failures.length} problems` : 'ok');
process.exit(failures.length ? 1 : 0);
