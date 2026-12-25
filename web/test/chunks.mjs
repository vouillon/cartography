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
//      share exceeds max_far, or on any error. The chunked map is drawn with dash=0,
//      pattern=0 and offset=0 (the M6a renderer has none of them).
//  { "kind": "path", "map": "data/luxembourg.map", "cache_mb": 48, "steps": [[lon, lat, zoom], ...],
//    "fast_pan": { "from": [lon, lat], "to": [lon, lat], "zoom": 16.5, "moves": 24 } }
//      On the slow server: loads the first view, waits until settled, then follows the
//      path (one setView per step, then a short wait), checking at every step that the
//      frame is not blank (chunks drawn, all visible ones of the tier or a complete
//      fallback tier), the cache stays under its limit (unless one view needs more), no
//      error; then pans fast (no wait between moves) and checks that requests were
//      aborted. Prints the tiers, fallbacks, bytes and requests.
//  { "kind": "views", "map": ..., "params": "decoder=ocaml", "views": [[name, lon, lat, zoom], ...],
//    "frames": 20, "shots": true }
//      A fresh page per view (fast server): time to the settled frame, bytes fetched,
//      requests, chunks, draw calls, GPU time per frame (EXT_disjoint_timer_query_webgl2,
//      median of frames), CPU time to issue a frame, time to completion (bench: readPixels).
//    ("size": [w, h] for another canvas size; "params": more URL parameters)
//  { "kind": "compare", "a": [map, params], "b": [map, params], "views": [...], "exact": true, "max_far": 0.001,
//    "shots": true, "shot_prefix": "..." }
//      Any two (map, URL parameters) pairs at the same views: with exact, every pixel must
//      be equal (the same map decoded by the Rust and the OCaml decoders); else a pixel
//      comparison as for equivalence, failing when the share of pixels differing far
//      from an edge exceeds max_far (when given).
//  { "kind": "tiers", "map": ..., "full": 3, "views": [[name, lon, lat, zoom, tier], ...] }
//      A coarse tier against the full data at the same view (measured, no threshold).
//  { "kind": "dashes", "map": ..., "view": [lon, lat], "path": [[lon, lat], ...], "colour": [r, g, b],
//    "cases": [{ "zoom": 17, "period_px": 16.2, "fraction": 0.7, "width_px": 3.2 }, ...],
//    "min_widths": 2.5, "dprs": [1, 2.625] }
//      A known dashed line (a track) along a path of lon/lat points following it, at each
//      zoom of the cases: drawn solid (dash=0), the line's colour must be found within 4
//      pixels of the path at 90% of its samples (else the data moved: update the path);
//      dashed, the samples must alternate between dash and gap: the dashes' share of
//      the line within 0.15 of the case's fraction, the mean distance between dash starts
//      within 25% of the period (in device pixels: dpr times the case's period_px, CSS
//      pixels at the zoom's integer zoom, times 2^(zoom - round zoom)), no dash or gap
//      longer than twice its nominal length; with min_widths, every dash (but the two
//      cut by the path's ends) at least min_widths times the stroke's width_px (CSS
//      pixels at the zoom) long, less a pixel of antialiasing.
//  { "kind": "patterns", "map": ..., "views": [[lon, lat], ...], "colour": [r, g, b], "alpha": 0.45,
//    "angle": 45, "spacing_px": 8, "share": 0.125, "zooms": [16, 17.4], "dprs": [1, 2.625], "pan_px": 40,
//    "min_plain": 0.5 }
//      A hatched area (Map_pack.pattern, Pattern) at a view inside it, the one of the
//      views whose window around the centre (100 x 100 CSS pixels) is the most plain with
//      pattern=0 (its pixels within 12 of their most common colour, the fill under the
//      pattern: at least min_plain of them, else the data moved, update the views); on
//      those pixels only (not the tracks across the area), with patterns, each pixel's
//      coverage (its distance from the fill over that of the pattern's colour blended at
//      full coverage) gives the pattern's share (within 30% of share) and, along the
//      hatch's normal, its period (the median spacing of its rising edges: within 10% of dpr * spacing_px *
//      2^(zoom - round zoom)); then a page panned by pan_px CSS pixels east must show the
//      same coverage shifted by pan_px * dpr device pixels (mean difference under 0.04):
//      anchored on the ground, not on the screen. Without the paper grain (grain=0), which
//      pattern=0 takes off too: it would count as coverage.
//  { "kind": "offsets", "map": ..., "lines": [{ "name": ..., "view": [lon, lat], "angle": deg, "sides": ["left", "right"],
//    "ref": { "metres": m, "min_px": a, "max_px": b } }], "colour": [r, g, b], "ref_k": 0.5, "px": -0.75,
//    "zooms": [...], "dprs": [...], "reach_px": 20, "tolerance_px": 0.5, "centre_px": 0.5 }
//      Strokes beside their line (Map_pack.offset: cycle lanes): at each view, the centre
//      a point of a straight way going angle degrees from east (counter-clockwise), the
//      pixels of the lane's colour across it, on each side, from the centre up to reach_px
//      CSS pixels: on each side in sides, their weighted centre within tolerance_px device
//      pixels of dpr * (ref_k * w + px), w the road's width (the line's ref, its metres at
//      the zoom, clamped); on a side not in sides, none (a lane on the wrong side fails).
//      With lanes on both sides, that is half the distance between them, and their middle
//      within centre_px CSS pixels of the view: the road moves a little (0.33 px at zoom
//      18) from one build of the map to another.
//  { "kind": "order", "map": ..., "view": [lon, lat, zoom], "size": [w, h], "params": ["", "chunkbudget=1"],
//    "max_early": 2, "min_labels": 8, "max_early_fresh": 2 }
//      The map of the view before its labels (chunk_loader.mli, "Fetching"), with the
//      offline store (store=1, whatever OSM_NG_STORE says) and a budget: loads the view
//      on a fresh page from the network (the store emptied), then on another fresh page
//      from the store (the index pages not loaded yet: at most max_early_fresh of its
//      label chunks read while some of its geometry is not loaded, each time); on that
//      page, empties the cache (benchmark mode, cold: the index pages stay) and loads
//      the view again from the store. At most max_early of its label chunks (at least min_labels)
//      may be read while some of its geometry is not loaded (earlyLabels); all are read,
//      and labels are shown. With labelworker=1 in the params, the worker reads the label
//      chunks: its count (earlyReads, the chunks it read while the page did not have
//      the view's geometry) on the fresh page; the reload is the page's alone (the
//      worker keeps what it read), so only the fresh page is checked.
//  { "kind": "fallback", "map": ..., "views": [[lon, lat, zoom], [lon, lat, zoom]], "modes": ["start", ...] }
//      The label worker failing (labelworker=1&labelworkerfail=MODE; "kill": the hook
//      __map.labelWorkerKill() after the first view): the page places the labels itself.
//      At the first view for start and init (the worker never places), at the second
//      for crash, silent and kill (the worker placed the first): labels drawn, the same
//      on screen as a page without the worker at that view, the fallback reported, no
//      error but the worker's own.
// "equivalence" also takes "points": [[lon, lat, [r, g, b], what, min_zoom], ...]: known
// colours that both renderers must show there (e.g. sea and land).
// Prints a report; exit 1 on failure, 2 without a browser.

import { AsyncLocalStorage } from 'node:async_hooks';
import { readFileSync, writeFileSync } from 'node:fs';
import { loadavg as osLoad } from 'node:os';
import { join } from 'node:path';
import { Cdp, evaluate, openPage, sleep, start, stop } from './cdp.mjs';

const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));
const failures = [];
const lines = new AsyncLocalStorage(); // the lines of the suite that runs
const report = { push: (l) => lines.getStore().push(l) };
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
    // dash=0, pattern=0, offset=0: the M6a renderer has no dashes (nor ornaments), nor
    // area patterns, nor strokes beside their line; nor (shadows=0, tall=0, shore=0,
    // grain=0) the shadows and heights of buildings, the shade of shores, the paper.
    const p2 = await open(cdp, plan.base, `map=${su.map}&routing=0&layering=0&labels=0&dash=0&pattern=0&offset=0&shadows=0&tall=0&shore=0&grain=0&${view}`);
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
  const errs = await errorsOf(cdp, page);
  if (errs.length) fail(`path: errors ${JSON.stringify(errs).slice(0, 400)}`);
  await page.detach();
  // Fast pan: moves with no wait; requests for chunks left behind must be aborted. On a
  // page of its own without the offline store (store=0): with it, the chunks the path
  // loaded come from the store, which no HTTP request covers (on the December 10 data
  // the pan then needs a single request, and nothing is left to abort).
  if (su.fast_pan) {
    const f = su.fast_pan;
    const pan = await open(cdp, plan.slow_base, `map=${su.map}&routing=0&cache=${su.cache_mb}&store=0&view=${f.from[0]},${f.from[1]},${f.zoom}`);
    const ps = pan.sessionId;
    if (!(await evaluate(cdp, ps, '__map.settled(120000)'))) fail('fast pan: first view not settled');
    st = await evaluate(cdp, ps, '__map.stats()');
    const a0 = st.aborted, r0 = st.requests;
    for (let i = 0; i <= f.moves; i++) {
      const t = i / f.moves;
      await evaluate(cdp, ps, `__map.setView(${f.from[0] + t * (f.to[0] - f.from[0])}, ${f.from[1] + t * (f.to[1] - f.from[1])}, ${f.zoom})`);
      await sleep(10);
    }
    await evaluate(cdp, ps, '__map.settled(120000)');
    st = await evaluate(cdp, ps, '__map.stats()');
    note(`fast pan (store=0): ${f.moves} moves, ${st.requests - r0} requests, ${st.aborted - a0} aborted; settled with tier ${st.tier} complete: ${st.complete}`);
    if (st.requests - r0 < 2) fail(`fast pan: ${st.requests - r0} requests: the pan does not exercise aborting`);
    else if (st.aborted - a0 < 1) fail('fast pan: no request aborted');
    if (!st.complete) fail('fast pan: not complete after settling');
    const pe = await errorsOf(cdp, pan);
    if (pe.length) fail(`fast pan: errors ${JSON.stringify(pe).slice(0, 400)}`);
    await pan.detach();
  }
}

async function views(cdp, su) {
  const params = su.params ? `&${su.params}` : '';
  report.push(`views: ${su.map}${params}, ${(su.size || [800, 600]).join('x')} (load ${loadavg()})`);
  const total = su.data_length;
  const rows = [];
  for (const [name, lon, lat, zoom] of su.views) {
    const [cw, ch] = su.size || [800, 600];
    const page = await open(cdp, plan.base, `map=${su.map}&routing=0${params}&hud=${su.shots ? 1 : 0}&view=${lon},${lat},${zoom}`, cw, ch);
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

async function compareAny(cdp, su) {
  report.push(`comparison: ${su.a.join(' ')} against ${su.b.join(' ')}${su.exact ? ' (pixel for pixel)' : ''}`);
  for (const [name, lon, lat, zoom] of su.views) {
    const imgs = [];
    for (const [k, [map, params]] of [su.a, su.b].entries()) {
      const page = await open(cdp, plan.base, `map=${map}&routing=0&labels=0${params ? '&' + params : ''}&hud=0&view=${lon},${lat},${zoom}`);
      if (!(await evaluate(cdp, page.sessionId, '__map.settled(120000)'))) fail(`${name} ${map} ${params}: not settled`);
      imgs.push(await canvas(cdp, page.sessionId));
      if (su.shots && plan.out) await shot(cdp, page.sessionId, `${su.shot_prefix || ''}${name}-${k === 0 ? 'a' : 'b'}`);
      const errs = await errorsOf(cdp, page);
      if (errs.length) fail(`${name} ${map} ${params}: errors ${JSON.stringify(errs).slice(0, 300)}`);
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

// A dashed line along a known path: its colour sampled every half pixel within 4 pixels
// of the path (the nearest pixel to the path of the line's colour, RGB distance at most
// 40), solid (dash=0) and dashed.
async function dashes(cdp, su) {
  const [lon, lat] = su.view;
  for (const cs of su.cases) await dashesAt(cdp, su, lon, lat, cs);
}

async function dashesAt(cdp, su, lon, lat, cs) {
  const zoom = cs.zoom;
  report.push(`dashes: ${su.map} at ${lon}, ${lat}, z ${zoom}, pattern ${cs.period_px} px, ${(100 * cs.fraction).toFixed(0)}% dash` +
    (su.min_widths ? `, dashes at least ${su.min_widths} widths of ${cs.width_px} px` : ''));
  for (const dpr of su.dprs || [1]) {
    const profiles = [];
    for (const params of ['dash=0', '']) {
      const page = await openPage(cdp, `${plan.base}?map=${su.map}&routing=0&labels=0&hud=0&${params}&view=${lon},${lat},${zoom}`,
        { width: 400, height: 300, dpr, timeout_ms: 120000 });
      if (page.state !== 'ready') { fail(`dashes z ${zoom} dpr ${dpr} ${params}: page not ready: ${page.state}`); return; }
      const s = page.sessionId;
      if (!(await evaluate(cdp, s, '__map.settled(60000)'))) fail(`dashes z ${zoom} dpr ${dpr} ${params}: not settled`);
      const img = await canvas(cdp, s);
      const pts = [];
      for (const [x, y] of su.path) pts.push((await evaluate(cdp, s, `__map.project(${x}, ${y})`)).map((v) => v * dpr));
      const errs = await errorsOf(cdp, page);
      if (errs.length) fail(`dashes z ${zoom} dpr ${dpr} ${params}: errors ${JSON.stringify(errs).slice(0, 300)}`);
      await page.detach();
      const on = (x, y) => {
        x = Math.round(x); y = Math.round(y);
        if (x < 0 || y < 0 || x >= img.w || y >= img.h) return false;
        const i = 4 * ((img.h - 1 - y) * img.w + x);
        return Math.abs(img.px[i] - su.colour[0]) + Math.abs(img.px[i + 1] - su.colour[1]) + Math.abs(img.px[i + 2] - su.colour[2]) <= 40;
      };
      const profile = [];
      for (let k = 0; k + 1 < pts.length; k++) {
        const [x0, y0] = pts[k], [x1, y1] = pts[k + 1];
        const len = Math.hypot(x1 - x0, y1 - y0), nx = -(y1 - y0) / len, ny = (x1 - x0) / len;
        for (let d = 0; d < len; d += 0.5) {
          const x = x0 + (d / len) * (x1 - x0), y = y0 + (d / len) * (y1 - y0);
          let hit = false;
          for (let o = 0; o <= 4 * dpr && !hit; o += 0.5) hit = on(x + o * nx, y + o * ny) || on(x - o * nx, y - o * ny);
          profile.push(hit);
        }
      }
      profiles.push(profile);
    }
    const [solid, dashed] = profiles;
    const share = (p) => p.filter((b) => b).length / p.length;
    // Runs of the dashed profile (in device pixels: two samples a pixel), the first and
    // last dropped (cut by the path's ends).
    const runs = [];
    for (let i = 0; i < dashed.length;) {
      let j = i;
      while (j < dashed.length && dashed[j] === dashed[i]) j++;
      runs.push([dashed[i], (j - i) / 2]);
      i = j;
    }
    const inner = runs.slice(1, -1);
    const dashLen = inner.filter(([b]) => b).map(([, n]) => n), gapLen = inner.filter(([b]) => !b).map(([, n]) => n);
    const period = dpr * cs.period_px * Math.pow(2, zoom - Math.round(zoom)), fraction = cs.fraction;
    const starts = []; let pos = runs.length ? runs[0][1] : 0;
    for (const [b, n] of runs.slice(1)) { if (b) starts.push(pos); pos += n; }
    const meanPeriod = starts.length > 1 ? (starts[starts.length - 1] - starts[0]) / (starts.length - 1) : NaN;
    const shareOn = share(dashed) / Math.max(1e-9, share(solid));
    const widthDev = dpr * cs.width_px;
    note(`z ${zoom} dpr ${dpr}: ${solid.length / 2} px of path; line found at ${(100 * share(solid)).toFixed(0)}% (solid), ${(100 * share(dashed)).toFixed(0)}% (dashed): ` +
      `dashes ${(100 * shareOn).toFixed(0)}% of the line (pattern ${(100 * fraction).toFixed(0)}%); ${dashLen.length} dashes, ` +
      `mean period ${meanPeriod.toFixed(2)} px (pattern ${period.toFixed(2)}); longest dash ${Math.max(...dashLen)} px, gap ${Math.max(...gapLen)} px; ` +
      `shortest dash ${Math.min(...dashLen)} px = ${(Math.min(...dashLen) / widthDev).toFixed(2)} widths of ${widthDev.toFixed(2)} px`);
    if (share(solid) < 0.9) { fail(`dashes z ${zoom} dpr ${dpr}: the line is not along the path (found at ${(100 * share(solid)).toFixed(0)}%): update the path`); continue; }
    if (Math.abs(shareOn - fraction) > 0.15) fail(`dashes z ${zoom} dpr ${dpr}: dashes ${(100 * shareOn).toFixed(0)}% of the line, expected ${(100 * fraction).toFixed(0)}%`);
    if (!(Math.abs(meanPeriod - period) <= 0.25 * period)) fail(`dashes z ${zoom} dpr ${dpr}: period ${meanPeriod.toFixed(2)} px, expected ${period.toFixed(2)}`);
    if (Math.max(...dashLen) > 2 * fraction * period || Math.max(...gapLen) > 2 * (1 - fraction) * period)
      fail(`dashes z ${zoom} dpr ${dpr}: a dash or gap too long (${Math.max(...dashLen)}, ${Math.max(...gapLen)} px)`);
    if (su.min_widths && !(dashLen.length >= 2 && Math.min(...dashLen) >= su.min_widths * widthDev - 1))
      fail(`dashes z ${zoom} dpr ${dpr}: a dash of ${Math.min(...dashLen)} px, under ${su.min_widths} widths of ${widthDev.toFixed(2)} px`);
  }
}

// A hatched area: share, period along the normal, and anchoring under a pan.
async function patterns(cdp, su) {
  report.push(`patterns: ${su.map}: a hatch of ${su.spacing_px} px at ${su.angle} degrees, ${(100 * su.share).toFixed(1)}% of the area`);
  for (const zoom of su.zooms)
    for (const dpr of su.dprs || [1]) {
      const W = 400, H = 300, win = 100;
      let lat, fill = null;
      const grab = async (params, clon) => {
        const page = await openPage(cdp, `${plan.base}?map=${su.map}&routing=0&labels=0&hud=0&grain=0&${params}&view=${clon},${lat},${zoom}`,
          { width: W, height: H, dpr, timeout_ms: 120000 });
        if (page.state !== 'ready') { fail(`patterns z ${zoom} dpr ${dpr} ${params}: page not ready: ${page.state}`); return null; }
        const s = page.sessionId;
        if (!(await evaluate(cdp, s, '__map.settled(60000)'))) fail(`patterns z ${zoom} dpr ${dpr} ${params}: not settled`);
        const img = await canvas(cdp, s);
        const east = await evaluate(cdp, s, `__map.unproject(${W / 2 + su.pan_px}, ${H / 2})`);
        const errs = await errorsOf(cdp, page);
        if (errs.length) fail(`patterns z ${zoom} dpr ${dpr} ${params}: errors ${JSON.stringify(errs).slice(0, 300)}`);
        await page.detach();
        // The window's pixels (device pixels, y up from the canvas's bottom); the fill
        // under the pattern: their most common colour without patterns.
        const n = Math.round(win * dpr), x0 = Math.round(img.w / 2 - n / 2), y0 = Math.round(img.h / 2 - n / 2);
        const at = (x, y) => 4 * ((y0 + y) * img.w + x0 + x);
        if (!fill) {
          const counts = new Map();
          for (let y = 0; y < n; y++)
            for (let x = 0; x < n; x++) {
              const i = at(x, y), k = (img.px[i] << 16) | (img.px[i + 1] << 8) | img.px[i + 2];
              counts.set(k, (counts.get(k) || 0) + 1);
            }
          const k = [...counts.entries()].reduce((a, b) => (b[1] > a[1] ? b : a))[0];
          fill = [(k >> 16) & 255, (k >> 8) & 255, k & 255];
        }
        const blend = fill.map((f, i) => f * (1 - su.alpha) + su.colour[i] * su.alpha);
        const full = Math.hypot(...blend.map((b, i) => b - fill[i]));
        const cov = new Float64Array(n * n), mask = new Uint8Array(n * n);
        let plain = 0;
        for (let y = 0; y < n; y++)
          for (let x = 0; x < n; x++) {
            const i = at(x, y);
            const d = Math.hypot(img.px[i] - fill[0], img.px[i + 1] - fill[1], img.px[i + 2] - fill[2]);
            if (d <= 12) { plain++; mask[y * n + x] = 1; }
            cov[y * n + x] = Math.min(1.5, d / full);
          }
        return { cov, mask, n, plain: plain / (n * n), east };
      };
      // The candidate view whose window is the most plain without patterns: the
      // measures below are on its plain pixels (the mask) only, not on the paths and
      // tracks across it.
      let best = null;
      for (const [vlon, vlat] of su.views) {
        lat = vlat; fill = null;
        const solid = await grab('pattern=0', vlon);
        if (!solid) return;
        if (!best || solid.plain > best.solid.plain) best = { solid, lon: vlon, lat: vlat, fill };
        if (solid.plain >= 0.95) break;
      }
      const { solid, lon } = best;
      lat = best.lat; fill = best.fill;
      if (solid.plain < su.min_plain) { fail(`patterns z ${zoom} dpr ${dpr}: no view with a window plain at ${(100 * su.min_plain).toFixed(0)}% without patterns (best ${(100 * solid.plain).toFixed(0)}%): update the views`); continue; }
      const a = await grab('', lon);
      const b = await grab('', solid.east[0]);
      if (!a || !b) return;
      const { cov, n } = a, mask = solid.mask;
      let sum = 0, cnt0 = 0;
      for (let k = 0; k < n * n; k++) if (mask[k]) { sum += cov[k]; cnt0++; }
      const mean = sum / cnt0;
      // Along the hatch's normal (y up), from the window's centre, both ways: the rising
      // edges on plain pixels (a gap in the mask resets), their spacing's median.
      const th = (su.angle * Math.PI) / 180, nx = -Math.sin(th), ny = Math.cos(th);
      const idx = (x, y) => Math.min(n - 1, Math.max(0, Math.round(y))) * n + Math.min(n - 1, Math.max(0, Math.round(x)));
      const starts = [];
      let prev = null;
      for (let t = -0.7 * n; t <= 0.7 * n; t += 0.25) {
        const x = n / 2 + t * nx, y = n / 2 + t * ny;
        if (x < 0 || y < 0 || x > n - 1 || y > n - 1 || !mask[idx(x, y)]) { prev = null; continue; }
        const v = cov[idx(x, y)] >= 0.5;
        if (prev === false && v) starts.push(t);
        prev = v;
      }
      const gaps = starts.slice(1).map((t, k) => t - starts[k]).sort((p, q) => p - q);
      const period = gaps.length ? gaps[Math.floor(gaps.length / 2)] : NaN;
      const expected = dpr * su.spacing_px * Math.pow(2, zoom - Math.round(zoom));
      // The panned page: b(x) = a(x + shift), on the plain pixels.
      const shift = Math.round(su.pan_px * dpr);
      let diff = 0, cnt = 0;
      for (let y = 0; y < n; y++)
        for (let x = 0; x + shift < n; x++)
          if (mask[y * n + x + shift]) { diff += Math.abs(b.cov[y * n + x] - cov[y * n + x + shift]); cnt++; }
      diff /= cnt;
      note(`z ${zoom} dpr ${dpr} at ${lon}, ${lat}: fill rgb(${fill.join(', ')}), plain at ${(100 * solid.plain).toFixed(0)}% with pattern=0; on those pixels: share ${(100 * mean).toFixed(1)}% (pattern ${(100 * su.share).toFixed(1)}%), ` +
        `${starts.length} lines crossed, period ${period.toFixed(2)} px (pattern ${expected.toFixed(2)}); panned ${su.pan_px} px: mean difference ${diff.toFixed(3)}`);
      if (!(Math.abs(mean - su.share) <= 0.3 * su.share)) fail(`patterns z ${zoom} dpr ${dpr}: share ${(100 * mean).toFixed(1)}%, expected ${(100 * su.share).toFixed(1)}%`);
      if (!(Math.abs(period - expected) <= 0.1 * expected)) fail(`patterns z ${zoom} dpr ${dpr}: period ${period.toFixed(2)} px, expected ${expected.toFixed(2)}`);
      if (!(diff < 0.04)) fail(`patterns z ${zoom} dpr ${dpr}: not anchored under a pan (mean difference ${diff.toFixed(3)})`);
    }
}

// Simplification artefacts, measured: a coarse tier against the full data (the last
// tier) at the same view, near the coarse tier's most detailed zoom.
async function offsets(cdp, su) {
  report.push(`offsets: ${su.map}: lanes ${su.ref_k} road widths ${su.px >= 0 ? '+' : ''}${su.px} px beside the road's centre`);
  const W = 400, H = 300;
  for (const ln of su.lines)
    for (const zoom of su.zooms)
      for (const dpr of su.dprs || [1]) {
        const [lon, lat] = ln.view;
        const what = `${ln.name} z ${zoom} dpr ${dpr}`;
        const page = await openPage(cdp, `${plan.base}?map=${su.map}&routing=0&labels=0&hud=0&view=${lon},${lat},${zoom}`,
          { width: W, height: H, dpr, timeout_ms: 120000 });
        if (page.state !== 'ready') { fail(`offsets ${what}: page not ready: ${page.state}`); continue; }
        const s = page.sessionId;
        if (!(await evaluate(cdp, s, '__map.settled(60000)'))) fail(`offsets ${what}: not settled`);
        const img = await canvas(cdp, s);
        const errs = await errorsOf(cdp, page);
        if (errs.length) fail(`offsets ${what}: errors ${JSON.stringify(errs).slice(0, 300)}`);
        await page.detach();
        // Across the line (its way's direction ln.angle degrees from east, counter-
        // clockwise) through the centre, every 1/4 device pixel up to reach_px CSS
        // pixels on each side, a few rows along it averaged: each sample weighted by its
        // closeness to the lane's colour; per side, the weight and its centre.
        const th = (ln.angle * Math.PI) / 180, tx = Math.cos(th), ty = Math.sin(th), nx = -ty, ny = tx;
        const cx = img.w / 2, cy = img.h / 2;
        const side = (sgn) => {
          let w = 0, wt = 0;
          for (const a of [-4, -2, 0, 2, 4])
            for (let t = 0; t <= su.reach_px * dpr; t += 0.25) {
              // Rows from the bottom (readPixels): y up is +row. The pixel containing the
              // point (pixel i covers [i, i + 1]; rounding would read half a pixel off).
              const x = Math.floor(cx + a * dpr * tx + sgn * t * nx), y = Math.floor(cy + a * dpr * ty + sgn * t * ny);
              if (x < 0 || y < 0 || x >= img.w || y >= img.h) break;
              const i = 4 * (y * img.w + x);
              const d = Math.hypot(img.px[i] - su.colour[0], img.px[i + 1] - su.colour[1], img.px[i + 2] - su.colour[2]);
              const c = Math.max(0, 1 - d / 120);
              w += c; wt += c * t;
            }
          return { w: w / 5 / 4, at: w > 0 ? wt / w : NaN };
        };
        const left = side(1), right = side(-1);
        // The road's width at the zoom (metres to pixels at the view's latitude), clamped.
        const ppm = (256 * Math.pow(2, zoom)) / (2 * Math.PI * 6378137) / Math.cos((lat * Math.PI) / 180);
        const width = Math.min(ln.ref.max_px, Math.max(ln.ref.min_px, ln.ref.metres * ppm));
        const expected = dpr * (su.ref_k * width + su.px);
        note(`${what} at ${lon}, ${lat}: road ${width.toFixed(2)} px; left ${left.at.toFixed(2)} (${left.w.toFixed(2)} px of lane), right ${right.at.toFixed(2)} (${right.w.toFixed(2)}), device px from the centre; expected ${expected.toFixed(2)} on ${ln.sides.join(' and ')}`);
        const off = ln.sides.length === 2 ? (right.at - left.at) / 2 : 0;
        if (Math.abs(off) > su.centre_px * dpr) fail(`offsets ${what}: the lanes' middle ${off.toFixed(2)} device px off the view's centre (at most ${su.centre_px * dpr})`);
        for (const [name, v] of [['left', left], ['right', right]]) {
          if (ln.sides.includes(name)) {
            if (!(v.w >= 0.5 * dpr)) fail(`offsets ${what}: no lane on the ${name} (${v.w.toFixed(2)} px)`);
            else if (!(Math.abs(v.at + (name === 'left' ? off : -off) - expected) <= su.tolerance_px)) fail(`offsets ${what}: the ${name} lane at ${v.at.toFixed(2)} device px (the middle at ${off.toFixed(2)}), expected ${expected.toFixed(2)}`);
          } else if (!(v.w < 0.1)) fail(`offsets ${what}: a lane on the ${name} (${v.w.toFixed(2)} px), expected none`);
        }
      }
}

async function tiers(cdp, su) {
  report.push(`tiers against the full data: ${su.map}`);
  for (const [name, lon, lat, zoom, tier] of su.views) {
    const imgs = [];
    for (const k of [tier, su.full]) {
      const page = await open(cdp, plan.base, `map=${su.map}&routing=0&labels=0&hud=0&tier=${k}&view=${lon},${lat},${zoom}`);
      await evaluate(cdp, page.sessionId, '__map.settled(120000)');
      imgs.push(await canvas(cdp, page.sessionId));
      if (su.shots && plan.out) await shot(cdp, page.sessionId, `${su.shot_prefix || ''}${name}-tier${k}`);
      await page.detach();
    }
    const c = compare(imgs[1], imgs[0]);
    note(`${name} (z ${zoom}): tier ${tier} against tier ${su.full}: pixels differing ${(100 * c.differ).toFixed(2)}%, far from an edge ${(100 * c.far).toFixed(2)}%`);
  }
}

// The map of the view before its label chunks: on a reload from the store, the label
// chunks (hundreds at a dense view since points of interest) went first and only tier 0
// was drawn meanwhile. The cold reload is the benchmark's (the index pages stay loaded,
// so the view's geometry is known from the start, as when the pages come before the
// chunks; a map whose label chunks are in the manifest and geometry in pages, as this
// test map, reads its label chunks first on a fresh page, while the pages load).
async function order(cdp, su) {
  const [lon, lat, zoom] = su.view;
  const [w, h] = su.size || [800, 600];
  report.push(`order: ${su.map} at ${lon}, ${lat}, z ${zoom} (${w}x${h}), the map of the view before its labels`);
  for (const params of su.params || ['']) {
    const query = `map=${su.map}&routing=0&store=1${params ? '&' + params : ''}&view=${lon},${lat},${zoom}`;
    const worker = !/labelworker=0/.test(params);
    // Fresh pages (their index pages load with the view; since the label sets' chunks
    // were merged, manifest 12, a set of fewer than 256 chunks has its records in the
    // manifest, known before the geometry's pages): from the network (the store emptied
    // first), then from the store (a new page).
    for (const from of ['network', 'store']) {
      const page = await open(cdp, plan.base, from === 'network' ? `${query}&storeclear=1` : query, w, h);
      const s = page.sessionId;
      if (!(await evaluate(cdp, s, '__map.settled(120000)'))) fail(`order ${params}: fresh page (${from}) not settled`);
      const a = await evaluate(cdp, s, '__map.stats()');
      const lw = worker ? await evaluate(cdp, s, '__map.labelWorker()') : null;
      const fresh = worker ? [lw.worker ? lw.worker.earlyReads : -1, lw.worker ? lw.worker.reads : -1] : [a.earlyLabels, a.labelReads];
      const max = su.max_early_fresh ?? su.max_early;
      note(`${params || 'default budget'}: fresh page from the ${from}: ${fresh[0]} of ${fresh[1]} label chunks read before the view's geometry was loaded` +
        (worker ? ` (by the worker; fallback ${lw.fallback})` : '') + (from === 'store' ? ` (${a.requests} HTTP requests)` : ''));
      if (worker && lw.fallback) fail(`order ${params}: the worker failed: ${lw.fallback}`);
      if (!(fresh[1] >= su.min_labels)) fail(`order ${params}: fresh page (${from}): ${fresh[1]} label chunks read (at least ${su.min_labels})`);
      if (fresh[0] > max) fail(`order ${params}: fresh page (${from}): ${fresh[0]} label chunks read before the view's geometry was loaded (at most ${max})`);
      const errs = await errorsOf(cdp, page);
      if (errs.length) fail(`order ${params}: fresh page (${from}): errors ${JSON.stringify(errs).slice(0, 400)}`);
      // The store writes what it received in the background.
      await evaluate(cdp, s, '__map.storeIdle ? __map.storeIdle() : null').catch(() => null);
      await sleep(500);
      if (from === 'network' || worker) { await page.detach(); continue; }
      // The cold reload in the same page (the page's own: the worker keeps what it read).
      await sleep(500);
      const a2 = await evaluate(cdp, s, '__map.stats()');
      await evaluate(cdp, s, `__map.bench({ name: 'order', path: [[${lon}, ${lat}, ${zoom}]], frames: 30, mode: 'cold' })`);
      if (!(await evaluate(cdp, s, '__map.settled(60000)'))) fail(`order ${params}: not settled`);
      const b = await evaluate(cdp, s, '__map.stats()');
      const ls = await evaluate(cdp, s, '__map.labelStats()');
      const reads = b.labelReads - a2.labelReads, early = b.earlyLabels - a2.earlyLabels;
      note(`${params || 'default budget'}: ${b.visible} chunks visible, ${b.labelChunks} label chunks; reloaded from the store in the same page ` +
        `(${b.requests - a2.requests} HTTP requests): ${reads} label chunks read, ${early} of them before the view's geometry was loaded; ${ls.placed} labels placed`);
      // A chunk not yet written to the store would come from the server, in another order.
      if (b.requests > a2.requests) fail(`order ${params}: ${b.requests - a2.requests} HTTP requests on the reload: not all from the store (a precondition, not the order)`);
      if (b.labelChunks < su.min_labels) fail(`order ${params}: ${b.labelChunks} label chunks in the view: the view does not exercise the order`);
      if (reads < b.labelChunks) fail(`order ${params}: ${reads} label chunks read of ${b.labelChunks}`);
      if (early > su.max_early) fail(`order ${params}: ${early} label chunks read before the view's geometry was loaded (at most ${su.max_early})`);
      if (!(ls.placed > 0)) fail(`order ${params}: no label shown`);
      if (!b.complete) fail(`order ${params}: not complete`);
      const errs2 = await errorsOf(cdp, page);
      if (errs2.length) fail(`order ${params}: errors ${JSON.stringify(errs2).slice(0, 400)}`);
      await page.detach();
    }
  }
}

// The label worker failing: the page takes over (label_layer.mli, set_remote).
async function fallback(cdp, su) {
  const [v1, v2] = su.views;
  const at = (v) => `view=${v.join(',')}`;
  report.push(`fallback: ${su.map}, the label worker failing (${su.modes.join(', ')}): the page places the labels`);
  const onScreen = `__map.labels().filter(l => l[2] >= 0 && l[3] >= 0 && l[2] < innerWidth && l[3] < innerHeight).map(l => l[0] + '|' + l[1] + '|' + Math.round(10 * l[2]) / 10 + '|' + Math.round(10 * l[3]) / 10).sort()`;
  const reference = {};
  for (const v of [v1, v2]) {
    const page = await open(cdp, plan.base, `map=${su.map}&routing=0&labelworker=0&${at(v)}`);
    await evaluate(cdp, page.sessionId, '__map.settled(60000)');
    reference[v.join(',')] = await evaluate(cdp, page.sessionId, onScreen);
    await page.detach();
  }
  for (const mode of su.modes) {
    const late = mode !== 'start' && mode !== 'init';
    const page = await open(cdp, plan.base, `map=${su.map}&routing=0&${at(v1)}${mode === 'kill' ? '' : '&labelworkerfail=' + mode}`);
    const s = page.sessionId;
    const t0 = Date.now();
    const settled1 = await evaluate(cdp, s, '__map.settled(60000)');
    const first = await evaluate(cdp, s, onScreen);
    const lw1 = await evaluate(cdp, s, '__map.labelWorker()');
    let v = v1, lw = lw1, settled = settled1;
    if (late) {
      if (lw1.fallback) fail(`fallback ${mode}: the worker failed before placing: ${lw1.fallback}`);
      if (!lw1.results) fail(`fallback ${mode}: no result from the worker at the first view`);
      if (mode === 'kill') await evaluate(cdp, s, '__map.labelWorkerKill()');
      await evaluate(cdp, s, `__map.setView(${v2.join(',')})`);
      v = v2;
      settled = await evaluate(cdp, s, '__map.settled(60000)');
      lw = await evaluate(cdp, s, '__map.labelWorker()');
    }
    const got = await evaluate(cdp, s, onScreen);
    const ref = reference[v.join(',')];
    const same = got.length === ref.length && got.every((x, i) => x === ref[i]);
    const errs = (await errorsOf(cdp, page)).filter((e) => !/label worker|label_worker\.missing|labelworkerfail|404/.test(e));
    note(`${mode}: fallback "${lw.fallback}" after ${((Date.now() - t0) / 1000).toFixed(1)} s; ${late ? `the worker's labels at the first view: ${first.length} on screen; ` : ''}` +
      `then ${got.length} on screen (${ref.length} without the worker), identical: ${same}`);
    if (!settled) fail(`fallback ${mode}: not settled`);
    if (!lw.fallback) fail(`fallback ${mode}: no fallback reported`);
    if (!got.length) fail(`fallback ${mode}: no label drawn`);
    if (late && !first.length) fail(`fallback ${mode}: no label drawn by the worker before it failed`);
    if (!same) fail(`fallback ${mode}: labels on screen differ from a page without the worker: ${got.filter((x) => !ref.includes(x)).slice(0, 3)} / ${ref.filter((x) => !got.includes(x)).slice(0, 3)}`);
    if (errs.length) fail(`fallback ${mode}: errors ${JSON.stringify(errs).slice(0, 400)}`);
    await page.detach();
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
const run = (cdp, su) => ({ equivalence, path, compare: compareAny, tiers, dashes, patterns, offsets, order, fallback })[su.kind](cdp, su);
// Two browsers at the same time (CHUNKS_BROWSERS=1: one), each suite in one of them with
// lines of its own in the report; then, alone, those that measure frames.
const reports = plan.suites.map(() => []);
const others = [];
try {
  const version = await browser.cdp.send('Browser.getVersion');
  console.log(`browser: ${version.product}, GL: ${browser.gl}, renderer: ${browser.renderer}`);
  const cdps = [browser.cdp];
  for (let i = 1; i < (plan.browsers || 1); i++) {
    const b = await start(plan, tried, browser.gl, { wait: false });
    if (!b) break;
    others.push(b);
    const cdp = new Cdp(b.ws);
    await cdp.open();
    cdps.push(cdp);
  }
  const queue = plan.suites.map((su, i) => [su, i]).filter(([su]) => su.kind !== 'views');
  await Promise.all(cdps.map(async (cdp) => {
    for (let next; (next = queue.shift()); ) await lines.run(reports[next[1]], () => run(cdp, next[0]));
  }));
  for (const [i, su] of plan.suites.entries())
    if (su.kind === 'views') results[su.name || su.map + (su.params ? ':' + su.params : '')] = await lines.run(reports[i], () => views(browser.cdp, su));
} finally {
  for (const b of [browser, ...others]) await stop(b);
}
console.log(reports.flat().join('\n'));
if (plan.results) writeFileSync(plan.results, JSON.stringify({ renderer: browser.renderer, results }, null, 2));
console.log(failures.length ? `FAILED: ${failures.length} problems` : 'ok');
process.exit(failures.length ? 1 : 0);
