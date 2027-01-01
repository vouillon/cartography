// Headless test of routing in the viewer, against the native runtime.
//
//   node route.mjs PLAN.json
//
// PLAN.json: { "base": "http://127.0.0.1:8768/", "tmp": "dir", "cch": "routing-rs/target/release/cch",
//   "data": "web/data", "out": "web/screenshots" or null, "targets": ["wasm", "js"],
//   "map": "map" (the chunked map NAME.map, default) or "pack" (the M6a pack NAME.pack),
//   "gl": ["gpu", "swiftshader"], "random": 10000,
//   "regions": [ { "name": "monaco", "view": [lon, lat, zoom], "width": 800, "height": 600,
//                  "box": [lon0, lat0, lon1, lat1],
//                  "cases": [ { "name": "...", "profile": "car", "from": [lon, lat], "to": [lon, lat],
//                               "metric": 0, "drag": { "slot": 1, "to": [lon, lat], "steps": 12 },
//                               "shot": "monaco-route-car" } ] } ] }
//
// For each target build and region: loads the page with the region's map and routing
// packs; for each case selects the profile with the page's <select> (a DOM change
// event; the previous case's route, rerouted for the new profile, must equal the
// native one), clears the route with its button, clicks the origin then the destination
// with real mouse events at the pixels of the given lon/lat, and checks the route the
// page logged (query points, snaps, cost, length, polyline size, edges) against
// `cch route` (the Rust runtime, natively) on the exact query points the page used;
// samples pixels along the native polyline (the route's colour must be under them);
// drags a marker (the destination, or the origin with "slot": 0) through intermediate
// positions (mouse events), the page rerouting at every move, and checks every logged
// route against the native one;
// then runs `random` random queries in the page through __map.routeMany (OCaml ->
// wasm) and compares every result and the checksums with the native run; checks that
// the views on the wasm memory were made once and the memory did not grow, and that
// no console or WebGL error occurred. Its timings, which nothing checks, are of 200 queries
// (plan.timings: of thousands, minutes). Screenshots of the cases with a "shot" go to
// `out`. Tries the GL modes in order (a mode is skipped when the browser does not
// start with it). Prints a report; exit code 1 on failure, 2 when no browser starts.

import { cchRoute } from './native.mjs';
import { readFileSync, writeFileSync } from 'node:fs';
import { loadavg as osLoad } from 'node:os';
import { join } from 'node:path';
import { Cdp, evaluate, openPage, sleep, start, stop } from './cdp.mjs';

const plan = JSON.parse(readFileSync(process.argv[2], 'utf8'));
const ROUTE = [138, 43, 226]; // Route_lines.route_colours
const failures = [];
const report = [];
const fail = (msg) => {
  failures.push(msg);
  report.push(`  FAIL ${msg}`);
};
const note = (msg) => report.push(`  ${msg}`);
const loadavg = () => osLoad().map((l) => l.toFixed(1)).join(' ');

// ---- The native reference ----

// With `polyline`, each route's polyline too (not for the random batches: on
// Luxembourg, 10,000 polylines would be too much text).
function native(pack, queries, polyline = true) {
  const file = join(plan.tmp, 'queries.txt');
  writeFileSync(file, queries.map((q) => q.map((v) => (v === Infinity ? 'inf' : String(v))).join(' ')).join('\n') + '\n');
  const out = cchRoute(plan.relay, [pack, file, '--polyline', polyline ? '1' : '0']).trimEnd().split('\n');
  const res = [];
  const step = polyline ? 2 : 1;
  for (let i = 0; i < out.length; i += step)
    res.push({ fields: out[i].split(' ').map(Number), polyline: polyline ? out[i + 1].split(' ').slice(1).map((w) => Math.fround(Number(w))) : null });
  return res;
}

const FIELD_NAMES = ['snap0', 'snap1', 'route', 'cost', 'length_dm', 'points', 'arcs', 'kind', 'edge0', 'seg0', 'edge1', 'seg1', 'x0', 'y0', 'x1', 'y1'];
const differences = (a, b) => FIELD_NAMES.filter((_, i) => a[i] !== b[i]).map((n) => `${n} ${a[FIELD_NAMES.indexOf(n)]} != ${b[FIELD_NAMES.indexOf(n)]}`);

// ---- Page helpers ----

const LOG_FIELDS = 21;

async function routeLog(cdp, s) {
  const flat = await evaluate(cdp, s, 'Array.from(__map.routeLog())');
  const entries = [];
  for (let i = 0; i < flat.length; i += LOG_FIELDS) entries.push(flat.slice(i, i + LOG_FIELDS));
  return entries;
}

async function mouse(cdp, s, type, x, y, extra = {}) {
  await cdp.send('Input.dispatchMouseEvent', { type, x, y, button: 'left', ...extra }, s);
}

async function click(cdp, s, [x, y]) {
  await mouse(cdp, s, 'mousePressed', x, y, { clickCount: 1, buttons: 1 });
  await mouse(cdp, s, 'mouseReleased', x, y, { clickCount: 1 });
  await sleep(50);
}

const px = async (cdp, s, [lon, lat]) => (await evaluate(cdp, s, `__map.project(${lon}, ${lat})`)).map(Math.round);
const toFrame = (cdp, s, [x, y]) => evaluate(cdp, s, `__map.screenToFrame(${x}, ${y})`);

// Compares logged routes with the native ones on the same query points.
function compareLog(pack, entries, what) {
  const ref = native(pack, entries.map((e) => [e[0], e[1], e[2], e[3], e[4], Infinity]));
  let bad = 0;
  entries.forEach((e, i) => {
    const d = differences(e.slice(5), ref[i].fields);
    if (d.length && ++bad <= 3) fail(`${what}: route ${i} differs from native: ${d.join(', ')}`);
  });
  return { ref, bad };
}

// Samples interior points of a polyline (frame coordinates) and reads the pixels under
// them; returns the share with the route colour, among those in the view and away from
// the markers. Those on the white chevrons of the route (on its colour mixed with white)
// are left out, if they are no more than a fifth.
async function routePixels(cdp, s, poly, width, height, ends) {
  const n = poly.length / 2;
  const samples = [];
  for (let k = 1; k <= 24; k++) {
    // Midpoints of segments spread along the polyline.
    const i = Math.min(n - 2, Math.floor((k * (n - 1)) / 25));
    samples.push([(poly[2 * i] + poly[2 * i + 2]) / 2, (poly[2 * i + 1] + poly[2 * i + 3]) / 2]);
  }
  const screen = await evaluate(cdp, s, `(${JSON.stringify(samples)}).map(p => __map.frameToScreen(p[0], p[1]))`);
  const keep = screen.filter(([x, y]) => x > 2 && y > 2 && x < width - 2 && y < height - 2 &&
    ends.every(([ex, ey]) => Math.hypot(ex - x, ey - y) > 14));
  if (keep.length === 0) return { share: 0, sampled: 0 };
  const colours = await evaluate(cdp, s, `__map.pixels(${JSON.stringify(keep)})`);
  const ok = colours.filter((c) => Math.abs(c[0] - ROUTE[0]) + Math.abs(c[1] - ROUTE[1]) + Math.abs(c[2] - ROUTE[2]) <= 30);
  const chevrons = colours.filter((c) => {
    const t = (c[1] - ROUTE[1]) / (255 - ROUTE[1]);
    return !ok.includes(c) && ROUTE.every((v, i) => Math.abs(c[i] - v - t * (255 - v)) <= 6);
  });
  const sampled = keep.length - (chevrons.length <= keep.length / 5 ? chevrons.length : 0);
  return { share: ok.length / sampled, sampled, colours: colours.slice(0, 3) };
}

// ---- One page: a region with a target build ----

async function region(cdp, r, target) {
  const pack = join(r.data || plan.data, `${r.name}.routing`);
  // The map: the chunked map (M6b, map=NAME.map) or the M6a pack (pack=NAME.pack).
  const map = plan.map === 'pack' ? `pack=data/${r.name}.pack` : `map=data/${r.name}.map`;
  const query = `${map}&routing=data/${r.name}.routing&view=${r.view.join(',')}` + (target === 'js' ? '&target=js' : '');
  const page = await openPage(cdp, `${plan.base}?${query}`, { width: r.width, height: r.height, timeout_ms: plan.timeout_ms || 120000 });
  const s = page.sessionId;
  report.push(`${r.name} (${target}, ${plan.map === 'pack' ? 'M6a pack' : 'chunked map'}): ${page.state} in ${page.load_ms} ms`);
  if (page.state !== 'ready') {
    fail(`${r.name} ${target}: page not ready: ${page.state}`);
    await page.detach();
    return;
  }
  if (plan.map !== 'pack' && !(await evaluate(cdp, s, '__map.settled(120000)'))) fail(`${r.name} ${target}: chunks not settled`);
  if (!(await evaluate(cdp, s, '__map.routing'))) fail(`${r.name} ${target}: routing not enabled`);
  note(await evaluate(cdp, s, '__map.routingInfo'));
  if ((await evaluate(cdp, s, '__map.routeState()')).zeroCopy !== true) fail(`${r.name} ${target}: the runtime copied sections of the pack`);
  const view0 = await evaluate(cdp, s, `__map.unproject(${r.width / 2}, ${r.height / 2})`);
  for (const c of r.cases) {
    const what = `${r.name} ${target} ${c.name}`;
    const chosen = await evaluate(cdp, s, `(() => { __map.clearRouteLog(); const sel = document.getElementById('profile');
      const o = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(c.profile)});
      sel.value = o.value; sel.dispatchEvent(new Event('change')); return __map.routeState().profile; })()`);
    if (chosen !== c.profile) fail(`${what}: profile ${chosen}`);
    // The previous case's route, rerouted for this profile by the change event.
    const switched = await routeLog(cdp, s);
    if (switched.length) {
      const { bad } = compareLog(pack, switched, `${what} profile switch`);
      if (switched.length !== 1 || switched[0][0] !== c.metric) fail(`${what}: rerouted with metrics ${switched.map((e) => e[0])}`);
      note(`${c.name}: switching to ${c.profile} rerouted the previous route: ${(switched[0][9] / 1e4).toFixed(3)} km, = native: ${bad === 0 ? 'yes' : 'NO'}`);
    }
    await evaluate(cdp, s, `document.querySelector('#routing button').click(); __map.clearRouteLog(); 0`);
    const p0 = await px(cdp, s, c.from), p1 = await px(cdp, s, c.to);
    const q0 = await toFrame(cdp, s, p0), q1 = await toFrame(cdp, s, p1);
    await click(cdp, s, p0);
    await click(cdp, s, p1);
    const log = await routeLog(cdp, s);
    if (log.length !== 1) {
      fail(`${what}: ${log.length} routes logged after two clicks`);
      continue;
    }
    const e = log[0];
    if (e[1] !== q0[0] || e[2] !== q0[1] || e[3] !== q1[0] || e[4] !== q1[1])
      fail(`${what}: query points ${e.slice(1, 5)} are not the clicked pixels' ${q0} ${q1}`);
    const { ref, bad } = compareLog(pack, log, what);
    const st = await evaluate(cdp, s, '__map.routeState()');
    if (e[7] !== 0) fail(`${what}: no route (status ${e[7]})`);
    note(`${c.name}: ${c.profile} ${(e[9] / 1e4).toFixed(3)} km, ${(e[8] / 600).toFixed(1)} min, ${e[10]} points, ${e[11]} arcs; ` +
      `= native: ${bad === 0 ? 'yes' : 'NO'}; snap ${st.snapMs.toFixed(2)} ms, route ${st.routeMs.toFixed(2)} ms (performance.now, 0.1 ms resolution)`);
    // The route's pixels.
    const ends = [await evaluate(cdp, s, `__map.frameToScreen(${e[17]}, ${e[18]})`), await evaluate(cdp, s, `__map.frameToScreen(${e[19]}, ${e[20]})`)];
    const pix = await routePixels(cdp, s, ref[0].polyline, r.width, r.height, ends);
    note(`  route colour under ${Math.round(100 * pix.share)}% of ${pix.sampled} samples of the native polyline`);
    if (pix.sampled < 5 || pix.share < 0.9) fail(`${what}: route pixels: ${JSON.stringify(pix)}`);
    if (c.shot && plan.out && target === plan.targets[0]) {
      await evaluate(cdp, s, '__map.pixelStats() && 0');
      const shot = await cdp.send('Page.captureScreenshot', { format: 'png' }, s);
      writeFileSync(join(plan.out, `${c.shot}.png`), Buffer.from(shot.data, 'base64'));
      note(`  screenshot ${join(plan.out, c.shot + '.png')}`);
    }
    // Drag the destination marker.
    if (c.drag) {
      await evaluate(cdp, s, '__map.clearRouteLog(); 0');
      const slot = c.drag.slot ?? 1;
      const start = ends[slot].map(Math.round);
      const goal = await px(cdp, s, c.drag.to);
      const view = await evaluate(cdp, s, `__map.unproject(${r.width / 2}, ${r.height / 2})`);
      await mouse(cdp, s, 'mousePressed', start[0], start[1], { clickCount: 1, buttons: 1 });
      const sent = [];
      for (let i = 1; i <= c.drag.steps; i++) {
        const p = [Math.round(start[0] + ((goal[0] - start[0]) * i) / c.drag.steps), Math.round(start[1] + ((goal[1] - start[1]) * i) / c.drag.steps)];
        sent.push(await toFrame(cdp, s, p));
        await mouse(cdp, s, 'mouseMoved', p[0], p[1], { buttons: 1 });
      }
      await mouse(cdp, s, 'mouseReleased', goal[0], goal[1], { clickCount: 1 });
      await sleep(50);
      const drag = await routeLog(cdp, s);
      const viewAfter = await evaluate(cdp, s, `__map.unproject(${r.width / 2}, ${r.height / 2})`);
      if (view[0] !== viewAfter[0] || view[1] !== viewAfter[1]) fail(`${what}: dragging the marker moved the map`);
      // The dragged slot's query point is one of the positions sent, the other is fixed.
      const [moving, fixed] = slot === 1 ? [3, 1] : [1, 3];
      const matched = drag.filter((d) => sent.some((q) => q[0] === d[moving] && q[1] === d[moving + 1]) && d[fixed] === e[fixed] && d[fixed + 1] === e[fixed + 1]);
      if (drag.length < c.drag.steps || matched.length !== drag.length)
        fail(`${what}: drag: ${drag.length} routes logged for ${c.drag.steps} moves, ${matched.length} at the moved positions`);
      const dr = compareLog(pack, drag, `${what} drag`);
      const last = drag[drag.length - 1] || [];
      note(`  drag of the ${slot === 1 ? 'destination' : 'origin'}: ${drag.length} reroutes for ${c.drag.steps} pointer moves, all = native: ${dr.bad === 0 ? 'yes' : 'NO'}; ` +
        `final ${(last[9] / 1e4).toFixed(3)} km`);
    }
  }
  const viewEnd = await evaluate(cdp, s, `__map.unproject(${r.width / 2}, ${r.height / 2})`);
  if (Math.abs(viewEnd[0] - view0[0]) > 1e-9 || Math.abs(viewEnd[1] - view0[1]) > 1e-9) fail(`${r.name} ${target}: clicks moved the map`);
  // From far, a simplified version of the route is drawn (Polyline_lod): its layers, four of
  // them, had each all its points and more. (Without cases, there is no route.)
  if (r.cases.length) {
    const from = await evaluate(cdp, s, `(async () => {
      const lines = () => { __map.bench(1); return __map.stats().segments; };
      __map.setView(${r.view[0]}, ${r.view[1]}, 9);
      await __map.settled?.(120000);
      const all = lines(), points = __map.routeState().points;
      __map.clearRoute();
      return { segments: all - lines(), points }; })()`);
    if (!(from.segments > 0 && from.segments < from.points)) fail(`${r.name} ${target}: from far, ${from.segments} segments drawn for a route of ${from.points} points`);
    note(`from far (zoom 9), the route's ${from.points} points: ${from.segments} segments drawn in its 4 layers`);
    await evaluate(cdp, s, `__map.setView(${r.view.join(', ')}); __map.settled?.(120000)`);
  }
  // Random queries through the hook.
  if (plan.random) {
    const before = await evaluate(cdp, s, '__map.routeState()');
    const [x0, y1] = await toFrame(cdp, s, await px(cdp, s, [r.box[0], r.box[1]]));
    const [x1, y0] = await toFrame(cdp, s, await px(cdp, s, [r.box[2], r.box[3]]));
    let seed = 2463534242;
    const rnd = () => { seed ^= seed << 13; seed >>>= 0; seed ^= seed >>> 17; seed ^= seed << 5; seed >>>= 0; return seed / 4294967296; };
    const metrics = await evaluate(cdp, s, `document.getElementById('profile').options.length`);
    const queries = [];
    for (let i = 0; i < plan.random; i++)
      queries.push([i % metrics, x0 + rnd() * (x1 - x0), Math.min(y0, y1) + rnd() * Math.abs(y1 - y0), x0 + rnd() * (x1 - x0), Math.min(y0, y1) + rnd() * Math.abs(y1 - y0), 1e300]);
    const res = await evaluate(cdp, s, `(() => { const r = __map.routeMany(${JSON.stringify(queries)}); r.results = Array.from(r.results); return r; })()`);
    const ref = native(pack, queries, false);
    let bad = 0, sumCost = 0, sumLength = 0, routes = 0;
    for (let i = 0; i < queries.length; i++) {
      const mine = res.results.slice(16 * i, 16 * i + 16);
      const d = differences(mine, ref[i].fields);
      if (d.length && ++bad <= 3) fail(`${r.name} ${target} random query ${i} ${JSON.stringify(queries[i])}: ${d.join(', ')}`);
      if (ref[i].fields[2] === 0) { routes++; sumCost += ref[i].fields[3]; sumLength += ref[i].fields[4]; }
    }
    const sums = res.sumCost === sumCost && res.sumLength === sumLength && res.routes === routes;
    if (!sums) fail(`${r.name} ${target}: checksums page ${res.routes} ${res.sumCost} ${res.sumLength}, native ${routes} ${sumCost} ${sumLength}`);
    if (res.viewsMade !== 1 || before.viewsMade !== 1) fail(`${r.name} ${target}: views made ${res.viewsMade} times`);
    if (res.memoryBytes !== before.memoryBytes) fail(`${r.name} ${target}: wasm memory grew from ${before.memoryBytes} to ${res.memoryBytes}`);
    note(`random: ${queries.length} queries (${metrics} profiles), ${res.routes} routes; every field = native: ${bad === 0 ? 'yes' : `NO (${bad})`}; ` +
      `checksums (count, sum of costs, sum of lengths) ${res.routes} ${res.sumCost} ${res.sumLength} = native: ${sums}; ` +
      `views made once: ${res.viewsMade === 1}, wasm memory ${(res.memoryBytes / 1048576).toFixed(1)} MB unchanged: ${res.memoryBytes === before.memoryBytes}`);
    const tm = await evaluate(cdp, s, `__map.routeTimings(${JSON.stringify(queries.slice(0, plan.timings ? 4000 : 200))}, 5)`);
    note(`  in-page timings (OCaml -> JS -> wasm, mean over ${tm.count} queries, each step timed as one block, min of 5 blocks; load ${loadavg()}): snap ${tm.snapUs.toFixed(1)} µs, ` +
      `CCH queries ${tm.queryUs.toFixed(1)} µs, unpack + polyline ${tm.unpackUs.toFixed(1)} µs, route ${tm.routeUs.toFixed(1)} µs; ` +
      `customise ${tm.customizeMs.map((m) => m.toFixed(1)).join(' / ')} ms (per metric, min of 5)`);
  }
  const errors = page.errors.concat(await evaluate(cdp, s, '__map.errors()'));
  if (errors.length) fail(`${r.name} ${target}: errors ${JSON.stringify(errors).slice(0, 500)}`);
  await page.detach();
}

// ---- Cell packs (M8) ----

async function waitSettled(cdp, s, logged, timeout = 120000) {
  const t0 = Date.now();
  for (;;) {
    const st = await evaluate(cdp, s, '__map.routeState()');
    if (st.pending === 0 && st.logged >= logged) return st;
    if (Date.now() - t0 > timeout) return st;
    await sleep(50);
  }
}

const kB = (b) => `${(b / 1e3).toFixed(0)} kB`;

async function cellsRegion(cdp, r, target) {
  const c = r.cells;
  const pack = join(r.data || plan.data, `${r.name}.routing`);
  // Starts on the short route's profile: only its group is fetched until the switch.
  const query = `map=data/${r.name}.map&routing=data/${r.name}.rcells&view=${c.view.join(',')}&profile=${c.short.profile}` + (target === 'js' ? '&target=js' : '');
  const page = await openPage(cdp, `${plan.base}?${query}`, { width: r.width, height: r.height, timeout_ms: plan.timeout_ms || 120000 });
  const s = page.sessionId;
  report.push(`${r.name} (cells, ${target}, strict mode): ${page.state} in ${page.load_ms} ms`);
  if (page.state !== 'ready') {
    fail(`${r.name} cells: page not ready: ${page.state}`);
    await page.detach();
    return;
  }
  if (!(await evaluate(cdp, s, '__map.settled(120000)'))) fail(`${r.name} cells: chunks not settled`);
  note(await evaluate(cdp, s, '__map.routingInfo'));
  let st = await waitSettled(cdp, s, 0);
  const onlyGroup = (st, g, what) => {
    st.cells.groups.forEach((x, i) => {
      if (i !== g && (x.skeleton || x.loaded)) fail(`${r.name} cells ${what}: group ${i} fetched while routing with group ${g}: ${JSON.stringify(st.cells.groups)}`);
    });
  };
  // The skeleton waits for the first point (no routeprefetch=1): nothing but the manifest yet.
  if (!st.cells || st.cells.loaded !== 0 || st.cells.groups.some((x) => x.skeleton))
    fail(`${r.name} cells: expected nothing loaded before the first point, got ${JSON.stringify(st.cells)}`);
  note(`start (${st.profile}): manifest only, ${kB(st.cells.fetched)}; T fetched at the first point; ${kB(st.cells.total)} of chunks; ` +
    `${st.cells.count} cells (${st.cells.groups.map(g => g.cells).join(' + ')} per group)`);
  // Short route, strict mode, clicks.
  const sh = c.short;
  await evaluate(cdp, s, `(() => { const sel = document.getElementById('profile');
    const o = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(sh.profile)});
    sel.value = o.value; sel.dispatchEvent(new Event('change')); return 0; })()`);
  await evaluate(cdp, s, `document.querySelector('#routing button').click(); __map.clearRouteLog(); 0`);
  const p0 = await px(cdp, s, sh.from), p1 = await px(cdp, s, sh.to);
  await click(cdp, s, p0);
  await click(cdp, s, p1);
  st = await waitSettled(cdp, s, 1);
  onlyGroup(st, st.cells.group, 'short route');
  if (st.cells.groups[st.cells.group].pieces > 0 && !st.cells.groups[st.cells.group].skeleton)
    fail(`${r.name} cells short: the profile's pieces not loaded after the route`);
  const log = await routeLog(cdp, s);
  if (log.length !== 1) fail(`${r.name} cells short: ${log.length} routes logged`);
  else {
    const { bad } = compareLog(pack, log, `${r.name} cells short`);
    const e = log[0];
    if (e[7] !== 0) fail(`${r.name} cells short: no route (status ${e[7]})`);
    note(`short route (strict, ${sh.profile}): ${(e[9] / 1e4).toFixed(3)} km, = native monolithic: ${bad === 0 ? 'yes' : 'NO'}; ` +
      `${st.cells.loaded} of ${st.cells.count} cells loaded, ${kB(st.cells.fetched)} fetched in ${st.cells.fetches} requests ` +
      `(${(100 * st.cells.fetched / st.cells.total).toFixed(1)}% of the chunks); last customisation ${st.cells.customCells} cells ${(st.cells.cellMs ?? 0).toFixed(1)} ms, T ${(st.cells.tMs ?? 0).toFixed(1)} ms`);
  }
  // Drag the destination.
  {
    await evaluate(cdp, s, '__map.clearRouteLog(); 0');
    const e = log[0] || [];
    const start = (await evaluate(cdp, s, `__map.frameToScreen(${e[19]}, ${e[20]})`)).map(Math.round);
    const goal = await px(cdp, s, c.drag);
    await mouse(cdp, s, 'mousePressed', start[0], start[1], { clickCount: 1, buttons: 1 });
    const steps = 8;
    for (let i = 1; i <= steps; i++) {
      const p = [Math.round(start[0] + ((goal[0] - start[0]) * i) / steps), Math.round(start[1] + ((goal[1] - start[1]) * i) / steps)];
      await mouse(cdp, s, 'mouseMoved', p[0], p[1], { buttons: 1 });
    }
    await mouse(cdp, s, 'mouseReleased', goal[0], goal[1], { clickCount: 1 });
    st = await waitSettled(cdp, s, 1);
    const drag = await routeLog(cdp, s);
    const dr = compareLog(pack, drag, `${r.name} cells drag`);
    if (drag.length === 0) fail(`${r.name} cells drag: no route logged`);
    note(`drag: ${drag.length} reroutes, all = native: ${dr.bad === 0 ? 'yes' : 'NO'}; ${st.cells.loaded} cells loaded, ${kB(st.cells.fetched)} fetched`);
  }
  // Profile switch mid-session, to a profile of another group: the route is rerouted,
  // fetching that group's T and cells only (the first group's stay loaded).
  {
    const other = sh.profile === 'car' ? 'foot' : 'car';
    const before = (await evaluate(cdp, s, '__map.routeState()')).cells;
    await evaluate(cdp, s, `(() => { __map.clearRouteLog(); const sel = document.getElementById('profile');
      const o = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(other)});
      sel.value = o.value; sel.dispatchEvent(new Event('change')); return 0; })()`);
    st = await waitSettled(cdp, s, 1);
    const sw = await routeLog(cdp, s);
    const { bad } = compareLog(pack, sw, `${r.name} cells switch`);
    if (!sw.length) fail(`${r.name} cells switch: no route logged`);
    const g0 = before.group, g1 = st.cells.group;
    if (g0 === g1) fail(`${r.name} cells switch: ${sh.profile} and ${other} in one group`);
    if (st.cells.groups[g0].loaded !== before.groups[g0].loaded) fail(`${r.name} cells switch: group ${g0} changed`);
    note(`switch ${sh.profile} -> ${other}: rerouted, = native: ${bad === 0 ? 'yes' : 'NO'}; group ${g1}: T + ${st.cells.groups[g1].loaded} cells, ` +
      `${kB(st.cells.fetched - before.fetched)} more in ${st.cells.fetches - before.fetches} requests; group ${g0} kept (${st.cells.groups[g0].loaded} cells)`);
    // Back: nothing to fetch.
    await evaluate(cdp, s, `(() => { __map.clearRouteLog(); const sel = document.getElementById('profile');
      const o = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(sh.profile)});
      sel.value = o.value; sel.dispatchEvent(new Event('change')); return 0; })()`);
    const back = await waitSettled(cdp, s, 1);
    const bk = await routeLog(cdp, s);
    const b2 = compareLog(pack, bk, `${r.name} cells switch back`);
    note(`switch back to ${sh.profile}: = native: ${b2.bad === 0 ? 'yes' : 'NO'}, ${kB(back.cells.fetched - st.cells.fetched)} fetched`);
  }
  // Long route, hybrid mode (lazy fetches while unpacking).
  {
    const ok = await evaluate(cdp, s, '__map.routeHybrid(true)');
    if (!ok) fail(`${r.name} cells: no hybrid mode`);
    await evaluate(cdp, s, `document.querySelector('#routing button').click(); __map.clearRouteLog(); 0`);
    const before = (await evaluate(cdp, s, '__map.routeState()')).cells;
    const q0 = await toFrame(cdp, s, await px(cdp, s, c.long.from));
    const q1 = await toFrame(cdp, s, await px(cdp, s, c.long.to));
    await evaluate(cdp, s, `(() => { const sel = document.getElementById('profile'); sel.value = '${c.long.metric}'; sel.dispatchEvent(new Event('change')); __map.clearRouteLog(); return 0; })()`);
    const t0 = Date.now();
    await evaluate(cdp, s, `__map.setRoute(${q0[0]}, ${q0[1]}, ${q1[0]}, ${q1[1]}) || 0`);
    st = await waitSettled(cdp, s, 1);
    const ms = Date.now() - t0;
    const lg = await routeLog(cdp, s);
    const last = lg.slice(-1);
    const { bad } = compareLog(pack, last, `${r.name} cells long`);
    if (!last.length || last[0][7] !== 0) fail(`${r.name} cells long: no route`);
    note(`long route (hybrid, metric ${c.long.metric}): ${last.length ? (last[0][9] / 1e4).toFixed(3) : '?'} km in ${ms} ms, = native monolithic: ${bad === 0 ? 'yes' : 'NO'}; ` +
      `cells ${before.loaded} -> ${st.cells.loaded} of ${st.cells.count}, fetched ${kB(st.cells.fetched - before.fetched)} more (${st.cells.fetches - before.fetches} requests)`);
    await evaluate(cdp, s, '__map.routeHybrid(false)');
  }
  // Every cell, then random queries.
  if (plan.random) {
    const t0 = Date.now();
    await evaluate(cdp, s, '__map.routeLoadAll().then(() => 0)');
    st = await evaluate(cdp, s, '__map.routeState()');
    note(`all cells: ${st.cells.loaded} of ${st.cells.count} loaded in ${Date.now() - t0} ms (fetch, load, customise), ${kB(st.cells.fetched)} fetched; ` +
      `wasm memory ${(st.memoryBytes / 1048576).toFixed(1)} MB, runtime ${(st.runtimeBytes / 1048576).toFixed(1)} MB`);
    const [x0, y1] = await toFrame(cdp, s, await px(cdp, s, [r.box[0], r.box[1]]));
    const [x1, y0] = await toFrame(cdp, s, await px(cdp, s, [r.box[2], r.box[3]]));
    let seed = 2463534242;
    const rnd = () => { seed ^= seed << 13; seed >>>= 0; seed ^= seed >>> 17; seed ^= seed << 5; seed >>>= 0; return seed / 4294967296; };
    const metrics = await evaluate(cdp, s, `document.getElementById('profile').options.length`);
    const queries = [];
    for (let i = 0; i < plan.random; i++)
      queries.push([i % metrics, x0 + rnd() * (x1 - x0), Math.min(y0, y1) + rnd() * Math.abs(y1 - y0), x0 + rnd() * (x1 - x0), Math.min(y0, y1) + rnd() * Math.abs(y1 - y0), 1e300]);
    const res = await evaluate(cdp, s, `(() => { const r = __map.routeMany(${JSON.stringify(queries)}); r.results = Array.from(r.results); return r; })()`);
    const ref = native(pack, queries, false);
    let bad = 0;
    for (let i = 0; i < queries.length; i++) {
      const d = differences(res.results.slice(16 * i, 16 * i + 16), ref[i].fields);
      if (d.length && ++bad <= 3) fail(`${r.name} cells random query ${i}: ${d.join(', ')}`);
    }
    note(`random: ${queries.length} queries, ${res.routes} routes, every field = native monolithic: ${bad === 0 ? 'yes' : `NO (${bad})`}`);
    const tm = await evaluate(cdp, s, `__map.routeTimings(${JSON.stringify(queries.slice(0, plan.timings ? 2000 : 200))}, 5)`);
    note(`  in-page timings (cells, all loaded): snap ${tm.snapUs.toFixed(1)} µs, CCH queries ${tm.queryUs.toFixed(1)} µs, unpack + polyline ${tm.unpackUs.toFixed(1)} µs ` +
      `(customisation: see the HUD figures above; here it is a no-op, every part being up to date)`);
  }
  const errors = page.errors.concat(await evaluate(cdp, s, '__map.errors()'));
  if (errors.length) fail(`${r.name} cells: errors ${JSON.stringify(errors).slice(0, 500)}`);
  await page.detach();
}

// Bytes and requests per profile, each phase on a fresh page: start (the manifest and
// the profile's T), then a short route (strict); start, then a long route (hybrid: the
// profile's defaults and the cells unpacking asks for). Figures beyond the start.
async function cellsBytes(cdp, r) {
  const c = r.cells;
  const pack = join(r.data || plan.data, `${r.name}.routing`);
  for (const profile of ['car', 'bicycle', 'foot']) {
    const query = `map=data/${r.name}.map&routing=data/${r.name}.rcells&view=${c.view.join(',')}&profile=${profile}`;
    const phase = async (ends, what) => {
      const page = await openPage(cdp, `${plan.base}?${query}`, { width: r.width, height: r.height, timeout_ms: plan.timeout_ms || 120000 });
      const s = page.sessionId;
      if (page.state !== 'ready') {
        fail(`${r.name} cells bytes ${profile} ${what}: page not ready: ${page.state}`);
        await page.detach();
        return null;
      }
      const st0 = await waitSettled(cdp, s, 0);
      const g = st0.cells.group;
      const q0 = await toFrame(cdp, s, await px(cdp, s, ends.from));
      const q1 = await toFrame(cdp, s, await px(cdp, s, ends.to));
      await evaluate(cdp, s, `__map.clearRouteLog(); __map.setRoute(${q0[0]}, ${q0[1]}, ${q1[0]}, ${q1[1]}) || 0`);
      const st = await waitSettled(cdp, s, 1);
      const lg = await routeLog(cdp, s);
      const cmp = compareLog(pack, lg.slice(-1), `${r.name} bytes ${profile} ${what}`);
      if (!lg.length || lg[lg.length - 1][7] !== 0) fail(`${r.name} bytes ${profile} ${what}: no route`);
      st.cells.groups.forEach((x, i) => {
        if (i !== g && (x.skeleton || x.loaded)) fail(`${r.name} bytes ${profile} ${what}: group ${i} fetched`);
      });
      const errors = page.errors.concat(await evaluate(cdp, s, '__map.errors()'));
      if (errors.length) fail(`${r.name} cells bytes: errors ${JSON.stringify(errors).slice(0, 500)}`);
      await page.detach();
      return { g, cells: st.cells.groups[g].cells, start: st0.cells.fetched, startReq: st0.cells.fetches, bytes: st.cells.fetched - st0.cells.fetched,
               req: st.cells.fetches - st0.cells.fetches, loaded: st.cells.groups[g].loaded, same: cmp.bad === 0, km: lg.length ? lg[lg.length - 1][9] / 1e4 : 0 };
    };
    const sh = await phase(c.short, 'short');
    const lo = await phase(c.long, 'long');
    if (!sh || !lo) continue;
    note(`bytes ${profile} (group ${sh.g}, ${sh.cells} cells): manifest ${kB(sh.start)}; ` +
      `short route (${sh.km.toFixed(2)} km) +${kB(sh.bytes)} in ${sh.req} requests, ${sh.loaded} cells, = native: ${sh.same ? 'yes' : 'NO'}; ` +
      `long route from cold start (${lo.km.toFixed(2)} km) +${kB(lo.bytes)} in ${lo.req} requests, ${lo.loaded} cells, = native: ${lo.same ? 'yes' : 'NO'}`);
  }
}

// A turn restriction in the cell pack: the car obeys it, the bicycle does not. `turn`: the
// point before the junction, the junction and the point after it, points of the roads; the
// route goes from before to after them.
async function restrictedTurn(cdp, r, target) {
  const { turn, from, to } = r.cells.restricted;
  const pack = join(r.data || plan.data, `${r.name}.routing`);
  const query = `map=data/${r.name}.map&routing=data/${r.name}.rcells&view=${turn[1].join(',')},16` + (target === 'js' ? '&target=js' : '');
  const page = await openPage(cdp, `${plan.base}?${query}&profile=car`, { width: r.width, height: r.height, timeout_ms: plan.timeout_ms || 120000 });
  const s = page.sessionId;
  const what = `${r.name} (cells, ${target}) restricted turn`;
  if (page.state !== 'ready') {
    fail(`${what}: page not ready: ${page.state}`);
    await page.detach();
    return;
  }
  await waitSettled(cdp, s, 0);
  const inFrame = (p) => evaluate(cdp, s, `(() => { const [x, y] = __map.project(${p[0]}, ${p[1]}); return __map.screenToFrame(x, y); })()`);
  const [a, v, b] = [await inFrame(turn[0]), await inFrame(turn[1]), await inFrame(turn[2])];
  const [q0, q1] = [await inFrame(from), await inFrame(to)];
  const near = (poly, i, p) => i >= 0 && 2 * i < poly.length && Math.hypot(poly[2 * i] - p[0], poly[2 * i + 1] - p[1]) < 1;
  // The page's own entry for a profile, compared with the native route; whether it turns there.
  const route = async (profile) => {
    await evaluate(cdp, s, `(() => { const sel = document.getElementById('profile');
      const o = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(profile)});
      sel.value = o.value; sel.dispatchEvent(new Event('change')); return 0; })()`);
    await evaluate(cdp, s, `__map.clearRouteLog(); __map.setRoute(${q0[0]}, ${q0[1]}, ${q1[0]}, ${q1[1]}) || 0`);
    await waitSettled(cdp, s, 1);
    const log = (await routeLog(cdp, s)).slice(-1);
    const { ref } = compareLog(pack, log, `${what}, ${profile}`);
    if (!log.length || log[0][7] !== 0) {
      fail(`${what}, ${profile}: no route`);
      return { km: 0, turns: false };
    }
    const poly = ref[0].polyline;
    const points = Array.from({ length: poly.length / 2 }, (_, i) => i);
    return {
      km: log[0][9] / 1e4,
      turns: points.some((i) => near(poly, i - 1, a) && near(poly, i, v) && near(poly, i + 1, b)),
    };
  };
  const car = await route('car');
  const bicycle = await route('bicycle');
  if (car.turns) fail(`${what}: the car makes the turn`);
  if (!bicycle.turns) fail(`${what}: the bicycle does not make the turn`);
  if (car.km <= bicycle.km) fail(`${what}: the car's route is not longer`);
  const errors = page.errors.concat(await evaluate(cdp, s, '__map.errors()'));
  if (errors.length) fail(`${what}: errors ${JSON.stringify(errors).slice(0, 500)}`);
  note(`${what}: car ${car.km.toFixed(3)} km, ${car.turns ? 'makes it' : 'does not make it'}; ` +
    `bicycle ${bicycle.km.toFixed(3)} km, ${bicycle.turns ? 'makes it' : 'does not make it'}`);
  await page.detach();
}

// The alternatives of a route: those of the native runtime, looked for once the route is
// left alone; a tap on one makes it the route, and what else ends or brings them back.
async function alternatives(cdp, r, target) {
  const c = r.alternatives;
  const what = `${r.name} (${target}) alternatives`;
  const pack = join(r.data || plan.data, `${r.name}.routing`);
  const query = `map=data/${r.name}.map&routing=data/${r.name}.${r.cells ? 'rcells' : 'routing'}&store=0&sw=0&profile=${c.profile}` + (target === 'js' ? '&target=js' : '');
  const page = await openPage(cdp, `${plan.base}?${query}`, { width: 1000, height: 700, timeout_ms: plan.timeout_ms || 120000 });
  const s = page.sessionId;
  const ev = (e) => evaluate(cdp, s, e);
  if (page.state !== 'ready') {
    fail(`${what}: page not ready: ${page.state}`);
    await page.detach();
    return;
  }
  const check = (ok, msg) => { if (!ok) fail(`${what}: ${msg}`); };
  const state = () => ev('__map.routeState()');
  const choices = () => ev('__map.routeAlternatives()');
  const selected = (l) => l.findIndex((a) => a.selected);
  // Once a search more than `n` is over; the state.
  const searched = async (n) => {
    for (let i = 0; i < 400; i++) {
      const st = await state();
      if (st.searches > n && !st.searching) return st;
      await sleep(25);
    }
    fail(`${what}: no search`);
    return state();
  };
  const set = (from, to) => ev(`__map.setRoute(${[...from, ...to].join(', ')}) || 0`);
  const profile = (name) => ev(`(() => { const sel = document.getElementById('profile');
    sel.value = Array.from(sel.options).find(o => o.textContent === ${JSON.stringify(name)}).value; sel.dispatchEvent(new Event('change')); return 0; })()`);
  // What the panel shows and the points of the GPX file saved.
  const shown = async () => ({
    text: await ev("['.route-duration', '.route-distance'].map((q) => document.querySelector(q).textContent).join(' ')"),
    gpx: await ev(`(async () => { const make = URL.createObjectURL; let b; URL.createObjectURL = (x) => { b = x; return 'data:,'; };
      Array.from(document.querySelectorAll('#route-panel .route-actions button')).at(-1).click(); URL.createObjectURL = make;
      return Array.from((await b.text()).matchAll(/<trkpt lat="([-0-9.]+)" lon="([-0-9.]+)"/g)).map((m) => [Number(m[1]), Number(m[2])]); })()`),
  });
  const screen = (xy) => ev(`(${JSON.stringify(xy)}).reduce((l, v, i, a) => (i % 2 ? l : [...l, __map.frameToScreen(v, a[i + 1])]), [])`);
  const distance = ([x, y], line) => {
    let d = Infinity;
    for (let i = 1; i < line.length; i++) {
      const [x0, y0] = line[i - 1], [dx, dy] = [line[i][0] - x0, line[i][1] - y0];
      const t = Math.max(0, Math.min(1, ((x - x0) * dx + (y - y0) * dy) / (dx * dx + dy * dy || 1)));
      d = Math.min(d, Math.hypot(x0 + t * dx - x, y0 + t * dy - y));
    }
    return d;
  };
  // A place of the map where only choice `k` passes, `off` pixels beside it.
  const placeOf = async (k, off = 0) => {
    const lines = [];
    for (const a of await choices()) lines.push(await screen(a.xy));
    for (let i = 1; i < lines[k].length; i++) {
      const [[x0, y0], [x1, y1]] = [lines[k][i - 1], lines[k][i]];
      const n = Math.hypot(x1 - x0, y1 - y0);
      if (n < 3) continue;
      const p = [(x0 + x1) / 2 - (off * (y1 - y0)) / n, (y0 + y1) / 2 + (off * (x1 - x0)) / n].map(Math.round);
      if (Math.abs(distance(p, lines[k]) - off) < 0.8 && lines.every((l, j) => j === k || distance(p, l) > 30) &&
        (await ev(`document.elementFromPoint(${p[0]}, ${p[1]})?.id`)) === 'map') return p;
    }
    fail(`${what}: no place to tap choice ${k}`);
    return [0, 0];
  };
  const tap = async ([x, y]) => {
    await mouse(cdp, s, 'mousePressed', x, y, { clickCount: 1, buttons: 1 });
    await mouse(cdp, s, 'mouseReleased', x, y, { clickCount: 1 });
    await sleep(350); // Not a double click with the next.
  };
  const card = () => ev("(() => { const e = document.getElementById('inspect-sheet'); return e.className.includes('open') || e.className.includes('visible'); })()");
  // Whether the route's colour is there, or the grey of the alternatives.
  const colourAt = async (p) => {
    const [[red, green, blue]] = await ev(`__map.pixels([[${p}]])`);
    return ROUTE.every((v, i) => Math.abs(v - [red, green, blue][i]) <= 10) ? 'route' : [150, 156, 168].every((v, i) => Math.abs(v - [red, green, blue][i]) <= 10) ? 'grey' : `${red},${green},${blue}`;
  };

  await ev(`(() => { __map.clearRouteLog();
    const [x, y] = __map.frameToScreen(${(c.from[0] + c.to[0]) / 2}, ${(c.from[1] + c.to[1]) / 2}), [lon, lat] = __map.unproject(x, y);
    __map.setView(lon, lat, ${c.zoom}); return __map.settled(120000); })()`);
  // The route first, then its alternatives.
  await set(c.from, c.to);
  for (let i = 0; i < 400 && (await state()).status === 2; i++) await sleep(10);
  const t0 = Date.now();
  await ev("document.getElementById('btn-route').click()");
  let st = await searched(0);
  check(Date.now() - t0 > 150, 'looked for at once');
  const best = await state(), first = await choices();
  const log = await routeLog(cdp, s), [e] = log;
  check(log.length === 1, 'the log has more than the route');
  const lines = [];
  {
    const file = join(plan.tmp, 'alternatives.txt');
    writeFileSync(file, `${e.slice(0, 5).join(' ')} inf\n`);
    const out = cchRoute(plan.relay, [pack, file, '--polyline', '1', '--alternatives', '2']).trimEnd().split('\n').map((l) => l.split(' '));
    for (const [i, l] of out.entries()) if (l[0] === 'a') lines.push({ cost: Number(l[1]), lengthDm: Number(l[2]), time: Number(l[5]), xy: out[i + 1].slice(1).map((v) => Math.fround(Number(v))) });
    check(lines.length === 2 && first.length === 3, `${first.length - 1} found, ${lines.length} by the native runtime`);
    check(JSON.stringify(first.slice(1).map(({ cost, lengthDm, time, xy }) => ({ cost, lengthDm, time, xy }))) === JSON.stringify(lines), 'not those of the native runtime');
    check(selected(first) === 0 && first[0].cost === e[8] && first[0].xy.length === 2 * e[10], 'the best route is not the first and selected');
  }
  note(`${what}: ${first.length - 1}, = native; ${first.map((a) => `${(a.lengthDm / 1e4).toFixed(2)} km ${(a.time / 600).toFixed(1)} min`).join(', ')}; longest call ${st.searchMs.toFixed(1)} ms`);
  if (first.length !== 3) {
    await page.detach();
    return;
  }
  // Each in turn, then the first again.
  const same = ['origin', 'destination', 'logged', 'searches'];
  const view = await ev('[__map.unproject(0, 0), __map.unproject(500, 300)]');
  const panel0 = await shown();
  for (const k of [1, 2, 0]) {
    const p = await placeOf(k), old = selected(await choices());
    const q = await placeOf(old);
    check((await colourAt(p)) === 'grey', `choice ${k} is not grey: ${await colourAt(p)}`);
    await mouse(cdp, s, 'mouseMoved', ...p, { button: 'none' });
    check((await ev("document.getElementById('map').style.cursor")) === 'pointer', 'cursor');
    await tap(p);
    st = await state();
    const now = await choices(), a = now[k], panel = await shown();
    check(selected(now) === k, `choice ${k} not selected by a tap, but ${selected(now)}`);
    check(st.cost === a.cost && Math.abs(st.time - a.time) < 1e-6 && Math.abs(st.lengthDm - a.lengthDm) < 1e-6 && st.points === a.xy.length / 2, `the route is not choice ${k}: ${JSON.stringify([st.cost, st.time, st.lengthDm, st.points])}`);
    check(JSON.stringify(now.map((x) => ({ ...x, selected: 0 }))) === JSON.stringify(first.map((x) => ({ ...x, selected: 0 }))), 'the choices changed');
    check(same.every((f) => JSON.stringify(st[f]) === JSON.stringify(best[f])), `choice ${k}: the stops, the log or the searches changed`);
    check(JSON.stringify(await ev('[__map.unproject(0, 0), __map.unproject(500, 300)]')) === JSON.stringify(view), 'the view moved');
    check(!(await card()), 'a tap opened the card of a place');
    check(panel.gpx.length === a.xy.length / 2, `choice ${k}: ${panel.gpx.length} points in the GPX file, ${a.xy.length / 2} in the route`);
    check(k === 0 ? JSON.stringify(panel) === JSON.stringify(panel0) : panel.text !== panel0.text && JSON.stringify(panel.gpx) !== JSON.stringify(panel0.gpx), `choice ${k}: the panel or the GPX file: ${panel.text}, first ${panel0.text}`);
    const [cp, cq] = [await colourAt(p), await colourAt(q)];
    check(cp === 'route' || cp.split(',').every((v, i) => Number(v) >= ROUTE[i] - 10), `choice ${k} selected has not the route's colour: ${cp}`);
    check(cq === 'grey', `the former choice ${old} is not grey: ${cq}`);
  }
  // A finger may be a little farther than the mouse.
  {
    const p = await placeOf(1, 13);
    await tap(p);
    check(selected(await choices()) === 0, 'selected by a click 13 pixels away');
    await ev("document.getElementById('inspect-sheet').querySelector('.inspect-close').click()");
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: p[0], y: p[1] }] }, s);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }, s);
    await sleep(350);
    check(selected(await choices()) === 1, 'not selected by a finger 13 pixels away');
  }
  // Another profile starts again with the best route, and so does the same one again.
  await profile(c.other);
  check((await choices()).length === 0, 'kept for another profile');
  await searched(st.searches);
  await profile(c.profile);
  st = await searched(st.searches + 1);
  check(JSON.stringify(await choices()) === JSON.stringify(first), 'not the same after a change of profile and back');
  // A third stop: none, then again the best route without it.
  await tap(await placeOf(1));
  await ev(`document.getElementById('route-add-stop').click()`);
  await tap(await placeOf(2));
  await sleep(600);
  let three = await state();
  for (let i = 0; i < 100 && three.status === 2; i++) { await sleep(50); three = await state(); }
  check(three.stops.length === 3 && three.status === 0, `adding a stop on an alternative: ${three.stops.length} stops, status ${three.status}`);
  check((await choices()).length === 0 && three.searches === st.searches, 'looked for with three stops');
  await ev("Array.from(document.querySelectorAll('.route-vias button')).at(1).click()");
  check((await state()).cost === best.cost, 'not the best route once the stop is removed');
  st = await searched(st.searches);
  check(JSON.stringify(await choices()) === JSON.stringify(first), 'not the same once the stop is removed');
  // A tap that sets a point does so on an alternative too.
  {
    const p = await placeOf(1), q = await toFrame(cdp, s, p);
    await ev("document.getElementById('route-dest').click()");
    await tap(p);
    const d = (await state()).destination;
    check(Math.hypot(d.qx - q[0], d.qy - q[1]) < 1, `a tap for the destination on an alternative set ${d.qx}, ${d.qy}, not ${q}`);
    st = await searched(st.searches);
  }
  // Dragging a marker: one search, after the last move.
  {
    const { destination: d } = await state();
    const [x, y] = (await ev(`__map.frameToScreen(${d.x}, ${d.y})`)).map(Math.round);
    await mouse(cdp, s, 'mousePressed', x, y, { clickCount: 1, buttons: 1 });
    const n = (await state()).logged;
    for (let i = 1; i <= 20; i++) await mouse(cdp, s, 'mouseMoved', x - 2 * i, y - i, { buttons: 1 });
    const during = await state();
    check(during.searches === st.searches, `${during.searches - st.searches} searches during a drag`);
    await mouse(cdp, s, 'mouseReleased', x - 40, y - 20, { clickCount: 1 });
    await searched(st.searches);
    await sleep(500);
    const after = await state();
    check(after.searches === st.searches + 1, `${after.searches - st.searches} searches after a drag`);
    note(`${what}: a drag of 20 moves: ${after.logged - n} routes, ${after.searches - st.searches} search`);
  }
  // The origin follows the user: the alternative selected is kept along it, not elsewhere.
  {
    await cdp.send('Browser.grantPermissions', { origin: new URL(plan.base).origin, permissions: ['geolocation'] });
    const go = async ([x, y]) => {
      const [longitude, latitude] = await ev(`__map.unproject(...__map.frameToScreen(${x}, ${y}))`);
      await cdp.send('Emulation.setGeolocationOverride', { latitude, longitude, accuracy: 10 }, s);
      await sleep(1000);
    };
    const [lon, lat, zoom] = await ev('[...__map.unproject(500, 350), __map.stats().zoom]');
    await set(c.from, c.to);
    st = await searched((await state()).searches);
    await go(c.from);
    await ev('__map.recenter()');
    st = await searched(st.searches);
    await ev(`(() => { __map.setView(${lon}, ${lat}, ${zoom}); return __map.settled(120000); })()`);
    await tap(await placeOf(1));
    const xy = (await choices())[1].xy, a = await state();
    check(selected(await choices()) === 1, 'not selected before moving');
    await go([xy[xy.length / 2 & ~1], xy[(xy.length / 2 & ~1) + 1]]);
    let b = await state();
    check(selected(await choices()) === 1 && b.logged === a.logged && b.searches === a.searches, 'the alternative is not kept along it');
    await go([c.from[0] + 400, c.from[1] + 400]);
    b = await state();
    check((await choices()).length === 0 && b.logged === a.logged + 1, `no other route away from it: ${b.logged - a.logged} routes`);
    check(b.searches === a.searches, 'looked for while moving');
  }
  const errors = page.errors.concat(await ev('__map.errors()'));
  if (errors.length) fail(`${what}: errors ${JSON.stringify(errors).slice(0, 500)}`);
  await page.detach();
}

// The network lost between a route and the search for its alternatives, which needs more
// cells: the route stays and nothing is said. They are found once it is back.
async function alternativesOffline(cdp, r, target) {
  const { profile, from, to } = r.alternatives.fetches;
  const what = `${r.name} (cells, ${target}) alternatives offline`;
  const query = `map=data/${r.name}.map&routing=data/${r.name}.rcells&store=0&sw=0&profile=${profile}` + (target === 'js' ? '&target=js' : '');
  const page = await openPage(cdp, `${plan.base}?${query}`, { width: r.width, height: r.height, timeout_ms: plan.timeout_ms || 120000 });
  const s = page.sessionId;
  const ev = (e) => evaluate(cdp, s, e);
  if (page.state !== 'ready') {
    fail(`${what}: page not ready: ${page.state}`);
    await page.detach();
    return;
  }
  await ev('__map.settled(120000)');
  const network = (offline) => cdp.send('Network.emulateNetworkConditions', { offline, latency: 0, downloadThroughput: -1, uploadThroughput: -1 }, s);
  await cdp.send('Network.enable', {}, s);
  // The route, then the state and the panel at once, and after the search.
  const route = (then) => ev(`(async () => {
    const wait = (ms) => new Promise((r) => setTimeout(r, ms)), look = () => ({ ...__map.routeState(), panel: document.getElementById('route-panel').innerText });
    const n = __map.routeState().searches;
    __map.setRoute(${[...from, ...to].join(', ')});
    while (__map.routeState().status === 2) await wait(5);
    if (${then}) document.getElementById('btn-route').click();
    const before = look();
    for (let i = 0; i < 400 && (before.searches > n || __map.routeState().searches === n || __map.routeState().searching); i++) await wait(25);
    return [before, look(), __map.routeAlternatives().length]; })()`);
  // The page is told to be offline from within the delay before the search.
  const waiting = route(true);
  for (let i = 0; i < 400 && (await ev('__map.routeState().status')) === 2; i++) await sleep(5);
  await network(true);
  const [before, after, found] = await waiting;
  const failed = page.errors.filter((e) => /ERR_INTERNET_DISCONNECTED/.test(e)).length;
  if (!failed) fail(`${what}: nothing was asked for`);
  if (before.searches !== 0 || after.searches !== 1 || after.searching) fail(`${what}: ${before.searches} then ${after.searches} searches`);
  if (after.status !== 0 || after.pending !== 0 || after.cost !== before.cost || after.panel !== before.panel || found)
    fail(`${what}: ${JSON.stringify([after.status, after.pending, after.cost, before.cost, found, before.panel, after.panel])}`);
  await network(false);
  const [, again, back] = await route(false);
  if (back < 2 || again.cost !== before.cost) fail(`${what}: ${back} choices once the network is back`);
  const errors = page.errors.filter((e) => !/ERR_INTERNET_DISCONNECTED/.test(e)).concat(await ev('__map.errors()'));
  if (errors.length) fail(`${what}: errors ${JSON.stringify(errors).slice(0, 500)}`);
  note(`${what}: ${failed} requests failed, the route and the panel unchanged; ${back - 1} once the network is back, +${kB(again.cells.fetched - after.cells.fetched)}`);
  await page.detach();
}

// ---- Main ----

let browser = null;
const tried = [];
for (const gl of plan.gl) {
  browser = await start(plan, tried, gl);
  if (!browser) continue;
  // A browser that starts without WebGL2 in this mode: try the next one.
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  const page = await openPage(cdp, `${plan.base}?pack=data/monaco.pack`, { width: 200, height: 150, timeout_ms: 60000 });
  await page.detach();
  if (page.state === 'ready') {
    browser.cdp = cdp;
    break;
  }
  tried.push(`${gl}: ${page.state}`);
  await stop(browser);
  browser = null;
}
if (!browser) {
  console.log(`SKIP: no headless browser with WebGL2: ${JSON.stringify(tried)}`);
  process.exit(2);
}
try {
  const version = await browser.cdp.send('Browser.getVersion');
  console.log(`browser: ${version.product} (${browser.bin}), GL: ${browser.gl}`);
  if (!plan.bytesOnly) {
    for (const target of plan.targets) for (const r of plan.regions) if (r.cases.length || plan.random) await region(browser.cdp, r, target);
    for (const target of plan.targets) for (const r of plan.regions) if (r.cells) await cellsRegion(browser.cdp, r, target);
    for (const target of plan.targets) for (const r of plan.regions) if (r.alternatives && plan.map !== 'pack') {
      await alternatives(browser.cdp, r, target);
      if (r.cells) await alternativesOffline(browser.cdp, r, target);
    }
    for (const target of plan.targets) for (const r of plan.regions) if (r.cells?.restricted) await restrictedTurn(browser.cdp, r, target);
  }
  for (const r of plan.regions) if (r.cells) await cellsBytes(browser.cdp, r);
} finally {
  await stop(browser);
}
console.log(report.join('\n'));
console.log(failures.length ? `FAILED: ${failures.length} problems` : 'ok');
process.exit(failures.length ? 1 : 0);
