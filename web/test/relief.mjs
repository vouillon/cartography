// With the Liechtenstein example in web/README.md, from the repository root:
// node web/test/relief.mjs _build-web/default/web [data/another.dempack [data/reference.dempack]]
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {createHash} from 'node:crypto';
import {mkdtempSync, readFileSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {Cdp, evaluate, openPage, sleep, start, stop} from './cdp.mjs';
import {inspect} from '../../dem-rs/tests/pack-file.mjs';
import {directory, pagedRoot, pager, readLeaf, xyz} from '../dem_worker.js';

const port = process.env.PORT || '8953';
const site = process.argv[2];
const file = process.argv[3] || 'data/liechtenstein.dempack';
// Inspect the prefix only. The server supplies the real payloads to Chrome.
const {size,bytes} = inspect(join('web', file));
const {tiles, blobs, min} = directory(bytes.buffer);
const root = pagedRoot(bytes.buffer);
const work = mkdtempSync(join(tmpdir(), 'osm-ng-dem-'));
const log = join(work, 'http.log');
const server = spawn('python3', ['web/serve.py', site, '--port', port, '--log', log], {stdio: 'inherit'});
const base = 'http://127.0.0.1:' + port + '/?map=data/liechtenstein.map&routing=0&view=9.568,47.119,14.4';
const tried = [];
const requests = () => readFileSync(log, 'utf8').trim().split('\n')
  .filter(line => line.startsWith('GET /' + file + ' '));
let browser, withoutLabels;
try {
  browser = await start({}, tried);
  assert(browser, tried.join(' '));
  assert.equal(server.exitCode, null);
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  async function frame(query, online, {pan = false, zoom = false} = {}) {
    const startView = zoom ? base.replace('14.4', '11.5') : base;
    const page = await openPage(cdp, startView + query, {width: 800, height: 600, timeout_ms: 15000});
    const ev = expr => evaluate(cdp, page.sessionId, expr);
    const pixels = async () => createHash('sha256').update(await ev('__map.readCanvas().rgba')).digest('hex');
    assert.equal(page.state, 'ready', JSON.stringify(page.errors));
    assert(await ev('__map.settled(15000)'));
    if (zoom) {
      // Inspect the first frame synchronously before the worker can reply.
      const first = await ev('(__map.setView(9.568,47.119,14.4), __map.demStats())');
      assert.equal(first.fallbacks, 2);
      assert(await ev('__map.settled(15000)'));
      assert.equal(await ev('__map.demStats().fallbacks'), 0);
    }
    if (online && !query.includes('store=0')) {
      await ev('__map.storeIdle()');
      for (let i=0; i<100 && !await ev('__map.shellCached'); i++) await sleep(50);
      assert(await ev('__map.shellCached'));
    }
    const hash = await pixels();
    if (query.includes('&dem=')) {
      const {labels, gaps} = await ev('__map.demStats()');
      assert.equal(gaps, labels, 'exactly one gap per rendered number');
      if (query.includes('labels=0')) assert.equal(labels, 0);
      else assert(labels > 0, 'expected index contour numbers');
    }
    if (pan) {
      // The starting view straddles a z12 boundary. Only these two blobs
      // should be fetched, coalesced if consecutive in the archive.
      const stats = await ev('__map.demStats()');
      assert.equal(stats.visible, 2);
      assert.equal(stats.resident, 2);
      const initial = requests();
      const home = new Set();
      const first = tiles.filter(t => t.z === 12 && (t.x === 2156 || t.x === 2157) && t.y === 1438);
      const ranges = initial.map(line => {
        const [, , range, status, sent] = line.split(' ');
        assert.equal(status, '206');
        const start = Number(range.match(/^bytes=(\d+)-/)[1]);
        return [start, start + Number(sent)];
      });
      const prefix = Number(new DataView(bytes.buffer).getBigUint64(32, true));
      const expected = first.map(t => blobs[t.index]);
      const payload = ranges.filter(([start]) => start >= prefix);
      for (const {offset, len} of expected)
        assert(payload.some(([start,end]) => start <= offset && end >= offset + len));
      const total = ranges.reduce((sum,[a,b]) => sum + b - a, 0);
      const get = pager(root, async p => bytes.buffer.slice(p.offset, p.offset + p.len));
      const {pages} = await get([{z:12, left:2156, right:2158, top:1438, bottom:1439}], false, true);
      for (const p of pages) home.add(p.key);
      assert.equal(stats.pageRequests, pages.length);
      assert.equal(stats.directoryPages, pages.length);
      const probe = Math.min(262144, size);
      const openBytes = root.leaves <= probe ? probe : probe + root.leaves;
      const leafBytes = pages.reduce((sum,p) => sum + p.len, 0);
      assert.equal(total, openBytes + leafBytes + expected.reduce((sum,b) => sum + b.len, 0));
      console.log('Initial DEM bytes:', total, 'of', size, 'in', initial.length, 'ranges');
      const move = async (lon, lat) => {
        await ev(`__map.setView(${lon},${lat},14.4)`);
        assert(await ev('__map.settled(15000)'));
        await ev('__map.storeIdle()');
        assert((await ev('__map.demStats().resident')) <= 4);
      };
      await move(9.47, 47.216);
      await move(9.60, 47.216);
      assert((await ev('__map.demStats().evictions')) > 0);
      // On a large, fully populated region, force the initial directory
      // page out of the worker cache as well as evicting the GPU slices.
      const tour = [];
      for (const p of root?.pages ?? []) {
        if (home.has(p.key)) continue;
        const rows = readLeaf(root, p, bytes.buffer.slice(p.offset, p.offset + p.len));
        const hit = rows.find(r => r.blob && r.first >= (4**12-1)/3 && r.first < (4**13-1)/3);
        if (!hit) continue;
        const {x,y} = xyz(hit.first,12);
        const lon = (x+0.5)*360/4096 - 180;
        const lat = Math.atan(Math.sinh(Math.PI*(1-2*(y+0.5)/4096)))*180/Math.PI;
        tour.push([lon,lat]);
        if (tour.length === 36) break;
      }
      if (tour.length === 36) {
        const times = [];
        for (const [lon,lat] of tour) {
          const result = await ev(`(async () => {
            const start = performance.now();
            __map.setView(${lon},${lat},14.4);
            const ok = await __map.settled(15000);
            return {ok, ms:performance.now()-start, ...__map.demStats()};
          })()`);
          assert(result.ok && result.visible === 1 && result.resident <= 4 && result.directoryPages <= 32);
          times.push(result.ms);
        }
        await ev('__map.storeIdle()');
        const end = await ev('__map.demStats()');
        assert.equal(end.directoryPages, 32);
        times.sort((a,b) => a-b);
        console.log('36 different z12 pages, setView to settled (ms)', {
          median:(times[17]+times[18])/2, p95:times[34], ...end
        });
      }
      const loads = await ev('__map.demStats().pageRequests');
      const before = requests().length;
      await move(9.568, 47.119);
      if (tour.length === 36) assert((await ev('__map.demStats().pageRequests')) > loads);
      assert.equal(await pixels(), hash);
      assert.equal(requests().length, before, 'evicted tiles should come from OPFS');
      const plan = await ev('__map.regionPlan()');
      // Two adjacent Steg tiles at z12 share one parent at each lower zoom.
      assert.equal(plan.demChunks, 2 + 12 - min);
      if (root.pages.length > 1) assert(plan.demPages > 0 && plan.demPages < root.pages.length);
      const result = await ev('__map.downloadRegion("Steg")');
      assert(result.ok, result.error);
      await ev('__map.storeCap(0); __map.storeIdle()');
      const stored = await ev('__map.store(true)');
      const keys = new Set(stored.keys);
      assert.equal(root.pages.filter(p => keys.has(p.key)).length, plan.demPages);
      assert.equal(blobs.filter(b => keys.has(b.key)).length, plan.demChunks);
      assert.equal((await ev('__map.regionPlan()')).missingBytes, 0);
      console.log('Zero cache budget kept', plan.demChunks, 'DEM blobs and', plan.demPages, 'pages.');
    }
    if (pan) {
      // Removing all labels must restore continuous contours immediately.
      await ev('__map.setLabels(false)');
      assert.equal(await ev('__map.demStats().gaps'), 0);
      withoutLabels = await pixels();
    }
    if (online) assert.deepEqual(page.errors, []);
    assert.deepEqual(await ev('__map.errors()'), []);
    await page.detach();
    return hash;
  }
  const query = '&dem=' + file + '&demslots=4';
  const terrain = await frame(query, true, {pan: true});
  assert.notEqual(terrain, await frame('', true));
  assert.notEqual(terrain, await frame(query + '&contourlabels=0', true));
  assert.equal(terrain, await frame('&dem=' + file + '&store=0', true));
  if (process.argv[4])
    assert.equal(terrain, await frame('&dem=' + process.argv[4] + '&store=0', true),
                 'directory layout changed the rendered pixels');
  // Label atlas placement can change rounding by one channel value after
  // a zoom, even on a vector-only map. Isolate terrain for this comparison.
  const noLabels = '&dem=' + file + '&store=0&labels=0';
  assert.equal(await frame(noLabels, true), withoutLabels);
  assert.notEqual(await frame(noLabels + '&atmosphere=0', true), withoutLabels,
                  'atmospheric shading should change the slopes around Steg');
  assert.equal(await frame(noLabels, true, {zoom: true}), withoutLabels);
  assert.notEqual(await frame(query + '&target=js', true), await frame('&target=js', true));
  if (min <= 6) {
    // The Swiss overview fits in one z6 tile. Follow it through the
    // hillshade-only levels into the contour levels and back out again.
    const url = base.replace('9.568,47.119,14.4', '8.2,46.84,6');
    const page = await openPage(cdp, url + '&dem=' + file + '&store=0',
                                {width: 800, height: 600, timeout_ms: 15000});
    assert.equal(page.state, 'ready', JSON.stringify(page.errors));
    const ev = expr => evaluate(cdp, page.sessionId, expr);
    for (const z of [6, 7, 8, 9, 10, 11, 12, 8, 6]) {
      await ev(`__map.setView(8.2,46.84,${z})`);
      assert(await ev('__map.settled(15000)'));
      const {visible, fallbacks, labels} = await ev('__map.demStats()');
      assert(visible > 0, 'missing Swiss relief at z' + z);
      assert.equal(fallbacks, 0);
      if (z < 9) assert.equal(labels, 0);
    }
    assert.deepEqual(await ev('__map.errors()'), []);
    assert.deepEqual(page.errors, []);
    await page.detach();
  }
  const exited = once(server, 'exit');
  server.kill();
  await exited;
  assert.equal(await frame(query, false), terrain);
  console.log('Relief changes the view. Cold, evicted, store-disabled and offline terrain pixels match.');
} finally {
  if (server.exitCode === null && !server.killed) server.kill();
  if (browser) await stop(browser);
  rmSync(work, {recursive: true, force: true});
}
