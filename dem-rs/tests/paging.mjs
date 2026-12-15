// Compare the range reader with a complete scan of a large pack.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {directory, pagedRoot, pager, readLeaf} from '../../web/dem_worker.js';

const file = Uint8Array.from(readFileSync(process.argv[2])).buffer;
const prefix = new DataView(file).getUint32(24, true);
const root = pagedRoot(file.slice(0, prefix));
const {tiles, blobs} = directory(file);
assert(root.pages.length > 32 && !root.whole && tiles.length);
const load = async p => file.slice(p.offset, p.offset + p.len);
const get = pager(root, load);
const point = ({x, y, z}) => ({z, left:x, top:y, right:x+1, bottom:y+1});
const first = [point(tiles[0])];
const [a, b] = await Promise.all([get(first), get(first)]);
assert.deepEqual(a, b);
assert.equal(a.requests, 1);
assert.deepEqual(a.tiles, [tiles[0]]);

const all = Array.from({length:root.max-root.min+1}, (_,i) => {
  const z = root.min+i;
  return {z, left:0, top:0, right:2**z, bottom:2**z};
});
const scan = pager(root, load);
const region = await scan(all, true);
assert.equal(region.cached, 32);
assert.equal(region.requests, root.pages.length);
assert.deepEqual(region.pages, root.pages);
assert.deepEqual(region.tiles, []);
assert.deepEqual(region.blobs, blobs.map((b,index) => ({index,...b})));
// Streaming all pages again in the same order forces every page to reload.
const full = await scan(all);
assert.deepEqual(full.tiles, tiles);
assert.equal(full.cached, 32);
assert.equal(full.requests, 2 * region.requests);

const step = Math.max(1, Math.floor(tiles.length/50));
let checked = 0;
for (let i=0; i<tiles.length; i+=step) {
  const {z, x, y} = tiles[i];
  const boxes = all.filter(t => t.z <= z).map(t => {
    const parentX = x >> (z-t.z), parentY = y >> (z-t.z);
    return {z:t.z, left:parentX-i%5, top:parentY-i%7, right:parentX+1+i%9, bottom:parentY+1+i%3};
  });
  const expected = tiles.filter(t => boxes.some(r =>
    t.z === r.z && t.x >= r.left && t.x < r.right && t.y >= r.top && t.y < r.bottom));
  const result = await get(boxes);
  assert.deepEqual(result.tiles, expected);
  assert.deepEqual(result.blobs, [...new Set(expected.map(t => t.index))].map(index => ({index,...blobs[index]})));
  assert.deepEqual((await get(boxes, true)).blobs, result.blobs);
  checked++;
}
assert.equal((await get([{...first[0], right:first[0].left}])).pages.length, 0);
await assert.rejects(get([{...first[0], left:0.5}]));
const page = a.pages[0];
assert.throws(() => readLeaf(root,page,new ArrayBuffer(page.len-1)));
let attempts = 0;
const retry = pager(root, async p => {
  const buf = await load(p);
  if (++attempts === 1) new Uint8Array(buf)[35] ^= 1;
  return buf;
});
await assert.rejects(retry(first));
assert.deepEqual((await retry(first)).tiles, a.tiles);
assert.equal(attempts, 2);
console.log(root.count, 'tiles,', root.pages.length, 'pages,', checked, 'multi-zoom windows, cache and retry OK');
