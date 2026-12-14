// Exercise the same directory reader and wasm module as the viewer.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {createHash} from 'node:crypto';
import {directory, decode} from '../../web/dem_worker.js';

const wasm = readFileSync(new URL('../../web/data/dem.wasm', import.meta.url));
const {instance} = await WebAssembly.instantiate(wasm);
const bytes = Uint8Array.from(readFileSync(process.argv[2]));
function read(b) {
  const {tiles, blobs, whole} = directory(b.buffer);
  assert(whole);
  if (b[13] === 2) {
    const prefix = b.slice(0, new DataView(b.buffer).getUint32(32, true));
    assert.deepEqual(directory(prefix.buffer).blobs, blobs);
  }
  const slices = blobs.map(({offset, len, key}) => {
    const blob = b.subarray(offset, offset+len);
    if (key) assert.equal(key, 's' + createHash('sha256').update(blob).digest('hex').slice(0, 32));
    return decode(blob, instance.exports);
  });
  return {tiles, slices};
}
const {tiles, slices} = read(bytes);
function height(tile, x, y) {
  const {base, step, samples} = slices[tile.index];
  return base + step * samples[260*y+x];
}
let edges = 0;
for (const a of tiles) {
  for (const [dx, dy] of [[1,0], [0,1]]) {
    const b = tiles.find(t => t.z === a.z && t.x === a.x+dx && t.y === a.y+dy);
    if (!b) continue;
    edges++;
    for (let j = 0; j < 260; j++) {
      for (let i = 0; i < 4; i++) {
        const x = dx ? i : j, y = dy ? i : j;
        assert.equal(height(a, x+256*dx, y+256*dy), height(b, x, y));
      }
    }
  }
}
assert(edges > 0, 'expected at least one pair of adjacent non-flat tiles');
assert.throws(() => read(bytes.slice(0, -1)));
for (const index of [0, 9, 13, 14, 32, 48, 64, 84, Number(new DataView(bytes.buffer).getBigUint64(32, true))]) {
  const bad = bytes.slice();
  bad[index] ^= 0xff;
  assert.throws(() => read(bad));
}
console.log(tiles.length, 'non-flat tiles,', edges, 'edges checked (4 x 260 heights each)');
