// Exercise the same directory reader and wasm module as the viewer.
// Pass a matching dense build as the second file to check sparse payloads.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {createHash} from 'node:crypto';
import {directory, decode, anchors} from '../../web/dem_worker.js';

const wasm = readFileSync(new URL('../../web/data/dem.wasm', import.meta.url));
const {instance} = await WebAssembly.instantiate(wasm);
const bytes = Uint8Array.from(readFileSync(process.argv[2]));
// Evaluate the shader spline independently, with double-precision weights.
function weights(v) {
  const t = v - Math.floor(v);
  return [(1-t)**3, 4-6*t*t+3*t**3, 4-6*(1-t)**2+3*(1-t)**3, t**3];
}
function checkAnchors(tile) {
  const a = anchors(tile, instance.exports);
  assert(a.length <= 7 * 1024 && a.length % 7 === 0);
  for (let i=0; i<a.length; i+=7) {
    const [x,y,tx,ty,z,g,span] = a.subarray(i,i+7);
    assert(span > 0 && span <= 20);
    assert(x>=4 && x<252 && y>=4 && y<252 && tx>=0 && g>=0.19 && z%50===0);
    assert(Math.abs(tx*tx + ty*ty - 1) < 1e-5);
    const wx = weights(x), wy = weights(y);
    let h = tile.base;
    for (let j=0; j<4; j++) for (let k=0; k<4; k++)
      h += tile.step*tile.samples[(Math.floor(y)+1+j)*260+Math.floor(x)+1+k]*wx[k]*wy[j]/36;
    assert(Math.abs(h-z) < 0.011*g + 0.005, 'anchor is off the rendered contour');
  }
}
function read(b) {
  const {tiles, blobs, whole} = directory(b.buffer);
  assert(whole);
  const prefix = b.slice(0, Number(new DataView(b.buffer).getBigUint64(32, true)));
  assert.deepEqual(directory(prefix.buffer).blobs, blobs);
  const slices = blobs.map(({offset, len, key}) => {
    const blob = b.subarray(offset, offset+len);
    if (key) assert.equal(key, 's' + createHash('sha256').update(blob).digest('hex').slice(0, 32));
    const tile = decode(blob, instance.exports);
    tile.shifts = blob[1] === 0x44 ? new DataView(blob.buffer, blob.byteOffset).getUint32(20, true) : 0;
    if (tile.shifts) {
      for (let i=0; i<tile.samples.length; i++) {
        const block = Math.floor(i/(260*65))*4 + Math.floor(i%260/65);
        assert.equal(tile.samples[i] % (1 << shift(tile, block)), 0);
      }
    }
    checkAnchors(tile);
    return tile;
  });
  return {tiles, slices};
}
function shift(tile, i) {
  return (tile.shifts >>> (2*i)) & 3;
}
function edgeStep(t, block) {
  const tile = slices[t.index];
  return tile.step * (1 << shift(tile, block));
}
const {tiles, slices} = read(bytes);
if (process.argv[3]) {
  const dense = Uint8Array.from(readFileSync(process.argv[3]));
  const full = directory(dense.buffer);
  const sparse = directory(bytes.buffer);
  assert(sparse.footprint && !full.footprint);
  assert.equal(sparse.min, full.min);
  assert.equal(sparse.max, full.max);
  const key = t => [t.z,t.x,t.y].join('/');
  const payload = (data, {offset,len}) => data.subarray(offset,offset+len);
  const remaining = new Map(full.tiles.map(t => [key(t),full.blobs[t.index]]));
  for (const tile of tiles) {
    const ref = remaining.get(key(tile));
    assert(ref, 'missing dense counterpart for '+key(tile));
    assert.deepEqual(payload(bytes,sparse.blobs[tile.index]),payload(dense,ref),key(tile));
    remaining.delete(key(tile));
  }
  const omitted = {};
  for (const k of remaining.keys()) {
    const z = k.split('/')[0];
    omitted[z] = (omitted[z] || 0)+1;
  }
  console.log(tiles.length,'identical non-flat payloads, omitted by zoom',omitted);
}
function height(tile, x, y) {
  const {base, step, samples} = slices[tile.index];
  return base + step * samples[260*y+x];
}
const byCoord = new Map(tiles.map(t => [t.z + '/' + t.x + '/' + t.y, t]));
let edges = 0, mixed = 0, transitions = 0;
for (const a of tiles) {
  for (const [dx, dy] of [[1,0], [0,1]]) {
    const b = byCoord.get(a.z + '/' + (a.x+dx) + '/' + (a.y+dy));
    if (!b) continue;
    edges++;
    if (Boolean(slices[a.index].shifts) !== Boolean(slices[b.index].shifts)) transitions++;
    for (let i=0; i<4; i++) {
      const block = dx ? 4*i : i;
      if (edgeStep(a, block+(dx ? 3 : 12)) !== edgeStep(b, block)) {
        mixed++;
        break;
      }
    }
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
const header = new DataView(bytes.buffer);
const pages = header.getUint32(16, true);
const corrupt = [0, 9, 13, 14, 16, 20, 32, 48, 64, Number(header.getBigUint64(24, true)) + 4, Number(header.getBigUint64(32, true))];
if (pages > 1) corrupt.push(96, 100, 104, 108);
for (const index of corrupt) {
  const bad = bytes.slice();
  bad[index] ^= 0xff;
  assert.throws(() => read(bad));
}
console.log(pages, 'pages,', tiles.length, 'non-flat tiles,', edges,
            'edges checked (4 x 260 heights each),', mixed, 'between different steps,',
            transitions, 'between whole and split tiles');
