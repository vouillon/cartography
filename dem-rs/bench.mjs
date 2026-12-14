// Run from the repository root after building dem.wasm and the profiles example.
import {spawnSync} from 'node:child_process';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {gzipSync} from 'node:zlib';
import {directory, decode, anchors} from '../web/dem_worker.js';

const file = Uint8Array.from(readFileSync(process.argv[2]));
const {tiles, blobs} = directory(file.buffer);
if (!blobs.length) throw Error('Expected non-flat terrain');
const exe = join(process.env.CARGO_TARGET_DIR || 'dem-rs/target', 'release/examples/profiles');
const {instance} = await WebAssembly.instantiate(readFileSync('web/data/dem.wasm'));
const unpack = ({offset, len}) => decode(file.subarray(offset, offset+len), instance.exports);
function summary(values) {
  values.sort((a,b) => a-b);
  const mean = values.reduce((a,b) => a+b, 0) / values.length;
  const percentile = p => values[Math.ceil(p*values.length)-1];
  return {mean, median: percentile(.5), p95: percentile(.95)};
}

const times = [], labelTimes = [];
for (let i=0; i<20; i++) anchors(unpack(blobs[i % blobs.length]), instance.exports);
for (let i=0; i<Math.max(200, blobs.length); i++) {
  const blob = blobs[i % blobs.length];
  const start = performance.now();
  const tile = unpack(blob);
  const decoded = performance.now();
  times.push(decoded-start);
  anchors(tile, instance.exports);
  labelTimes.push(performance.now()-decoded);
}
console.log(blobs.length, 'unique blobs, warm Wasm decode including JS copies (ms)', summary(times));

console.log('Index contour candidates including JS copy (ms)', summary(labelTimes));
const profiles = ['Lossless','Balanced','Ultra','Balanced + rim'].map(name =>
  ({name, sizes: [], sum2: 0, peak: 0, edges: [], mismatches: 0, gap: 0}));
const gzip = [];
const n = 260 * 260;
for (const blob of blobs) {
  const {offset, len} = blob;
  const {base, step, samples} = unpack(blob);
  gzip.push(gzipSync(samples).length);
  const {stdout, status, stderr, error} = spawnSync(exe, [String(len), 'balanced', 'ultra', 'rim'], {timeout: 10000, input:file.subarray(offset,offset+len)});
  if (status !== 0 || stdout.length !== (profiles.length-1)*(4+2*n)) throw error || Error(String(stderr));
  profiles.forEach((p,j) => {
    const off = (j-1)*(4+2*n);
    p.sizes.push(j ? stdout.readUInt32LE(off) : len);
    const q = j ? new Uint16Array(stdout.buffer, stdout.byteOffset+off+4, n) : samples;
    for (let i=0; i<n; i++) {
      const error = Math.abs(q[i]-samples[i])*step;
      p.sum2 += error*error;
      p.peak = Math.max(p.peak, error);
    }
    function edge(start, along, across) {
      return Float32Array.from({length:1040}, (_,i) =>
        base + step*q[start+(i>>2)*along+(i%4)*across]);
    }
    p.edges.push([edge(0,260,1), edge(0,1,260), edge(256,260,1), edge(256*260,1,260)]);
  });
}
console.log('raw bytes', 2*n, 'gzip raw u16 bytes', summary(gzip));
const pos = (z,x,y) => (z*32768+x)*32768+y;
const grid = new Map(tiles.map(t => [pos(t.z,t.x,t.y),t.index]));
let pairs = 0;
for (const {z,x,y,index} of tiles) {
  for (const dir of [0,1]) {
    if (x+1-dir >= 2**z || y+dir >= 2**z) continue;
    const next = grid.get(pos(z,x+1-dir,y+dir));
    if (next === undefined) continue;
    pairs++;
    for (const p of profiles) {
      const a = p.edges[index][dir+2], b = p.edges[next][dir];
      let gap = 0;
      for (let i=0; i<a.length; i++) gap = Math.max(gap, Math.abs(a[i]-b[i]));
      if (gap > 0) p.mismatches++;
      p.gap = Math.max(p.gap,gap);
    }
  }
}
for (const p of profiles) {
  console.log(p.name, {bytes:summary(p.sizes), rmsMetres:Math.sqrt(p.sum2/(n*blobs.length)),
    maxMetres:p.peak, mismatchedEdges:p.mismatches, pairs, maxGapMetres:p.gap});
}
