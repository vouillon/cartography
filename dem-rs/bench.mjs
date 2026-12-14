// From the repository root, after building dem.wasm.
import {readFileSync} from 'node:fs';
import {gzipSync} from 'node:zlib';
import {directory, decode, anchors} from '../web/dem_worker.js';

const file = Uint8Array.from(readFileSync(process.argv[2]));
const {blobs} = directory(file.buffer);
if (!blobs.length) throw Error('Expected non-flat terrain');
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
const gzip = blobs.map(blob => gzipSync(unpack(blob).samples).length);
const split = blobs.filter(({offset}) => file[offset+1] === 0x44);
console.log(split.length, 'mixed-precision blobs, D1 bytes', summary(blobs.map(b => b.len)));
console.log('raw bytes', 2*260*260, 'gzip raw u16 bytes', summary(gzip));
