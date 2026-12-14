// From the repository root, after building the release encoder and both Wasm variants:
// node dem-rs/tests/decoders.mjs PACK SCALAR.wasm SIMD.wasm [other.wasm ...]
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {directory, decode, anchors} from '../../web/dem_worker.js';

const [path, ...variants] = process.argv.slice(2);
assert(variants.length >= 2, 'expected a pack and at least two decoders');
const decoders = await Promise.all(variants.map(async name => {
  const {instance} = await WebAssembly.instantiate(readFileSync(name));
  return {name, wasm: instance.exports, times: []};
}));

function check(bytes, expected) {
  let labels;
  for (const {wasm} of decoders) {
    const tile = decode(bytes, wasm);
    const candidates = anchors(tile, wasm);
    expected ??= tile.samples;
    labels ??= candidates;
    assert.deepEqual(tile.samples, expected);
    assert.deepEqual(candidates, labels);
  }
}

// Include both ends of the u16 range, odd wavelet lengths, sparse rows,
// escapes, uniform tiles and incompressible data outside the sample pack.
const encoder = join(process.env.CARGO_TARGET_DIR || 'dem-rs/target', 'release/dem');
let state = 42;
for (const value of [
  () => 0,
  i => i === 259 || i === 67600-1 ? 65535 : 0,
  i => (i%260 + Math.floor(i/260))%2 * 65535,
  i => i === 0 ? 0 : (state = (Math.imul(state,1664525)+1013904223)>>>0) >>> 16,
]) {
  const expected = Uint16Array.from({length:260*260}, (_,i) => value(i));
  const input = Float32Array.from(expected, v => v/4-8192);
  const {stdout, status, error} = spawnSync(encoder, {input, timeout:10000});
  if (status !== 0) throw error || Error('encoder failed');
  check(stdout, expected);
  for (const {wasm} of decoders) {
    // Change the declared max but leave max >> 1 (the bias) unchanged.
    const bad = Buffer.from(stdout);
    bad[16] ^= 1;
    assert.throws(() => decode(bad, wasm), /Invalid/);
    for (const n of [1,2,4,8]) {
      assert.throws(() => decode(stdout.subarray(0,-n), wasm), /Invalid/);
    }
    assert.throws(() => decode(Buffer.concat([stdout, Buffer.alloc(1)]), wasm), /Invalid/);
  }
}

const file = Uint8Array.from(readFileSync(path));
const {blobs} = directory(file.buffer);
assert(blobs.length > 0);
const samples = blobs.map(({offset,len}) => file.subarray(offset,offset+len));
if (samples.some(b => b[1] === 0x44)) {
  // Half steps on both sides of zero, plus the 65th column of each
  // block. Compute the expected local-grid rounding independently.
  const shifts = 0xe4e4e4e4;
  const input = Float32Array.from({length:260*260}, (_,i) =>
    i === 0 ? -19.75 : i%260 >= 195 && i < 65*260 ? 10 : (i%291-144)/8);
  const expected = Uint16Array.from(input, (z,i) => {
    const unit = 0.25 * (1 << Math.floor(i%260/65));
    const height = Math.sign(z)*Math.floor(Math.abs(z)/unit+0.5)*unit;
    return (height+20)*4;
  });
  const {stdout, status} = spawnSync(encoder, ['0.25', String(shifts)], {input, timeout:10000});
  assert.equal(status, 0);
  assert.equal(stdout[1], 0x44);
  assert.equal(stdout.readFloatLE(8), -20);
  assert.equal(stdout.readUInt32LE(20), shifts);
  check(stdout, expected);
  for (const {wasm} of decoders) {
    assert.throws(() => decode(stdout.subarray(0,-1), wasm), /Invalid/);
    const bad = Buffer.from(stdout);
    bad.writeUInt32LE(0xffffffff,20);
    assert.throws(() => decode(bad, wasm), /Invalid/);
  }
}
for (const bytes of samples) check(bytes);
console.log(path, samples.length, 'blobs: identical heights and contour candidates');

// Time only decoding with worker input/output copies. Rotate first position
// to spread warmup and GC across variants. Keep validation outside timing.
for (let i=0; i<Math.max(300,samples.length); i++) {
  for (let j=0; j<decoders.length; j++) {
    const {wasm,times} = decoders[(i+j)%decoders.length];
    const bytes = samples[i%samples.length];
    const start = performance.now();
    decode(bytes, wasm);
    times.push(performance.now()-start);
  }
}
for (const {name,times} of decoders) {
  times.sort((a,b) => a-b);
  const pct = p => times[Math.ceil(p*times.length)-1].toFixed(3);
  console.log(name, 'median', pct(.5), 'p95', pct(.95), 'ms');
}
