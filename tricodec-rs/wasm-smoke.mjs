// The wasm decoder under Node (the V8 of Chrome), through its export table, against the
// OCaml decoder's dump (test/render/dump_decoded.ml): every listed chunk decoded and
// compared exactly; then the time to decode them all (min of 5 passes), per triangle.
//
//   node tricodec-rs/wasm-smoke.mjs web/data/tricodec.wasm web/data/NAME.chunks NAME.ref.bin

import { readFileSync } from 'node:fs';

const [wasmPath, dataPath, dumpPath] = process.argv.slice(2);
const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const e = instance.exports;
if (e.td_version() !== 2) throw new Error(`interface version ${e.td_version()}`);
const data = readFileSync(dataPath);
const dump = readFileSync(dumpPath);
const u32 = (i) => dump.readUInt32LE(4 * i);
const chunks = [];
for (let i = 0; 4 * i < dump.length; ) {
  const [k, off, len, n] = [u32(i), u32(i + 1), u32(i + 2), u32(i + 3)];
  chunks.push({ k, off, len, n, ref: new Uint32Array(dump.buffer.slice(dump.byteOffset + 4 * (i + 4), dump.byteOffset + 4 * (i + 4 + n))) });
  i += 4 + n;
}
const sectionCount = (c, wanted) => {
  const name = new TextDecoder();
  const bytes = data.subarray(c.off, c.off + c.len);
  const n = new DataView(bytes.buffer, bytes.byteOffset).getUint32(12, true);
  for (let i = 0; i < n; i++) {
    const at = 32 + 48 * i;
    let end = at;
    while (end < at + 24 && bytes[end] !== 0) end++;
    if (name.decode(bytes.subarray(at, end)) === wanted)
      return Number(new DataView(bytes.buffer, bytes.byteOffset + at + 40).getBigUint64(0, true));
  }
  return 0;
};
const maxLen = Math.max(...chunks.map((c) => c.len));
const maxPoints = Math.max(...chunks.map((c) => sectionCount(c, 'points') / 2));
const maxFeatures = Math.max(...chunks.map((c) => sectionCount(c, 'feat_point')));
const maxN = Math.max(...chunks.map((c) => c.n));
if (e.td_reserve(maxLen, maxPoints, maxN, maxFeatures) !== 1) throw new Error('td_reserve failed');
const mem = () => e.memory.buffer;
const src = new Uint8Array(data.buffer, data.byteOffset, data.length);
const decode = (c) => {
  new Uint8Array(mem(), e.td_input(), c.len).set(src.subarray(c.off, c.off + c.len));
  const n = e.td_decode(c.len);
  if (n < 0) throw new Error(`chunk ${c.k}: error ${n}`);
  return e.td_index_bytes() === 4 ? new Uint32Array(mem(), e.td_indices(), n) : new Uint16Array(mem(), e.td_indices(), n);
};
let triangles = 0;
for (const c of chunks) {
  const out = decode(c);
  if (out.length !== c.n) throw new Error(`chunk ${c.k}: ${out.length} indices, expected ${c.n}`);
  for (let j = 0; j < c.n; j++) if (out[j] !== c.ref[j]) throw new Error(`chunk ${c.k}: index ${j} differs`);
  triangles += c.n / 3;
}
let best = Infinity;
for (let r = 0; r < 5; r++) {
  const t0 = performance.now();
  for (const c of chunks) decode(c);
  best = Math.min(best, performance.now() - t0);
}
console.log(`${chunks.length} chunks, ${triangles} triangles: all equal to the OCaml decoder's; ` +
  `decoding all ${best.toFixed(1)} ms (min of 5, copy of the chunk bytes included), ${((1e6 * best) / triangles).toFixed(1)} ns/triangle, ` +
  `${(best / chunks.length).toFixed(3)} ms/chunk`);
