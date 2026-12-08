// The wasm decoder under Node (the V8 of Chrome), through its export table, against the
// OCaml decoder's dump (test/render/dump_decoded.ml): every listed chunk decoded and
// compared exactly; then the time to decode them all (min of 5 passes), per triangle.
// A dump of a map of chunk format 3 (NAME.ref3.bin): the points too, bit for bit.
//
//   node tricodec-rs/wasm-smoke.mjs web/data/tricodec.wasm web/data/NAME.chunks NAME.ref.bin
//   node tricodec-rs/wasm-smoke.mjs web/data/tricodec.wasm DIR/NAME.chunks NAME.ref3.bin

import { readFileSync } from 'node:fs';

const [wasmPath, dataPath, dumpPath] = process.argv.slice(2);
const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const e = instance.exports;
if (e.td_version() !== 2) throw new Error(`interface version ${e.td_version()}`);
const data = readFileSync(dataPath);
const dump = readFileSync(dumpPath);
const u32 = (i) => dump.readUInt32LE(4 * i);
const v3 = dumpPath.endsWith('.ref3.bin');
const words = (i, n) => new Uint32Array(dump.buffer.slice(dump.byteOffset + 4 * i, dump.byteOffset + 4 * (i + n)));
const chunks = [];
for (let i = 0; 4 * i < dump.length; ) {
  if (v3) {
    const [k, off, len, np, n] = [u32(i), u32(i + 1), u32(i + 2), u32(i + 3), u32(i + 4)];
    chunks.push({ k, off, len, n, np, points: words(i + 5, 2 * np), ref: words(i + 5 + 2 * np, n) });
    i += 5 + 2 * np + n;
  } else {
    const [k, off, len, n] = [u32(i), u32(i + 1), u32(i + 2), u32(i + 3)];
    chunks.push({ k, off, len, n, ref: words(i + 4, n) });
    i += 4 + n;
  }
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
// Format 3: the points from the dump, the features from the groups (9 i32 each, the
// feature count last).
const features3 = (c) => {
  const bytes = data.subarray(c.off, c.off + c.len);
  const dv = new DataView(bytes.buffer, bytes.byteOffset);
  for (let i = 0; i < dv.getUint32(12, true); i++) {
    const at = 32 + 48 * i;
    if (new TextDecoder().decode(bytes.subarray(at, at + 6)) !== 'groups' || bytes[at + 6] !== 0) continue;
    const off = Number(dv.getBigUint64(at + 32, true)), count = Number(dv.getBigUint64(at + 40, true));
    let nf = 0;
    for (let g = 0; g < count / 9; g++) nf += dv.getInt32(off + 4 * (9 * g + 8), true);
    return nf;
  }
  throw new Error(`chunk ${c.k}: no groups section`);
};
const maxPoints = Math.max(1, ...chunks.map((c) => (v3 ? c.np : sectionCount(c, 'points') / 2)));
const maxFeatures = Math.max(1, ...chunks.map((c) => (v3 ? features3(c) : sectionCount(c, 'feat_point'))));
const maxN = Math.max(1, ...chunks.map((c) => c.n));
if (e.td_reserve(maxLen, maxPoints, maxN, maxFeatures) !== 1) throw new Error('td_reserve failed');
const mem = () => e.memory.buffer;
const src = new Uint8Array(data.buffer, data.byteOffset, data.length);
const decode = (c) => {
  new Uint8Array(mem(), e.td_input(), c.len).set(src.subarray(c.off, c.off + c.len));
  const n = e.td_decode(c.len);
  if (n < 0) throw new Error(`chunk ${c.k}: error ${n}`);
  return e.td_index_bytes() === 4 ? new Uint32Array(mem(), e.td_indices(), n) : new Uint16Array(mem(), e.td_indices(), n);
};
let triangles = 0, points = 0;
for (const c of chunks) {
  const out = decode(c);
  if (out.length !== c.n) throw new Error(`chunk ${c.k}: ${out.length} indices, expected ${c.n}`);
  for (let j = 0; j < c.n; j++) if (out[j] !== c.ref[j]) throw new Error(`chunk ${c.k}: index ${j} differs`);
  if (v3) {
    if (e.td_point_count() !== c.np) throw new Error(`chunk ${c.k}: ${e.td_point_count()} points, expected ${c.np}`);
    const p = new Uint32Array(mem(), e.td_points(), 2 * c.np);
    for (let j = 0; j < 2 * c.np; j++) if (p[j] !== c.points[j]) throw new Error(`chunk ${c.k}: point coordinate ${j} differs`);
    points += c.np;
  }
  triangles += c.n / 3;
}
let best = Infinity;
for (let r = 0; r < 5; r++) {
  const t0 = performance.now();
  for (const c of chunks) decode(c);
  best = Math.min(best, performance.now() - t0);
}
console.log(`${chunks.length} chunks, ${triangles} triangles${v3 ? `, ${points} points (bit for bit)` : ''}: all equal to the OCaml decoder's; ` +
  `decoding all ${best.toFixed(1)} ms (min of 5, copy of the chunk bytes included), ${((1e6 * best) / triangles).toFixed(1)} ns/triangle, ` +
  `${(best / chunks.length).toFixed(3)} ms/chunk`);
