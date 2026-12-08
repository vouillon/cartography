// The wasm decoder under Node (V8, as in Chrome) on the chunks of a map of format 3:
// whole chunks through td_decode (copy of the bytes included), per chunk the best of
// the passes; and, with a module built with FEATURES=bench, the BP32 streams alone
// (td_bench_bp32). The chunks are those listed in a reference dump of
// test/render/dump_decoded.exe (NAME.ref3.bin, or NAME.ref.bin for a map of format 2).
//
//   node tricodec-rs/wasm-bench.mjs tricodec.wasm NAME.chunks NAME.ref3.bin [PASSES]

import { readFileSync } from 'node:fs';

const [wasmPath, dataPath, dumpPath, passesArg] = process.argv.slice(2);
const passes = Number(passesArg || 7);
const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const e = instance.exports;
const data = readFileSync(dataPath);
const dump = readFileSync(dumpPath);
const v3 = dumpPath.endsWith('.ref3.bin');
const u32 = (i) => dump.readUInt32LE(4 * i);
const chunks = [];
for (let i = 0; 4 * i < dump.length; ) {
  if (v3) {
    const [k, off, len, np, ni] = [u32(i), u32(i + 1), u32(i + 2), u32(i + 3), u32(i + 4)];
    chunks.push({ k, off, len, np, ni });
    i += 5 + 2 * np + ni;
  } else {
    const [k, off, len, ni] = [u32(i), u32(i + 1), u32(i + 2), u32(i + 3)];
    chunks.push({ k, off, len, np: 0, ni });
    i += 4 + ni;
  }
}
const sections = (c) => {
  const b = data.subarray(c.off, c.off + c.len);
  const dv = new DataView(b.buffer, b.byteOffset, b.length);
  const out = {};
  for (let i = 0; i < dv.getUint32(12, true); i++) {
    const at = 32 + 48 * i;
    let end = at;
    while (end < at + 24 && b[end] !== 0) end++;
    const name = new TextDecoder().decode(b.subarray(at, end));
    out[name] = { offset: Number(dv.getBigUint64(at + 32, true)), count: Number(dv.getBigUint64(at + 40, true)) };
  }
  return out;
};
let maxF = 1, maxP = 1;
for (const c of chunks) {
  const s = sections(c);
  if (v3) {
    const dv = new DataView(data.buffer, data.byteOffset + c.off + s.groups.offset);
    let nf = 0;
    for (let g = 0; g < s.groups.count / 9; g++) nf += dv.getInt32(4 * (9 * g + 8), true);
    c.nf = nf;
    c.s = s;
  } else c.nf = s.feat_point.count;
  maxF = Math.max(maxF, c.nf);
  maxP = Math.max(maxP, v3 ? c.np : s.points.count / 2);
}
const maxLen = Math.max(...chunks.map((c) => c.len));
const maxN = Math.max(1, ...chunks.map((c) => c.ni));
if (e.td_reserve(maxLen, maxP, maxN, maxF) !== 1) throw new Error('td_reserve failed');
const src = new Uint8Array(data.buffer, data.byteOffset, data.length);
const copy = (c) => new Uint8Array(e.memory.buffer, e.td_input(), c.len).set(src.subarray(c.off, c.off + c.len));
let points = 0;
const per = chunks.map(() => Infinity);
let best = Infinity;
for (let r = 0; r < passes; r++) {
  const t0 = performance.now();
  chunks.forEach((c, j) => {
    const t = performance.now();
    copy(c);
    const n = e.td_decode(c.len);
    if (n < 0) throw new Error(`chunk ${c.k}: error ${n}`);
    per[j] = Math.min(per[j], performance.now() - t);
  });
  best = Math.min(best, performance.now() - t0);
}
for (const c of chunks) points += c.np;
per.sort((a, b) => a - b);
console.log(
  `td_decode (format ${v3 ? 3 : 2}): ${chunks.length} chunks, ${best.toFixed(1)} ms in all, ` +
    `${(best / chunks.length).toFixed(3)} ms/chunk mean, p50 ${per[per.length >> 1].toFixed(3)}, max ${per[per.length - 1].toFixed(3)}` +
    (v3 ? `; ${((1e6 * best) / points).toFixed(1)} ns/point` : ''),
);
if (v3 && e.td_bench_bp32) {
  // The streams of each chunk: part_lens (count from multi_parts), anchors, deltas.
  const streams = [];
  let ints = 0, bytes = 0;
  for (const c of chunks) {
    copy(c);
    const s = c.s;
    const mp = src.subarray(c.off + s.multi_parts.offset, c.off + s.multi_parts.offset + s.multi_parts.count);
    let at = 0, extra = 0;
    const uleb = () => { let v = 0, m = 1, b; do { b = mp[at++]; v += (b & 127) * m; m *= 128; } while (b & 128); return v; };
    while (at < mp.length) { uleb(); extra += uleb(); }
    const parts = c.nf + extra;
    if (e.td_bench_bp32(s.part_lens.offset, s.part_lens.count, parts) !== 0) throw new Error('part_lens');
    // The values arena: right after the part_lens arena (layout of ffi.rs).
    const lens = new Uint32Array(e.memory.buffer, e.td_points() + valuesOffset(), parts);
    let stored = 0;
    for (const l of lens) stored += l;
    const list = [[s.part_lens.offset, s.part_lens.count, parts], [s.pt_anchors.offset, s.pt_anchors.count, 2 * c.nf], [s.pt_deltas.offset, s.pt_deltas.count, 2 * (stored - c.nf)]];
    streams.push({ c, list });
    for (const [, len, n] of list) { ints += n; bytes += len; }
  }
  for (const [label, f] of [['bit at a time', e.td_bench_bp32_bitwise], ['bp32::decode', e.td_bench_bp32]]) {
    let bestBp = Infinity;
    for (let r = 0; r < passes; r++) {
      let t = 0;
      for (const { c, list } of streams) {
        copy(c);
        const t0 = performance.now();
        for (const [off, len, n] of list) if (f(off, len, n) !== 0) throw new Error('bp32');
        t += performance.now() - t0;
      }
      bestBp = Math.min(bestBp, t);
    }
    console.log(`BP32 ${label}: ${ints} integers, ${bestBp.toFixed(1)} ms, ${((1e6 * bestBp) / ints).toFixed(2)} ns/integer, ` +
      `${((4 * ints) / bestBp / 1e3).toFixed(0)} MB/s decoded (u32), ${(bytes / bestBp / 1e3).toFixed(0)} MB/s coded`);
  }
}

// Offset of the values arena from the points arena (ffi.rs layout).
function valuesOffset() {
  const round = (x) => Math.ceil(x / 64) * 64;
  return round(8 * maxP) + round(4 * maxN) + round(4 * maxF) + round(4 * maxF) + round(4 * maxP);
}
