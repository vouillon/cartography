// The wasm decoder under Node (V8, as in Chrome) on the chunks of a map of format 3:
// chunks through td_decode (the geometry prefixes of format 3, as the browser decodes
// them; copy of the bytes included), per chunk the best of
// the passes; and, with a module built with FEATURES=bench, the streams alone:
// part_lens (BP32, td_bench_bp32) and the points (Rice, td_bench_rice; BP32 in a map
// of the first format-3 chunks, whose whole chunks are then not timed). The chunks are those listed in a reference dump of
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
// Format 3 (map chunk v3 §4.1): the features (the groups' counts, varints after the 76
// bytes of magic, version and header), the prefix's sections (offset and length in
// bytes from the chunk's start) and its length.
const sections3 = (c) => {
  const b = data.subarray(c.off, c.off + c.len);
  let at = 76;
  const uleb = () => { let v = 0, m = 1, x; do { x = b[at++]; v += (x & 127) * m; m *= 128; } while (x & 128); return v; };
  const ng = uleb();
  let nf = 0;
  for (let g = 0; g < ng; g++) { uleb(); at++; uleb(); uleb(); nf += uleb(); }
  const names = ['part_lens', 'multi_parts', 'pt_anchors_rice', 'pt_deltas_rice', 'tri_topology', 'tri_bits'];
  if (b[8] === 5) names.push("routes");
  const lens = names.map(() => uleb());
  const s = {};
  names.forEach((n, i) => { s[n] = { offset: at, count: lens[i] }; at += lens[i]; });
  return { nf, s, prefix: at };
};
let maxF = 1, maxP = 1;
for (const c of chunks) {
  if (v3) {
    const { nf, s, prefix } = sections3(c);
    c.nf = nf;
    c.s = s;
    c.len = prefix;
  } else c.nf = sections(c).feat_point.count;
  maxF = Math.max(maxF, c.nf);
  maxP = Math.max(maxP, v3 ? c.np : sections(c).points.count / 2);
}
const maxLen = Math.max(...chunks.map((c) => c.len));
const maxN = Math.max(1, ...chunks.map((c) => c.ni));
if (e.td_reserve(maxLen, maxP, maxN, maxF) !== 1) throw new Error('td_reserve failed');
const src = new Uint8Array(data.buffer, data.byteOffset, data.length);
const copy = (c) => new Uint8Array(e.memory.buffer, e.td_input(), c.len).set(src.subarray(c.off, c.off + c.len));
let points = 0;
// A map of the first format-3 chunks (BP32 points, sections pt_anchors and pt_deltas)
// is refused by td_decode since Rice: only its streams are timed.
const bp32Points = v3 && chunks[0].s.pt_anchors !== undefined;
if (!bp32Points || (copy(chunks[0]), e.td_decode(chunks[0].len) >= 0)) {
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
} else console.log('td_decode: BP32 points (a map of the first format-3 chunks), refused: not timed');
if (v3 && e.td_bench_bp32) {
  // The streams of each chunk: part_lens (BP32, count from multi_parts), then the
  // points: anchors and deltas (Rice, td_bench_rice; BP32 in the first format-3 maps).
  const streams = [];
  for (const c of chunks) {
    copy(c);
    const s = c.s;
    const mp = src.subarray(c.off + s.multi_parts.offset, c.off + s.multi_parts.offset + s.multi_parts.count);
    let at = 0, extra = 0;
    const uleb = () => { let v = 0, m = 1, b; do { b = mp[at++]; v += (b & 127) * m; m *= 128; } while (b & 128); return v; };
    while (at < mp.length) { uleb(); extra += uleb(); }
    const parts = c.nf + extra;
    if (e.td_bench_bp32(s.part_lens.offset, s.part_lens.count, parts) !== 0) throw new Error('part_lens');
    // The values arena: right after the part_lens arena (layout of ffi.rs). A wrong
    // offset gives a wrong count, which the point decoders refuse.
    const lens = new Uint32Array(e.memory.buffer, e.td_points() + valuesOffset(), parts);
    let stored = 0;
    for (const l of lens) stored += l;
    const [a, d] = bp32Points ? [s.pt_anchors, s.pt_deltas] : [s.pt_anchors_rice, s.pt_deltas_rice];
    streams.push({ c, lens: [[s.part_lens.offset, s.part_lens.count, parts]], points: [[a.offset, a.count, 2 * c.nf], [d.offset, d.count, 2 * (stored - c.nf)]] });
  }
  const time = (label, pick, f) => {
    let ints = 0, bytes = 0;
    for (const st of streams) for (const [, len, n] of pick(st)) { ints += n; bytes += len; }
    let bestT = Infinity;
    for (let r = 0; r < passes; r++) {
      let t = 0;
      for (const st of streams) {
        copy(st.c);
        const list = pick(st);
        const t0 = performance.now();
        for (const [off, len, n] of list) {
          const err = f(off, len, n);
          if (err !== 0) throw new Error(`${label}: error ${err}`);
        }
        t += performance.now() - t0;
      }
      bestT = Math.min(bestT, t);
    }
    console.log(`${label}: ${ints} integers in ${bytes} bytes, ${bestT.toFixed(1)} ms, ${((1e6 * bestT) / ints).toFixed(2)} ns/integer, ` +
      `${((4 * ints) / bestT / 1e3).toFixed(0)} MB/s decoded (u32), ${(bytes / bestT / 1e3).toFixed(0)} MB/s coded`);
  };
  const all = (st) => (bp32Points ? [...st.lens, ...st.points] : st.lens);
  time(`BP32 streams${bp32Points ? '' : ' (part_lens)'}, bit at a time`, all, e.td_bench_bp32_bitwise);
  time(`BP32 streams${bp32Points ? '' : ' (part_lens)'}, bp32::decode`, all, e.td_bench_bp32);
  if (bp32Points) time('part_lens, bp32::decode', (st) => st.lens, e.td_bench_bp32);
  if (bp32Points) time('points, bp32::decode', (st) => st.points, e.td_bench_bp32);
  else if (e.td_bench_rice) time('points, rice::decode', (st) => st.points, e.td_bench_rice);
}

// Offset of the values arena from the points arena (ffi.rs layout).
function valuesOffset() {
  const round = (x) => Math.ceil(x / 64) * 64;
  return round(8 * maxP) + round(4 * maxN) + round(4 * maxF) + round(4 * maxF) + round(4 * maxP);
}
