// The Rice decoder of a wasm module built with FEATURES=bench (td_bench_rice), SIMD or
// not, against the reference's outcomes: the cases written by `cargo test --test rice
// wasm_cases` with $TRICODEC_RICE_CASES (valid, mutated, truncated streams; real ones
// with $TRICODEC_V3_DIR). Every case must be refused when the reference refuses it,
// and decoded to the same values otherwise; never a trap.
//
//   node tricodec-rs/wasm-rice-cases.mjs tricodec-bench.wasm CASES.bin

import { readFileSync } from 'node:fs';

const [wasmPath, casesPath] = process.argv.slice(2);
const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const e = instance.exports;
if (!e.td_bench_rice) throw new Error('no td_bench_rice: build with FEATURES=bench');
const buf = readFileSync(casesPath);
const u32 = (at) => buf.readUInt32LE(at);
const cases = [];
let maxLen = 1, maxN = 1;
for (let at = 0; at < buf.length; ) {
  const n = u32(at), len = u32(at + 4);
  const bytes = buf.subarray(at + 8, at + 8 + len);
  at += 8 + Math.ceil(len / 4) * 4;
  const ok = u32(at) === 1;
  at += 4;
  const values = ok ? buf.subarray(at, at + 4 * n) : null;
  if (ok) at += 4 * n;
  cases.push({ n, bytes, ok, values });
  maxLen = Math.max(maxLen, len);
  maxN = Math.max(maxN, n);
}
// Room for 2 * maxP values: maxP = ceil(maxN / 2). One index and one feature.
const maxP = Math.ceil(maxN / 2), maxI = 1, maxF = 1;
if (e.td_reserve(maxLen, maxP, maxI, maxF) !== 1) throw new Error('td_reserve failed');
const round = (x) => Math.ceil(x / 64) * 64;
const valuesOffset = round(8 * maxP) + round(4 * maxI) + round(4 * maxF) + round(4 * maxF) + round(4 * maxP);
let decoded = 0, refused = 0;
cases.forEach((c, i) => {
  new Uint8Array(e.memory.buffer, e.td_input(), c.bytes.length).set(c.bytes);
  let r;
  try {
    r = e.td_bench_rice(0, c.bytes.length, c.n);
  } catch (err) {
    throw new Error(`case ${i}: trap: ${err}`);
  }
  if (c.ok) {
    if (r !== 0) throw new Error(`case ${i}: refused (${r}), the reference decodes it (${c.n} values)`);
    const got = new Uint8Array(e.memory.buffer, e.td_points() + valuesOffset, 4 * c.n);
    if (Buffer.compare(Buffer.from(got), c.values) !== 0) throw new Error(`case ${i}: values differ`);
    decoded++;
  } else {
    if (r === 0) throw new Error(`case ${i}: decoded, the reference refuses it`);
    refused++;
  }
});
console.log(`${wasmPath}: ${cases.length} cases, ${decoded} decoded as the reference, ${refused} refused as by the reference`);
