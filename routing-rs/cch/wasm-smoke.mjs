// Smoke test of the wasm32 build through its provisional export table.
//
//   node cch/wasm-smoke.mjs CCH.wasm GRAPH CCH [METRIC] [PAIRS]
//
// Loads the CCH file into the module's memory, customises with an edge
// attribute of the graph file, runs random queries with unpacking, and
// checks them against a Dijkstra written here in JS (independent oracle).
// Memory views are re-created after every call that may allocate, since
// growing the wasm memory detaches them (PLAN.md §7).

import { readFileSync } from "node:fs";

const [wasmPath, graphPath, cchPath, metricName = "length_dm", pairsArg = "2000"] = process.argv.slice(2);
const INF = 0xffffffff;

// Minimal reader of the flat container (cch/src/flat.rs).
function sections(buf) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const count = dv.getUint32(12, true);
  const out = {};
  for (let i = 0; i < count; i++) {
    const e = 32 + 48 * i;
    let name = "";
    for (let j = 0; j < 24 && buf[e + j] !== 0; j++) name += String.fromCharCode(buf[e + j]);
    const off = Number(dv.getBigUint64(e + 32, true));
    const n = Number(dv.getBigUint64(e + 40, true));
    out[name] = new Uint32Array(buf.buffer.slice(buf.byteOffset + off, buf.byteOffset + off + 4 * n));
  }
  return out;
}

const g = sections(new Uint8Array(readFileSync(graphPath)));
const firstOut = g["first_out"], head = g["head"], w = g["edge:" + metricName];
const n = firstOut.length - 1;
const tail = new Uint32Array(head.length);
for (let u = 0; u < n; u++) for (let e = firstOut[u]; e < firstOut[u + 1]; e++) tail[e] = u;

const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const x = instance.exports;
const bytes = () => new Uint8Array(x.memory.buffer);

const cchBytes = readFileSync(cchPath);
const cp = x.cch_alloc(cchBytes.length);
bytes().set(cchBytes, cp);
const eng = x.cch_open(cp, cchBytes.length);
if (eng === 0) throw new Error("cch_open failed");

const wp = x.cch_alloc(w.length * 4);
new Uint32Array(x.memory.buffer, wp, w.length).set(w);
const times = [];
for (let r = 0; r < 11; r++) {
  const t = performance.now();
  if (x.cch_customize(eng, wp, w.length) !== 0) throw new Error("customise failed");
  times.push(performance.now() - t);
}
x.cch_free(wp, w.length * 4);
times.sort((a, b) => a - b);

// Dijkstra with a binary heap of (dist, node) pairs.
const dist = new Float64Array(n);
function dijkstra(s, t) {
  dist.fill(Infinity);
  dist[s] = 0;
  const hd = [0], hn = [s];
  const push = (d, v) => {
    let i = hd.length;
    hd.push(d); hn.push(v);
    while (i > 0) {
      const p = (i - 1) >> 1;
      if (hd[p] <= hd[i]) break;
      [hd[p], hd[i]] = [hd[i], hd[p]]; [hn[p], hn[i]] = [hn[i], hn[p]];
      i = p;
    }
  };
  const pop = () => {
    const d = hd[0], v = hn[0];
    const ld = hd.pop(), lv = hn.pop();
    if (hd.length > 0) {
      hd[0] = ld; hn[0] = lv;
      let i = 0;
      for (;;) {
        const l = 2 * i + 1, r = l + 1;
        let m = i;
        if (l < hd.length && hd[l] < hd[m]) m = l;
        if (r < hd.length && hd[r] < hd[m]) m = r;
        if (m === i) break;
        [hd[m], hd[i]] = [hd[i], hd[m]]; [hn[m], hn[i]] = [hn[i], hn[m]];
        i = m;
      }
    }
    return [d, v];
  };
  while (hd.length > 0) {
    const [d, u] = pop();
    if (d > dist[u]) continue;
    if (u === t) return d >= INF ? INF : d;
    for (let e = firstOut[u]; e < firstOut[u + 1]; e++) {
      if (w[e] === INF) continue;
      const nd = d + w[e];
      if (nd < dist[head[e]]) { dist[head[e]] = nd; push(nd, head[e]); }
    }
  }
  return INF;
}

let seed = 12345;
const rand = () => ((seed = (Math.imul(seed, 1103515245) + 12345) >>> 0) >>> 8) % n;
const pairs = Number(pairsArg);
const st = Array.from({ length: pairs }, () => [rand(), rand()]);

let t0 = performance.now();
let sink = 0;
for (const [s, t] of st) sink += x.cch_query(eng, s, t);
const tq = (performance.now() - t0) / pairs;

let bad = 0, reachable = 0;
t0 = performance.now();
for (const [s, t] of st) {
  const d = x.cch_query(eng, s, t) >>> 0;
  const len = x.cch_path(eng);
  const edges = new Uint32Array(x.memory.buffer, x.cch_path_edges(eng), len);
  const ref = dijkstra(s, t);
  if (d !== ref) { bad++; if (bad < 5) console.log(`MISMATCH ${s}->${t}: wasm ${d} js ${ref}`); continue; }
  if (d === INF) continue;
  reachable++;
  let sum = 0, at = s;
  for (const e of edges) { if (tail[e] !== at) bad++; sum += w[e]; at = head[e]; }
  if (at !== t || sum !== d) bad++;
}
const tcheck = performance.now() - t0;
x.cch_close(eng);

console.log(`${cchPath} metric ${metricName}`);
console.log(`  wasm customise   min ${times[0].toFixed(2)} ms, median ${times[5].toFixed(2)} ms (11 runs)`);
console.log(`  wasm query       ${(tq * 1000).toFixed(2)} µs/query (${pairs} pairs)`);
console.log(`  checked against JS Dijkstra: ${pairs} pairs, ${reachable} reachable, ${bad} failures (${(tcheck / 1000).toFixed(1)} s)`);
process.exit(bad === 0 ? 0 : 1);
