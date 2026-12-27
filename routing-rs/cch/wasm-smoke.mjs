// The wasm build of the routing runtime against the native one, under Node.
//
//   node cch/wasm-smoke.mjs ROUTING.wasm PACK.routing CCH_BINARY [QUERIES]
//
// Loads the routing pack into the module's memory through the export table
// (cch/src/ffi.rs), customises every metric, snaps and routes QUERIES random
// pairs per metric (default 2000), and compares every result field and the
// polylines with `cch route` (the same Rust code, native) on the same inputs.
// Checks the memory rule: the wasm memory does not grow after rt_open, so the
// views made after it stay valid. Prints wasm timings (V8).

import { readFileSync, writeFileSync, mkdtempSync, rmSync } from "node:fs";
import { execFileSync } from "node:child_process";
import { tmpdir } from "node:os";
import { join } from "node:path";

const [wasmPath, packPath, cchBin, queriesArg = "2000"] = process.argv.slice(2);
const queries = Number(queriesArg);

// Mirrors of cch/src/ffi.rs.
const OUT = { PROFILES: 1, POLY_CAPACITY: 2, STATUS: 8, COST: 9, LENGTH_DM: 10, POINTS: 11, PATH_ARCS: 12, KIND: 13, SNAP: 16 };
const SNAP = { LEN: 16, EDGE: 4, SEG: 5, X: 7, Y: 8 };

// Section reader of the flat container (cch/src/flat.rs), for the extent.
function section(buf, want) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  for (let i = 0; i < dv.getUint32(12, true); i++) {
    const e = 32 + 48 * i;
    let name = "";
    for (let j = 0; j < 24 && buf[e + j] !== 0; j++) name += String.fromCharCode(buf[e + j]);
    if (name === want) {
      const dtype = dv.getUint32(e + 24, true);
      const off = Number(dv.getBigUint64(e + 32, true)), n = Number(dv.getBigUint64(e + 40, true));
      const slice = buf.buffer.slice(buf.byteOffset + off, buf.byteOffset + off + 4 * n);
      if (dtype === 5) {
        const raw = new Int32Array(slice);
        const out = new Float64Array(n);
        for (let k = 0; k < n; k++) out[k] = raw[k] / 10;
        return out;
      }
      return new Float32Array(slice);
    }
  }
  throw new Error(`no section ${want}`);
}

const pack = new Uint8Array(readFileSync(packPath));
const xy = section(pack, "shape_xy");
let [x0, y0, x1, y1] = [Infinity, Infinity, -Infinity, -Infinity];
for (let i = 0; i < xy.length; i += 2) {
  x0 = Math.min(x0, xy[i]); x1 = Math.max(x1, xy[i]);
  y0 = Math.min(y0, xy[i + 1]); y1 = Math.max(y1, xy[i + 1]);
}

const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const x = instance.exports;
let t = performance.now();
const p = x.rt_alloc(pack.length);
new Uint8Array(x.memory.buffer).set(pack, p);
const h = x.rt_open(p, pack.length);
const openMs = performance.now() - t;
if (h === 0) throw new Error(`rt_open: error ${x.rt_error()}`);
const memory = x.memory.buffer; // must stay the same object from now on
const out = new Float64Array(memory, x.rt_out(h), 64);
const poly = new Float32Array(memory, x.rt_polyline(h), 2 * out[OUT.POLY_CAPACITY]);
const metrics = out[OUT.PROFILES]; // not the length, which only older packs have
const custom = [];
for (let k = 0; k < metrics; k++) {
  const ts = [];
  for (let r = 0; r < 5; r++) {
    t = performance.now();
    if (x.rt_customize(h, k) !== 0) throw new Error("customise failed");
    ts.push(performance.now() - t);
  }
  custom.push(Math.min(...ts));
}

// Deterministic points (xorshift32).
let s = 12345;
const rnd = () => { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; };
const lines = [];
for (let k = 0; k < metrics; k++)
  for (let i = 0; i < queries; i++)
    lines.push([k, x0 + rnd() * (x1 - x0), y0 + rnd() * (y1 - y0), x0 + rnd() * (x1 - x0), y0 + rnd() * (y1 - y0), Infinity]);

let snapMs = 0, routeMs = 0, routes = 0, attempted = 0;
const mine = [];
for (const [k, a, b, c, d, m] of lines) {
  t = performance.now();
  const s0 = x.rt_snap(h, 0, k, a, b, m), s1 = x.rt_snap(h, 1, k, c, d, m);
  const t1 = performance.now();
  snapMs += t1 - t;
  let r = -4;
  if (s0 === 0 && s1 === 0) {
    r = x.rt_route(h, k, 0);
    routeMs += performance.now() - t1;
    attempted++;
    if (r === 0) routes++;
  }
  const g = (i) => (r === 0 ? out[i] : 0);
  const sn = (slot, i) => out[OUT.SNAP + SNAP.LEN * slot + i];
  mine.push([s0, s1, r, g(OUT.COST), g(OUT.LENGTH_DM), g(OUT.POINTS), g(OUT.PATH_ARCS), g(OUT.KIND),
    sn(0, SNAP.EDGE), sn(0, SNAP.SEG), sn(1, SNAP.EDGE), sn(1, SNAP.SEG), sn(0, SNAP.X), sn(0, SNAP.Y), sn(1, SNAP.X), sn(1, SNAP.Y)]);
  mine.push(r === 0 ? Array.from(poly.subarray(0, 2 * out[OUT.POINTS])) : []);
}
if (x.memory.buffer !== memory) throw new Error("the wasm memory grew after rt_open: views detached");

const dir = mkdtempSync(join(tmpdir(), "wasm-smoke-"));
try {
  writeFileSync(join(dir, "q.txt"), lines.map((l) => l.map(String).join(" ")).join("\n") + "\n");
  const native = execFileSync(cchBin, ["route", packPath, join(dir, "q.txt"), "--polyline", "1"], { maxBuffer: 1 << 30 }).toString().trimEnd().split("\n");
  // Rust prints shortest round-trip values: parsing them back is exact
  // (f64 fields; polylines are f32, compared after rounding to f32).
  let diff = 0;
  for (let i = 0; i < mine.length; i++) {
    const words = (native[i] || "").split(" ");
    const theirs = (i % 2 ? words.slice(1).map((w) => Math.fround(Number(w))) : words.map(Number));
    const same = theirs.length === mine[i].length && theirs.every((v, j) => v === mine[i][j]);
    if (!same && ++diff <= 3) console.error(`DIFF line ${i}:\n  wasm   ${mine[i].slice(0, 16).join(" ")}\n  native ${(native[i] || "").slice(0, 200)}`);
  }
  if (native.length !== mine.length) diff++;
  console.log(`${packPath}: ${lines.length} queries (${queries} per metric), ${routes} routes of ${attempted}; ` +
    `wasm = native on every field and polyline: ${diff === 0 ? "yes" : `NO (${diff} lines differ)`}`);
  console.log(`  wasm (V8): open ${openMs.toFixed(1)} ms; customise ${custom.map((c) => c.toFixed(2)).join(" / ")} ms (min of 5); ` +
    `snap ${(1000 * snapMs / (2 * lines.length)).toFixed(2)} µs; route ${(1000 * routeMs / attempted).toFixed(2)} µs (queries + unpack + polyline)`);
  console.log(`  memory ${memory.byteLength / 65536} pages after open, unchanged after all calls`);
  if (diff) process.exit(1);
} finally {
  rmSync(dir, { recursive: true, force: true });
}
