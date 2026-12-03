// The customisation of the skeleton T of a cell pack in the wasm build, full
// against incremental (the wasm counterpart of the "T after loading one cell"
// line of `cch bench-cells`).
//
//   node cch/wasm-cells.mjs ROUTING.wasm PREFIX [CELLS]
//
// PREFIX.rcells and PREFIX.rchunks are a cell pack (format 3). Per metric:
// every part of its group is loaded; then each of the CELLS largest cells
// (default 40) is unloaded, the metric customised, the cell loaded again, its
// cells step run, and the T step timed: once with the incremental
// customisation off (T in full), once on. Prints min / median / max of each
// and the T vertices recomputed (V8). The two results are bit-identical by the
// native tests (cch-build/tests/cells.rs, check_incremental).

import { readFileSync } from "node:fs";

const [wasmPath, prefix, cellsArg = "40"] = process.argv.slice(2);
const maxCells = Number(cellsArg);

// Mirrors of cch/src/ffi.rs and cch/src/cells.rs.
const OUT = { PROFILES: 1, T_VERTICES: 55, T_MODE: 56 };
const GROUP = { T_NODES: 1, CELLS: 4, FIRST_PART: 5 };

// Section reader of the flat container (cch/src/flat.rs).
function section(buf, want, Type) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  for (let i = 0; i < dv.getUint32(12, true); i++) {
    const e = 32 + 48 * i;
    let name = "";
    for (let j = 0; j < 24 && buf[e + j] !== 0; j++) name += String.fromCharCode(buf[e + j]);
    if (name === want) {
      const off = Number(dv.getBigUint64(e + 32, true)), n = Number(dv.getBigUint64(e + 40, true));
      return new Type(buf.buffer.slice(buf.byteOffset + off, buf.byteOffset + off + Type.BYTES_PER_ELEMENT * n));
    }
  }
  throw new Error(`no section ${want}`);
}

const manifest = new Uint8Array(readFileSync(`${prefix}.rcells`));
const chunks = new Uint8Array(readFileSync(`${prefix}.rchunks`));
const metricGroup = section(manifest, "metric_group", Uint32Array);
const group = section(manifest, "group", Uint32Array);
const cellStats = section(manifest, "cell_stats", Uint32Array);
const partChunk = section(manifest, "part_chunk", Uint32Array);
const partGeomFirst = section(manifest, "part_geom_first", Uint32Array);
const partGeom = section(manifest, "part_geom", Uint32Array);
const geomChunk = section(manifest, "geom_chunk", Uint32Array);
const chunkOffset = section(manifest, "chunk_offset", Float64Array);
const firstCell = (g) => group[6 * g + 3];

const { instance } = await WebAssembly.instantiate(readFileSync(wasmPath), {});
const x = instance.exports;
const put = (bytes) => {
  const p = x.rt_alloc(bytes.length);
  new Uint8Array(x.memory.buffer).set(bytes, p);
  return p;
};
const h = x.rt_cells_open(put(manifest), manifest.length);
if (h === 0) throw new Error(`rt_cells_open: error ${x.rt_error()}`);
const out = () => new Float64Array(x.memory.buffer, x.rt_out(h), 64);
const loaded = new Set();
const loadChunk = (c) => {
  if (loaded.has(c)) return;
  const b = chunks.subarray(chunkOffset[c], chunkOffset[c + 1]);
  const s = x.rt_cells_load(h, c, put(b), b.length);
  if (s !== 0) throw new Error(`rt_cells_load ${c}: ${s}`);
  loaded.add(c);
};
const loadPart = (p) => {
  for (let i = partGeomFirst[p]; i < partGeomFirst[p + 1]; i++) loadChunk(geomChunk[partGeom[i]]);
  loadChunk(partChunk[p]);
};
const ok = (s, what) => { if (s !== 0) throw new Error(`${what}: ${s}`); };

const names = [...new TextDecoder().decode(section(manifest, "profiles", Uint8Array)).split("\n").filter((s) => s), "length_dm"];
const q = (v, f) => v[Math.floor((v.length - 1) * f)];
const ms = (v) => `${v.toFixed(2)} ms`;
for (let k = 0; k < names.length; k++) {
  const g = metricGroup[k];
  const fp = group[6 * g + GROUP.FIRST_PART], nc = group[6 * g + GROUP.CELLS], nt = group[6 * g + GROUP.T_NODES];
  for (let p = fp; p <= fp + nc; p++) loadPart(p);
  ok(x.rt_customize(h, k), "customise");
  const cells = [];
  for (let c = 0; c < nc; c++) cells.push(c);
  cells.sort((a, b) => cellStats[4 * (firstCell(g) + b) + 2] - cellStats[4 * (firstCell(g) + a) + 2] || a - b);
  const full = [], inc = [], verts = [];
  for (const c of cells.slice(0, maxCells)) {
    const p = fp + 1 + c;
    for (const incremental of [0, 1]) {
      ok(x.rt_cells_incremental(h, incremental), "incremental");
      ok(x.rt_cells_unload(h, partChunk[p]), "unload");
      loaded.delete(partChunk[p]);
      ok(x.rt_customize(h, k), "customise");
      loadPart(p);
      ok(x.rt_cells_customize(h, k, 1), "cells step");
      const t = performance.now();
      ok(x.rt_cells_customize(h, k, 2), "T step");
      const dt = performance.now() - t;
      if (incremental) {
        inc.push(dt);
        verts.push(out()[OUT.T_VERTICES]);
      } else full.push(dt);
    }
  }
  for (const v of [full, inc, verts]) v.sort((a, b) => a - b);
  console.log(
    `metric ${names[k].padEnd(9)} T after loading one cell (${inc.length} cells, all others loaded, wasm): ` +
    `full min ${ms(q(full, 0))} median ${ms(q(full, 0.5))}; incremental min ${ms(q(inc, 0))} median ${ms(q(inc, 0.5))} max ${ms(q(inc, 1))}; ` +
    `T vertices recomputed median ${q(verts, 0.5)} of ${nt} (max ${q(verts, 1)})`);
}
