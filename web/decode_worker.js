// Off-main-thread v3 geometry chunk decoder (tricodec.wasm, ABI v4).
// Receives compressed v3 geometry prefixes directly from the main thread or
// over a MessagePort connected to store_worker.js (skipping the intermediate
// main-thread hop for both OPFS reads and verified HTTP range fetches).
// Decodes points (row-padded for single-call texSubImage2D), triangle indices,
// per-group bounding boxes, dashed polyline arc lengths, and wrapped closed
// offset rings inside Wasm memory, and transfers standalone ArrayBuffers back
// to the main thread so the UI thread only performs WebGL uploads.
'use strict';

const ABI_VERSION = 5;
const NEED_RESERVE = -12;

let exports_ = null;
let tallCfg = null;
let inBytes = 0;
let maxPoints = 0;
let maxIndices = 0;
let maxFeatures = 0;
const minGens = new Map();
const minGenOf = (cid) => minGens.get(cid || 0) || 0;
let failed = false;
let pending = [];

let storePort = null;
let nextStoreId = 1;
const storeJobs = new Map(); // storeId -> { kind: 'get'|'fetch', ... }
const storeReqToId = new Map(); // main id -> storeId (for abort)

// Recycled packBuf pool returned by the main thread after WebGL upload,
// avoiding repeated multi-hundred-KiB ArrayBuffer allocations during pans.
const bufPool = [];
const MAX_POOL = 4;
const MAX_POOL_BYTES = 4 * 1024 * 1024;

function acquireBuf(total) {
  let best = -1;
  let bestLen = Infinity;
  const maxReuse = Math.max(total * 4, 256 * 1024);
  for (let i = 0; i < bufPool.length; i++) {
    const len = bufPool[i].byteLength;
    if (len >= total && len <= maxReuse && len < bestLen) {
      best = i;
      bestLen = len;
    }
  }
  if (best >= 0) {
    const buf = bufPool[best];
    bufPool.splice(best, 1);
    return buf;
  }
  return new ArrayBuffer(total);
}

function padRow(n, rowW) {
  return n <= 0 ? 0 : Math.ceil(n / rowW) * rowW;
}

function distRowW(n) {
  let w = 1;
  while (w < 1024 && w * w < n) w *= 2;
  return w;
}

function grow(cur, need) {
  return need <= cur ? cur : Math.max(need, cur + (cur >>> 1));
}

function ensureReserved(len, points, features, indices) {
  if (
    len <= inBytes &&
    points <= maxPoints &&
    indices <= maxIndices &&
    features <= maxFeatures
  ) {
    return;
  }
  const mp = grow(maxPoints, points);
  const mi = grow(maxIndices, indices);
  const mf = grow(maxFeatures, features);
  const minIn = Math.max(
    Math.ceil(mp / 8),
    Math.ceil(mf / 4),
    Math.ceil(mi / 12),
  );
  const ib = Math.max(minIn, grow(inBytes, len));
  if (exports_.td_reserve(ib, mp, mi, mf) !== 1) {
    throw new Error('tricodec.wasm: td_reserve failed');
  }
  inBytes = ib;
  maxPoints = mp;
  maxIndices = mi;
  maxFeatures = mf;
}

function applyMasks(dashed, offset) {
  exports_.td_clear_masks();
  if (dashed) {
    for (let i = 0; i + 1 < dashed.length; i += 2) {
      exports_.td_set_dashed(dashed[i], dashed[i + 1]);
    }
  }
  if (offset) {
    for (let i = 0; i + 1 < offset.length; i += 2) {
      exports_.td_set_offset(offset[i], offset[i + 1]);
    }
  }
}

const ROUND_FROM = Math.cos((42 * Math.PI) / 180);

// Exact port of web/slopes.ml: computes row-padded RG8 tall_rows and RGBA8
// slope_corners directly in the worker thread so upload_v3_decoded only runs
// texSubImage2D on pre-padded views.
function planTall(groupsView, gc) {
  if (!tallCfg || gc <= 0) return null;
  const { buckets, styleRows, slopeKind } = tallCfg;
  const nKeys = styleRows.length;
  const found = [];
  let tallPts = 0;
  let slopePts = 0;
  for (let k = 0; k < gc; k++) {
    const o = 9 * k;
    const cls = groupsView[o];
    const bucket = groupsView[o + 1];
    const pFirst = groupsView[o + 3];
    const pCount = groupsView[o + 4];
    const iCount = groupsView[o + 6];
    if (cls < 0 || bucket < 0 || bucket >= buckets || iCount <= 0 || pCount <= 0) continue;
    const key = cls * buckets + bucket;
    if (key >= nKeys) continue;
    const row = styleRows[key];
    if (row < 0) continue;
    const sk = cls < slopeKind.length ? slopeKind[cls] : 0;
    found.push({ key, row, pFirst, pCount, sk });
    tallPts += pCount;
    if (sk > 0) slopePts += pCount;
  }
  if (found.length === 0) return null;
  // Match Chunk_renderer.tall_runs iteration order (ascending key).
  found.sort((a, b) => a.key - b.key);
  return { found, tallPts, slopePts };
}

function writeTallTextures(plan, pointsView, originY, dst, oTallRows, tallRowsPadded, oSlopeCorners, slopeCornersPadded) {
  const { found, slopePts } = plan;
  const rowsBytes = 2 * tallRowsPadded;
  dst.fill(0, oTallRows, oTallRows + rowsBytes);
  let at = 0;
  for (let i = 0; i < found.length; i++) {
    const g = found[i];
    const lo = g.row & 255;
    const hi = (g.row >>> 8) & 255;
    let off = oTallRows + 2 * at;
    for (let j = 0; j < g.pCount; j++) {
      dst[off++] = lo;
      dst[off++] = hi;
    }
    at += g.pCount;
  }
  if (slopePts <= 0 || slopeCornersPadded <= 0) return;
  const { frameOriginY, slopeBase, slopeTop } = tallCfg;
  const ground = 1 / Math.cosh((frameOriginY + originY) / 6378137);
  const total = slopePts;
  const xs = new Float64Array(total);
  const ys = new Float64Array(total);
  const rise = new Float64Array(total);
  rise.fill(1);
  const nx = new Float64Array(total);
  const ny = new Float64Array(total);
  const nz = new Float64Array(total);
  nz.fill(1);
  const completed = new Uint8Array(total);  // as in Slopes
  const across = new Float64Array(total);
  let pow = 16;
  while (pow < total) pow *= 2;
  const mask = pow - 1;
  const last = new Int32Array(pow);
  last.fill(-1);
  const before = new Int32Array(total);
  before.fill(-1);
  const hash = (x, y) =>
    ((Math.imul(Math.round(x * 128) | 0, 73856093) ^
      Math.imul(Math.round(y * 128) | 0, 19349663)) &
      0x7fffffff) &
    mask;
  const ring = (flat, base, top, lo, hi) => {
    if (hi - lo < 3 || flat) return;
    const x0 = xs[lo], y0 = ys[lo];
    const dx = xs[lo + 1] - x0, dy = ys[lo + 1] - y0;
    const l = Math.sqrt(dx * dx + dy * dy);
    if (!(l > 0)) return;
    const ux = -dy / l, uy = dx / l;
    let low = Infinity, high = -Infinity;
    for (let o = lo; o < hi; o++) {
      const h = (xs[o] - x0) * ux + (ys[o] - y0) * uy;
      if (h < low) low = h;
      if (h > high) high = h;
    }
    const turned = -low > high;
    const side = turned ? -1 : 1;
    const from = turned ? -high : low;
    const upto = turned ? -low : high;
    const run = Math.max(1e-3, upto - from);
    const k = (top - base) / (run * ground);
    const n = Math.sqrt(1 + k * k);
    const fx = (-k * side * ux) / n;
    const fy = (-k * side * uy) / n;
    const fz = 1 / n;
    const f = Math.sqrt(fx * fx + fy * fy);
    // As in Slopes: the upper corners of a face of a dome are level, whatever the rounding,
    // and a corner rounded to the one below is at the top.
    const height = (o) => side * ((xs[o] - x0) * ux + (ys[o] - y0) * uy);
    const upper =
      hi - lo === 5 && Math.abs(height(lo + 2) - height(lo + 3)) <= 0.3 ? lo + 2 : -1;
    let both = -1;
    if (hi - lo === 4 && run <= 0.3) {
      const far = (o) => Math.sqrt((xs[o] - xs[lo + 2]) ** 2 + (ys[o] - ys[lo + 2]) ** 2);
      const d = far(lo + 1) - far(lo);
      both = d > 0.5 * l ? lo + 1 : d < -0.5 * l ? lo : -1;
    }
    // Those about as low as the foot are at the foot, and so at the top.
    const close = Math.min(0.3, 0.25 * run);
    const level = (h) => (h - from <= close ? 0 : upto - h <= close ? 1 : (h - from) / run);
    if (both >= 0) completed.fill(1, lo, hi);
    for (let o = lo; o < hi; o++) {
      const x = xs[o], y = ys[o];
      const p = o === hi - 1 && o > lo + 2 ? lo : o;  // the last point is the first one
      rise[o] =
        p === both || (both >= 0 && p === lo + 2)
          ? 1
          : upper < 0
            ? level(height(o))
            : p < upper
              ? 0
              : 1;
      nx[o] = fx;
      ny[o] = fy;
      nz[o] = fz;
      across[o] = f;
      const c = hash(x, y);
      before[o] = last[c];
      last[c] = o;
    }
  };
  let cur = 0;
  for (let gi = 0; gi < found.length; gi++) {
    const g = found[gi];
    if (g.sk === 0) continue;
    const flat = g.sk === 2;
    const base = slopeBase[g.key];
    const top = slopeTop[g.key];
    let start = cur;
    for (let j = 0; j <= g.pCount; j++) {
      const o = cur + j;
      let ends = j === g.pCount;
      if (!ends) {
        const pi = 2 * (g.pFirst + j);
        const x = pointsView[pi];
        xs[o] = x;
        ys[o] = pointsView[pi + 1];
        ends = !(x > -1e29 && x < 1e29);
      }
      if (ends) {
        ring(flat, base, top, start, o);
        start = o + 1;
      }
    }
    cur += g.pCount;
  }
  const cornersBytes = 4 * slopeCornersPadded;
  dst.fill(0, oSlopeCorners, oSlopeCorners + cornersBytes);
  dst.fill(255, oSlopeCorners, oSlopeCorners + 4 * total);
  const toByte = (v) => {
    const b = Math.round(255 * v);
    return b < 0 ? 0 : b > 255 ? 255 : b;
  };
  cur = 0;
  for (let gi = 0; gi < found.length; gi++) {
    const g = found[gi];
    if (g.sk === 0) continue;
    const flat = g.sk === 2;
    for (let j = 0; j < g.pCount; j++) {
      const o = cur + j;
      const px = xs[o], py = ys[o];
      if (px > -1e29 && px < 1e29) {
        const x = nx[o], y = ny[o];
        let sx = 0, sy = 0, sz = 0, has = false;
        if (!flat) {
          const a = across[o];
          let idx = last[hash(px, py)];
          while (idx >= 0) {
            if (xs[idx] === px && ys[idx] === py) {
              const x2 = nx[idx], y2 = ny[idx], b = across[idx];
              if (a * b > 0 && x * x2 + y * y2 >= ROUND_FROM * a * b) {
                has = true;
                sx += x2;
                sy += y2;
                sz += nz[idx];
              }
            }
            idx = before[idx];
          }
        }
        if (!has) {
          sx = x;
          sy = y;
          sz = nz[o];
        }
        const n = Math.max(1e-6, Math.sqrt(sx * sx + sy * sy + sz * sz));
        const off = oSlopeCorners + 4 * o;
        dst[off] = toByte(rise[o]);
        dst[off + 1] = toByte(0.5 + (0.5 * sx) / n);
        dst[off + 2] = toByte(0.5 + (0.5 * sy) / n);
        dst[off + 3] = completed[o]
          ? Math.min(127, toByte(0.5 - (0.5 * sz) / n))
          : toByte(0.5 + (0.5 * sz) / n);
      }
    }
    cur += g.pCount;
  }
}

// Exact port of web/bases.ml: the place where the ground is read for each building.
function writeBases(plan, pointsView, dst, oBases, basesPadded) {
  const { found } = plan;
  const { partKind } = tallCfg;
  const out = new Int16Array(dst.buffer, dst.byteOffset + oBases, 2 * basesPadded);
  out.fill(0);
  // Kinds: 0 whole, 1 standing, 2 raised, 3 face.
  const at = [], count = [], from = [], kind = [], area = [], mx = [], my = [];
  const x0s = [], y0s = [], x1s = [], y1s = [];
  const px = (i) => pointsView[2 * i], py = (i) => pointsView[2 * i + 1];
  const ring = (k, a, first, n) => {
    const x0 = px(first), y0 = py(first);
    let s = 0, sx = 0, sy = 0, lx = x0, hx = x0, ly = y0, hy = y0;
    for (let i = 1; i < n; i++) {
      const x = px(first + i), y = py(first + i);
      if (x < lx) lx = x;
      if (x > hx) hx = x;
      if (y < ly) ly = y;
      if (y > hy) hy = y;
      if (i > 1) {
        const ax = px(first + i - 1) - x0, ay = py(first + i - 1) - y0;
        const bx = x - x0, by = y - y0;
        const c = ax * by - bx * ay;
        s += c;
        sx += c * (ax + bx);
        sy += c * (ay + by);
      }
    }
    const wide = Math.abs(s) > 0.01;
    at.push(a); count.push(n); from.push(first); kind.push(k); area.push(0.5 * s);
    mx.push(wide ? x0 + sx / (3 * s) : 0.5 * (lx + hx));
    my.push(wide ? y0 + sy / (3 * s) : 0.5 * (ly + hy));
    x0s.push(lx); y0s.push(ly); x1s.push(hx); y1s.push(hy);
  };
  let cur = 0;
  for (const g of found) {
    const k = partKind[g.key];
    let start = 0;
    for (let i = 0; i <= g.pCount; i++) {
      if (i < g.pCount) {
        const x = px(g.pFirst + i);
        if (x > -1e29 && x < 1e29) continue;
      }
      if (i > start) ring(k, cur + start, g.pFirst + start, i - start);
      start = i + 1;
    }
    cur += g.pCount;
  }
  const n = at.length;
  const parent = new Int32Array(n);
  for (let i = 0; i < n; i++) parent[i] = i;
  const root = (i) => {
    while (parent[i] !== i) i = parent[i] = parent[parent[i]];
    return i;
  };
  const join = (i, j) => {
    i = root(i);
    j = root(j);
    if (i < j) parent[j] = i;
    else if (j < i) parent[i] = j;
  };
  const hole = new Uint8Array(n);
  let raised = false;
  for (let i = 0, o = 0; i < n; i++) {
    if (kind[i] >= 2) raised = true;
    if (i > 0 && kind[i] === kind[o] && area[i] * area[o] < 0 && x0s[i] >= x0s[o] &&
        x1s[i] <= x1s[o] && y0s[i] >= y0s[o] && y1s[i] <= y1s[o]) {
      hole[i] = 1;
      join(o, i);
    } else o = i;
  }
  if (raised) {
    const SIZE = 32;
    const cells = new Map(), corners = new Map();
    const add = (m, c, i) => {
      const l = m.get(c);
      if (!l) m.set(c, [i]);
      else if (l[l.length - 1] !== i) l.push(i);
    };
    const cell = (cx, cy) => (cx + 1048576) * 2097152 + (cy + 1048576);
    const corner = (i) =>
      (Math.round(px(i) * 128) + 33554432) * 67108864 + (Math.round(py(i) * 128) + 33554432);
    const lo = (v) => Math.floor(v / SIZE);
    for (let i = 0; i < n; i++) {
      if (kind[i] === 0 || hole[i]) continue;
      for (let j = from[i]; j < from[i] + count[i]; j++) add(corners, corner(j), i);
      if (kind[i] === 3) continue;
      for (let cx = lo(x0s[i]); cx <= lo(x1s[i]); cx++) {
        for (let cy = lo(y0s[i]); cy <= lo(y1s[i]); cy++) add(cells, cell(cx, cy), i);
      }
    }
    const inside = (r, x, y) => {
      if (!(x >= x0s[r] && x <= x1s[r] && y >= y0s[r] && y <= y1s[r])) return false;
      let c = false;
      const f = from[r], m = count[r];
      for (let i = 0, j = m - 1; i < m; j = i++) {
        const yi = py(f + i), yj = py(f + j);
        if (yi > y !== yj > y) {
          const xi = px(f + i);
          if (x < xi + ((y - yi) / (yj - yi)) * (px(f + j) - xi)) c = !c;
        }
      }
      return c;
    };
    for (let i = 0; i < n; i++) {
      if (kind[i] < 2 || hole[i]) continue;
      let any = false;
      for (const j of cells.get(cell(lo(mx[i]), lo(my[i]))) || []) {
        if (j !== i && inside(j, mx[i], my[i])) {
          any = true;
          join(i, j);
        }
      }
      if (any) continue;
      for (let j = from[i]; j < from[i] + count[i]; j++) {
        for (const r of corners.get(corner(j)) || []) join(i, r);
      }
    }
  }
  const w = new Float64Array(n), sx = new Float64Array(n), sy = new Float64Array(n);
  const add = (i, j) => {
    const a = Math.max(0.01, Math.abs(area[i]));
    w[j] += a;
    sx[j] += a * mx[i];
    sy[j] += a * my[i];
  };
  for (let i = 0; i < n; i++) if (!hole[i] && kind[i] < 2) add(i, root(i));
  const standing = w.map((v) => (v > 0 ? 1 : 0));
  for (let i = 0; i < n; i++) if (!hole[i] && !standing[root(i)]) add(i, root(i));
  const short = (v) => Math.max(-32768, Math.min(32767, Math.round(v / 0.25)));
  for (let i = 0; i < n; i++) {
    const j = root(i), bx = short(sx[j] / w[j]), by = short(sy[j] / w[j]);
    for (let k = at[i]; k < at[i] + count[i]; k++) {
      out[2 * k] = bx;
      out[2 * k + 1] = by;
    }
  }
}

function handleDecode(msg) {
  const { id, gen, chunk, buf, pos, len, points, features, fetchChunk } = msg;
  const cid = msg.client || 0;
  if (gen < minGenOf(cid)) return;
  try {
    if (pos < 0 || len < 0 || pos + len > buf.byteLength) {
      throw new Error(
        `tricodec.wasm: slice ${pos}+${len} out of ${buf.byteLength} bytes`,
      );
    }
    if (points < 0 || features < 0 || points > 8 * len || features > 4 * len) {
      throw new Error(
        `tricodec.wasm: ${points} points and ${features} features for a chunk of ${len} bytes`,
      );
    }
    const t0 = performance.now();
    const cap = 12 * len;
    const estIndices = Math.max(maxIndices, Math.min(cap, 3 * points));
    ensureReserved(len, points, features, estIndices);
    const inPtr = exports_.td_input();
    new Uint8Array(exports_.memory.buffer, inPtr, len).set(
      new Uint8Array(buf, pos, len),
    );
    let n = exports_.td_decode_v3(len, points, features);
    if (n === NEED_RESERVE) {
      const reqP = exports_.td_point_count();
      const reqI = exports_.td_index_count();
      const reqF = exports_.td_feature_count();
      if (reqP > 8 * len || reqF > 4 * len || reqI > 12 * len) {
        throw new Error(
          `tricodec.wasm: implausible required counts ${reqP}/${reqF}/${reqI} for ${len} bytes`,
        );
      }
      ensureReserved(len, reqP, reqF, reqI);
      n = exports_.td_decode_v3(len, points, features);
    }
    if (n < 0) {
      throw new Error(`tricodec.wasm: decoding error ${n}`);
    }
    const mem = exports_.memory.buffer;
    const np = exports_.td_point_count();
    const paddedPoints = Math.max(1024, padRow(np, 1024));
    const gc = exports_.td_group_count();
    const routeCount = exports_.td_route_count();
    const wide = exports_.td_index_bytes() === 4;
    const distCount = exports_.td_dist_count();
    const distPadded =
      distCount > 0 ? padRow(distCount, distRowW(distCount)) : 0;
    const offCount = exports_.td_offset_point_count();
    const offPadded = offCount > 0 ? padRow(offCount, distRowW(offCount)) : 0;
    const sliceCount = exports_.td_offset_slice_count();
    const groupsView = new Int32Array(mem, exports_.td_groups(), 9 * gc);
    const tallPlan = msg.noTall ? null : planTall(groupsView, gc);
    const tallRowsPadded = tallPlan ? padRow(tallPlan.tallPts, 1024) : 0;
    const slopeCornersPadded =
      tallPlan && tallPlan.slopePts > 0 ? padRow(tallPlan.slopePts, 1024) : 0;

    const pointsLen = 2 * paddedPoints * 4;
    const indicesLen = n * (wide ? 4 : 2);
    const groupsLen = 9 * gc * 4;
    const groupBoxesLen = 4 * gc * 4;
    const groupDistShiftsLen = gc * 4;
    const groupOffsetRangesLen = 2 * gc * 4;
    const distancesLen = distCount > 0 ? 2 * distPadded * 4 : 0;
    const offsetPointsLen = offCount > 0 ? 2 * offPadded * 4 : 0;
    const offsetSlicesLen = sliceCount > 0 ? 4 * sliceCount * 4 : 0;
    const tallRowsLen = tallRowsPadded > 0 ? 2 * tallRowsPadded : 0;
    const slopeCornersLen = slopeCornersPadded > 0 ? 4 * slopeCornersPadded : 0;
    const basesLen = 4 * tallRowsPadded;

    // Pack all output sections into a single 4-byte-aligned ArrayBuffer so
    // postMessage transfers 1 buffer per chunk instead of up to 11.
    const align4 = (x) => (x + 3) & ~3;
    let total = 0;
    const oPoints = total; total += align4(pointsLen);
    const oIndices = total; total += align4(indicesLen);
    const oSources = total; total += 8 * gc;
    const oRoutes = total; total += 16 * routeCount;
    const oGroups = total; total += align4(groupsLen);
    const oGroupBoxes = total; total += align4(groupBoxesLen);
    const oGroupDistShifts = total; total += align4(groupDistShiftsLen);
    const oGroupOffsetRanges = total; total += align4(groupOffsetRangesLen);
    const oDistances = total; total += align4(distancesLen);
    const oOffsetPoints = total; total += align4(offsetPointsLen);
    const oOffsetSlices = total; total += align4(offsetSlicesLen);
    const oTallRows = total; total += align4(tallRowsLen);
    const oSlopeCorners = total; total += align4(slopeCornersLen);
    const oBases = total; total += basesLen;

    const packBuf = acquireBuf(total);
    const dst = new Uint8Array(packBuf);
    const copy = (ptr, byteLen, off) => {
      if (byteLen > 0) dst.set(new Uint8Array(mem, ptr, byteLen), off);
    };
    copy(exports_.td_points(), pointsLen, oPoints);
    copy(exports_.td_indices(), indicesLen, oIndices);
    copy(exports_.td_source_ranges(), 8 * gc, oSources);
    copy(exports_.td_route_ranges(), 16 * routeCount, oRoutes);
    copy(exports_.td_groups(), groupsLen, oGroups);
    copy(exports_.td_group_boxes(), groupBoxesLen, oGroupBoxes);
    copy(exports_.td_group_dist_shifts(), groupDistShiftsLen, oGroupDistShifts);
    copy(exports_.td_group_offset_ranges(), groupOffsetRangesLen, oGroupOffsetRanges);
    copy(exports_.td_distances(), distancesLen, oDistances);
    copy(exports_.td_offset_points(), offsetPointsLen, oOffsetPoints);
    copy(exports_.td_offset_slices(), offsetSlicesLen, oOffsetSlices);
    const originY = exports_.td_origin_y();
    if (tallPlan) {
      const pointsView = new Float32Array(mem, exports_.td_points(), 2 * paddedPoints);
      writeTallTextures(
        tallPlan,
        pointsView,
        originY,
        dst,
        oTallRows,
        tallRowsPadded,
        oSlopeCorners,
        slopeCornersPadded,
      );
      writeBases(tallPlan, pointsView, dst, oBases, tallRowsPadded);
    }
    const decodeMs = performance.now() - t0;

    self.postMessage(
      {
        op: 'decoded',
        id,
        gen,
        chunk,
        fetchChunk: !!fetchChunk,
        tier: exports_.td_tier(),
        originX: exports_.td_origin_x(),
        originY,
        pointCount: np,
        paddedPoints,
        indexCount: n,
        wide,
        groupCount: gc,
        routeCount,
        oSources,
        oRoutes,
        distCount,
        distPadded,
        offCount,
        offPadded,
        sliceCount,
        tallRowsPadded,
        oTallRows,
        slopeCornersPadded,
        oSlopeCorners,
        oBases,
        decodeMs,
        packBuf,
        oPoints,
        oIndices,
        oGroups,
        oGroupBoxes,
        oGroupDistShifts,
        oGroupOffsetRanges,
        oDistances,
        oOffsetPoints,
        oOffsetSlices,
      },
      [packBuf],
    );
  } catch (e) {
    self.postMessage({
      op: 'error',
      id,
      gen,
      chunk,
      fetchChunk: !!fetchChunk,
      msg: String(e && e.message ? e.message : e),
    });
  }
}

function enqueueOrDecode(msg) {
  if (!exports_) pending.push(msg);
  else handleDecode(msg);
}

function onStoreMessage(ev) {
  const d = ev.data;
  if (!d) return;
  const job = storeJobs.get(d.id);
  if (!job) return;
  storeJobs.delete(d.id);
  storeReqToId.delete(job.id);
  if (failed || job.aborted || job.gen < minGenOf(job.client)) return;

  if (job.kind === 'get') {
    if (d.miss || d.error || !d.buf) {
      self.postMessage({ op: 'miss', id: job.id, gen: job.gen, chunk: job.chunk });
      return;
    }
    enqueueOrDecode({
      op: 'decode',
      id: job.id,
      gen: job.gen,
      client: job.client,
      noTall: job.noTall,
      chunk: job.chunk,
      buf: d.buf,
      pos: 0,
      len: job.len,
      points: job.points,
      features: job.features,
      fetchChunk: false,
    });
    return;
  }

  if (job.kind === 'fetch') {
    if (d.error) {
      if (!d.aborted) {
        self.postMessage({ op: 'fetchError', id: job.id, gen: job.gen, msg: d.error });
      }
      return;
    }
    const okItems = [];
    const okChunks = [];
    const staleChunks = [];
    const chunks = d.chunks || [];
    for (let k = 0; k < job.items.length; k++) {
      const [chunk, , , len, points, features] = job.items[k];
      const entry = chunks[k];
      const buf = entry && entry[1];
      if (buf) {
        okChunks.push(chunk);
        okItems.push({ chunk, buf, len, points, features });
      } else {
        staleChunks.push(chunk);
      }
    }
    self.postMessage({
      op: 'fetchDone',
      id: job.id,
      gen: job.gen,
      bytes: d.bytes,
      okChunks,
      staleChunks,
    });
    for (const item of okItems) {
      enqueueOrDecode({
        op: 'decode',
        id: job.id,
        gen: job.gen,
        client: job.client,
        noTall: job.noTall,
        chunk: item.chunk,
        buf: item.buf,
        pos: 0,
        len: item.len,
        points: item.points,
        features: item.features,
        fetchChunk: true,
      });
    }
  }
}

self.onmessage = (ev) => {
  const msg = ev.data;
  if (!msg) return;
  if (msg.op === 'init') {
    tallCfg = msg.tall || null;
    if (msg.storePort) {
      storePort = msg.storePort;
      storePort.onmessage = onStoreMessage;
    }
    const instP = msg.module
      ? WebAssembly.instantiate(msg.module, {})
      : WebAssembly.instantiate(msg.wasm, {}).then((r) => r.instance);
    instP
      .then((instance) => {
        const e = instance.exports;
        const v = e.td_version();
        if (v !== ABI_VERSION) {
          throw new Error(
            `tricodec.wasm: interface version ${v}, expected ${ABI_VERSION}`,
          );
        }
        exports_ = e;
        applyMasks(msg.dashed, msg.offset);
        if (msg.smoothClasses) {
          for (const cls of msg.smoothClasses) exports_.td_set_smooth(msg.smoothTier, cls);
        }
        const q = pending;
        pending = [];
        for (const m of q) {
          if (m.op === 'decode') handleDecode(m);
          else if (m.op === 'cancel') {
            const cid = m.client || 0;
            minGens.set(cid, Math.max(minGenOf(cid), m.gen));
          }
        }
      })
      .catch((err) => {
        failed = true;
        pending = [];
        storeJobs.clear();
        storeReqToId.clear();
        self.postMessage({
          op: 'failed',
          msg: String(err && err.message ? err.message : err),
        });
      });
    return;
  }
  if (failed) return;
  if (msg.op === 'recycle') {
    const b = msg.buf;
    if (b && b.byteLength > 0 && b.byteLength <= MAX_POOL_BYTES && bufPool.length < MAX_POOL) {
      bufPool.push(b);
    }
    return;
  }
  if (msg.op === 'cancel') {
    const cid = msg.client || 0;
    const mg = Math.max(minGenOf(cid), msg.gen);
    minGens.set(cid, mg);
    if (!exports_) {
      pending = pending.filter((m) => m.op !== 'decode' || (m.client || 0) !== cid || m.gen >= mg);
    }
    for (const [sid, job] of storeJobs.entries()) {
      if ((job.client || 0) === cid && job.gen < mg) {
        job.aborted = true;
        if (job.kind === 'fetch' && storePort) {
          storePort.postMessage({ op: 'abort', fetch: sid, id: -1 });
        }
      }
    }
    return;
  }
  if (msg.op === 'abortStore') {
    const sid = storeReqToId.get(msg.id);
    if (sid !== undefined) {
      const job = storeJobs.get(sid);
      if (job) job.aborted = true;
      storeReqToId.delete(msg.id);
    }
    return;
  }
  if (msg.op === 'abortFetch') {
    const sid = storeReqToId.get(msg.id);
    if (sid !== undefined) {
      const job = storeJobs.get(sid);
      if (job) job.aborted = true;
      storeReqToId.delete(msg.id);
      if (storePort) storePort.postMessage({ op: 'abort', fetch: sid, id: -1 });
    }
    return;
  }
  if (msg.op === 'decodeStore') {
    if (!storePort) {
      self.postMessage({ op: 'miss', id: msg.id, gen: msg.gen, chunk: msg.chunk });
      return;
    }
    const cid = msg.client || 0;
    if (msg.gen < minGenOf(cid)) return;
    const sid = nextStoreId++;
    storeJobs.set(sid, {
      kind: 'get',
      id: msg.id,
      gen: msg.gen,
      client: cid,
      noTall: !!msg.noTall,
      chunk: msg.chunk,
      len: msg.len,
      points: msg.points,
      features: msg.features,
      aborted: false,
    });
    storeReqToId.set(msg.id, sid);
    storePort.postMessage({
      op: 'get',
      id: sid,
      key: msg.key,
      length: msg.len,
      verify: !!msg.verify,
    });
    return;
  }
  if (msg.op === 'fetchDecode') {
    if (!storePort) {
      self.postMessage({
        op: 'fetchError',
        id: msg.id,
        gen: msg.gen,
        msg: 'decode_worker: no store port',
      });
      return;
    }
    const cid = msg.client || 0;
    if (msg.gen < minGenOf(cid)) return;
    const sid = nextStoreId++;
    storeJobs.set(sid, {
      kind: 'fetch',
      id: msg.id,
      gen: msg.gen,
      client: cid,
      noTall: !!msg.noTall,
      items: msg.items,
      aborted: false,
    });
    storeReqToId.set(msg.id, sid);
    storePort.postMessage({
      op: 'fetch',
      id: sid,
      url: msg.url,
      first: msg.first,
      last: msg.last,
      store: true,
      items: msg.items.map(([, key, offset, len]) => [key, offset, len]),
    });
    return;
  }
  if (msg.op === 'decode') {
    enqueueOrDecode(msg);
  }
};
