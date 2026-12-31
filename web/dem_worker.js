// DEMPACK2 directory reader, on-demand leaf pager, and Wasm tile decoder.
'use strict';

function xyz(id, z) {
  let d = id - (4 ** z - 1) / 3;
  let x = 0, y = 0;
  for (let s = 1; s < 2 ** z; s *= 2) {
    const rx = (d >> 1) & 1, ry = (d ^ rx) & 1;
    if (!ry) {
      if (rx) { x = s - 1 - x; y = s - 1 - y; }
      [x, y] = [y, x];
    }
    x += rx * s;
    y += ry * s;
    d >>>= 2;
  }
  return {z, x, y};
}

function check(ok) {
  if (!ok) throw Error('Invalid or unsupported DEMPACK2');
}

const HEX = Array.from({length: 256}, (_, i) => i.toString(16).padStart(2, '0'));
const MAX_TILES = (4 ** 16 - 1) / 3;

function storeKey(buffer, pos) {
  const b = new Uint8Array(buffer, pos, 16);
  let s = 's';
  for (let i = 0; i < 16; i++) s += HEX[b[i]];
  return s;
}

// Sparse overlays already fade to the base inside their original rectangle.
// Store its half-open bounds at maximum zoom in the last eight header bytes.
function footprint(view, max) {
  if (view.getBigUint64(56, true) === 0n) return null;
  const [left, top, right, bottom] = [56, 58, 60, 62].map(p => view.getUint16(p, true));
  check(left < right && top < bottom && right <= 2 ** max && bottom <= 2 ** max);
  return {left, top, right, bottom};
}

// Binary search for the part holding virtual byte offset.
function partOf(parts, offset) {
  let lo = 0, hi = parts.length;
  while (lo < hi) {
    const mid = (lo + hi) >>> 1;
    if (parts[mid] <= offset) lo = mid + 1;
    else hi = mid;
  }
  return lo;
}

function spanFitsPart(parts, total, offset, len) {
  if (!parts.length || len === 0) return offset + len <= total;
  const p = partOf(parts, offset);
  const stop = p < parts.length ? parts[p] : total;
  return offset + len <= stop;
}

// Only this root needs to be present at open. Each root record describes a
// disjoint Hilbert interval and authenticates one leaf of up to pageSize runs.
function pagedRoot(buffer) {
  const v = new DataView(buffer);
  check(buffer.byteLength >= 96 && new TextDecoder().decode(new Uint8Array(buffer, 0, 8)) === 'DEMPACK2');
  const min = v.getUint8(8), max = v.getUint8(9);
  const flags = v.getUint8(13);
  const pageSize = v.getUint16(14, true);
  const n = v.getUint32(16, true), runs = v.getUint32(20, true);
  const u64 = i => Number(v.getBigUint64(i, true));
  const leaves = u64(24), data = u64(32), length = u64(40), size = data + length;
  const count = v.getUint32(48, true), unique = v.getUint32(52, true);
  check(min <= max && max <= 15 && v.getUint16(10, true) === 256 && v.getUint8(12) === 2);
  check((flags === 0 || flags === 1) && pageSize > 0 && n > 0 && n <= runs && runs <= count);
  check(runs > (n - 1) * pageSize && runs <= n * pageSize && count <= MAX_TILES && unique <= runs);
  const rootEnd = 64 + n * 32;
  const parts = [];
  if (flags === 0) {
    check(leaves === rootEnd);
  } else {
    check(leaves >= rootEnd + 16 && (leaves - rootEnd) % 8 === 0 && leaves <= buffer.byteLength);
    const partCount = u64(rootEnd);
    check(partCount >= 1 && partCount <= 65535 && leaves === rootEnd + 8 + partCount * 8);
    let prev = leaves;
    for (let i = 0; i < partCount; i++) {
      const cut = u64(rootEnd + 8 + i * 8);
      check(cut >= prev && (i === 0 ? cut >= leaves : cut > prev) && cut < size);
      parts.push(cut);
      prev = cut;
    }
  }
  check(data === leaves + runs * 36 && leaves <= buffer.byteLength);
  const part0End = parts.length ? parts[0] : size;
  check(
    buffer.byteLength === leaves ||
    (flags === 0 && (buffer.byteLength === data || buffer.byteLength === size)) ||
    (flags === 1 && buffer.byteLength === part0End)
  );
  check(length >= 20 * unique && length <= 524287 * unique);
  let end = (4 ** min - 1) / 3, cursor = 0;
  const pages = [];
  for (let p = 64; p < rootEnd; p += 32) {
    const first = v.getUint32(p, true), stop = v.getUint32(p + 4, true);
    const runOffset = v.getUint32(p + 8, true), runCount = v.getUint32(p + 12, true);
    check(first >= end && first < stop && stop <= (4 ** (max + 1) - 1) / 3);
    check(runOffset === cursor && (p + 32 < rootEnd ? runCount === pageSize : runCount > 0 && runCount <= pageSize));
    const pageOffset = leaves + runOffset * 36, pageLen = runCount * 36;
    check(spanFitsPart(parts, size, pageOffset, pageLen));
    pages.push({first, stop, offset: pageOffset, len: pageLen, key: storeKey(buffer, p + 16)});
    end = stop;
    cursor += runCount;
  }
  check(cursor === runs);
  return {min, max, flags, pageSize, runs, leaves, data, size, count, unique, pages, parts,
          footprint: footprint(v, max), whole: flags === 0 && buffer.byteLength === size};
}

function readLeaf(root, page, buffer) {
  check(buffer.byteLength === page.len);
  const v = new DataView(buffer), rows = [];
  let end = page.first;
  for (let p = 0; p < page.len; p += 36) {
    const first = v.getUint32(p, true), run = v.getUint32(p + 4, true);
    const hi = v.getUint32(p + 12, true), index = v.getUint32(p + 16, true);
    check(first >= end && (p || first === page.first) && run > 0 && run <= root.count);
    end = first + run;
    check(end <= page.stop);
    if (hi >>> 31) {
      check(hi === 0x80000000 && Number.isFinite(v.getFloat32(p + 8, true)) && index === 0);
      check((v.getUint32(p + 20) | v.getUint32(p + 24) | v.getUint32(p + 28) | v.getUint32(p + 32)) === 0);
      rows.push({first, end, height: v.getFloat32(p + 8, true)});
    } else {
      const offset = root.data + v.getUint32(p + 8, true) + (hi & 4095) * 2 ** 32, len = hi >>> 12;
      check(index < root.unique && len >= 20 && offset + len <= root.size);
      check(spanFitsPart(root.parts, root.size, offset, len));
      rows.push({first, end, blob: {index, offset, len, key: storeKey(buffer, p + 20)}});
    }
  }
  check(end === page.stop);
  return rows;
}

// Return just the Hilbert intervals intersecting these XYZ rectangles.
// A completely covered quadrant contributes one interval at any scale.
function intervals(boxes) {
  const ranges = [];
  for (const {z, left, top, right, bottom} of boxes) {
    check([z, left, top, right, bottom].every(Number.isInteger) && z >= 0 && z <= 15);
    if (left >= right || top >= bottom) continue;
    function visit(first, width) {
      const {x, y} = xyz(first, z);
      const l = x & -width, t = y & -width;
      if (l >= right || t >= bottom || l + width <= left || t + width <= top) return;
      if (left <= l && top <= t && l + width <= right && t + width <= bottom) {
        const last = ranges.at(-1), end = first + width * width;
        if (last && last.end === first) last.end = end;
        else ranges.push({first, end});
      } else {
        const half = width / 2;
        for (let i = 0; i < 4; i++) visit(first + i * half * half, half);
      }
    }
    visit((4 ** z - 1) / 3, 2 ** z);
  }
  return ranges;
}

function pager(root, load, includeFlat = false) {
  const cache = new Map();
  let requests = 0;
  function get(page) {
    let promise = cache.get(page);
    if (promise) cache.delete(page);
    else {
      requests++;
      promise = load(page).then(async buf => {
        if (globalThis.crypto?.subtle)
          check(storeKey(await crypto.subtle.digest('SHA-256', buf), 0) === page.key);
        return readLeaf(root, page, buf);
      }).catch(error => {
        if (cache.get(page) === promise) cache.delete(page);
        throw error;
      });
    }
    cache.set(page, promise);
    if (cache.size > 32) cache.delete(cache.keys().next().value);
    return promise;
  }
  return async (boxes, region, halo = false) => {
    const ranges = intervals(boxes), pages = [];
    // Pin the neighbour directory pages needed to reconstruct blend masks
    // offline, but keep the payload filter on the original region.
    const pageRanges = halo ? intervals(boxes.map(({z, left, top, right, bottom}) =>
      ({z, left: left - 1, top: top - 1, right: right + 1, bottom: bottom + 1}))) : ranges;
    let cursor = 0;
    for (const r of pageRanges) {
      // Binary search past gaps, even on near-world archives.
      let hi = root.pages.length;
      while (cursor < hi) {
        const mid = (cursor + hi) >>> 1;
        if (root.pages[mid].stop <= r.first) cursor = mid + 1;
        else hi = mid;
      }
      while (cursor < root.pages.length && root.pages[cursor].first < r.end)
        pages.push(root.pages[cursor++]);
    }
    const blobs = new Map(), tiles = [];
    let j = 0, z = root.min;
    for (let i = 0; i < pages.length; i += 6) {
      const batch = await Promise.all(pages.slice(i, i + 6).map(get));
      for (const rows of batch) for (const {first, end, blob} of rows) {
        if (!blob && (region || !includeFlat)) continue;
        while (j < ranges.length && ranges[j].end <= first) j++;
        for (let k = j; k < ranges.length && ranges[k].first < end; k++) {
          const r = ranges[k];
          if (blob) blobs.set(blob.index, blob);
          if (region) break;
          for (let id = Math.max(first, r.first); id < Math.min(end, r.end); id++) {
            while (id >= (4 ** (z + 1) - 1) / 3) z++;
            tiles.push({...xyz(id, z), index: blob ? blob.index : -1});
          }
        }
      }
    }
    return {tiles, blobs: [...blobs.values()], pages, cached: cache.size, requests};
  };
}

// Full-file inspection for command-line checks. The browser uses pager().
function directory(buffer, includeFlat = false) {
  const root = pagedRoot(buffer);
  check(buffer.byteLength === root.size || buffer.byteLength === root.data);
  const tiles = [], blobs = [];
  let next = root.data, z = root.min, total = 0;
  for (const page of root.pages) {
    const bytes = buffer.slice(page.offset, page.offset + page.len);
    const hash = require('node:crypto').createHash('sha256').update(new Uint8Array(bytes));
    check('s' + hash.digest('hex').slice(0, 32) === page.key);
    for (const {first, end, blob} of readLeaf(root, page, bytes)) {
      total += end - first;
      check(total <= root.count);
      if (!blob) {
        if (includeFlat) for (let id = first; id < end; id++) {
          while (id >= (4 ** (z + 1) - 1) / 3) z++;
          tiles.push({...xyz(id, z), index: -1});
        }
        continue;
      }
      const {index, offset, len, key} = blob;
      if (index === blobs.length) {
        check(offset === next);
        next += len;
        blobs.push({offset, len, key});
      }
      const b = blobs[index];
      check(b && b.offset === offset && b.len === len && b.key === key);
      for (let id = first; id < end; id++) {
        while (id >= (4 ** (z + 1) - 1) / 3) z++;
        tiles.push({...xyz(id, z), index});
      }
    }
  }
  check(total === root.count && blobs.length === root.unique && next === root.size);
  return {min: root.min, max: root.max, footprint: root.footprint, whole: root.whole, tiles, blobs};
}

function unpack(bytes, wasm) {
  check(bytes.length >= 20 && bytes.length <= 524287);
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.length);
  const input = wasm.dem_input();
  new Uint8Array(wasm.memory.buffer, input, bytes.length).set(bytes);
  const output = wasm.dem_decode(bytes.length);
  check(output !== 0);
  return {base: view.getFloat32(8, true), step: view.getFloat32(12, true), output};
}

function decode(bytes, wasm) {
  const {base, step, output} = unpack(bytes, wasm);
  const samples = new Uint16Array(wasm.memory.buffer, output, 260 * 260).slice();
  return {base, step, samples};
}

// Seven floats per candidate, including the straight half-span in texels. Copy before the
// next decode reuses the worker's fixed-size Wasm arena.
function anchors(tile, wasm) {
  return copyAnchors(wasm, wasm.dem_labels(tile.base, tile.step));
}

function blendedAnchors({detail, parent, x, y, scale, mask, width}, wasm) {
  const coarse = unpack(new Uint8Array(parent), wasm);
  wasm.dem_save_parent();
  const fine = unpack(new Uint8Array(detail), wasm);
  const count = wasm.dem_blended_labels(fine.base, fine.step, coarse.base, coarse.step,
                                       scale, 256 * x, 256 * y, mask, width);
  return copyAnchors(wasm, count);
}

function copyAnchors(wasm, count) {
  return new Float32Array(wasm.memory.buffer, wasm.dem_anchors(), count * 7).slice();
}

if (typeof module !== 'undefined') module.exports = {directory, decode, anchors, blendedAnchors, pagedRoot, readLeaf, pager, xyz};
else {
  let wasm, pack, file, label, query;
  const waiting = new Map();
  let serial = 0;
  // Start fetching and compiling dem.wasm as soon as the worker loads so it
  // overlaps with the DEM manifest read on the main thread.
  const wasmReady = fetch(self.osmNgFiles?.['data/dem.wasm'] ?? 'data/dem.wasm')
    .then(async (response) => {
      if (!response.ok) throw Error('dem.wasm HTTP ' + response.status);
      const {instance} = await WebAssembly.instantiate(await response.arrayBuffer());
      return instance.exports;
    });
  wasmReady.catch(() => {});
  async function load(page) {
    if (file) return file.slice(page.offset, page.offset + page.len);
    const id = ++serial;
    return new Promise((resolve, reject) => {
      waiting.set(id, {resolve, reject});
      self.postMessage({page: id, ...page});
    });
  }
  self.onmessage = async ({data}) => {
    try {
      if (data.open) {
        label = data.labels;
        const root = pagedRoot(data.open);
        query = pager(root, load, data.includeFlat);
        pack = {min: root.min, max: root.max, footprint: root.footprint, whole: root.whole,
                unique: root.unique, paged: true, parts: root.parts, tiles: [], blobs: []};
        if (pack.whole) file = data.open;
        wasm = await wasmReady;
        self.postMessage(pack);
      } else if (data.page) {
        const job = waiting.get(data.page);
        if (!job) return;
        waiting.delete(data.page);
        if (data.buffer) job.resolve(data.buffer);
        else job.reject(Error('DEM directory page unavailable'));
      } else if (data.detail) {
        if (!wasm) throw Error('DEM worker not ready');
        const labels = blendedAnchors(data, wasm);
        self.postMessage({query: data.query, labels}, [labels.buffer]);
      } else if (data.query) {
        if (!query) throw Error('DEM worker not ready');
        self.postMessage({query: data.query, ...await query(data.boxes, data.region, data.halo)});
      } else {
        if (!wasm || !pack) throw Error('DEM worker not ready');
        const {index, reqId, buffer, offset, len} = data;
        check(file || buffer);
        const bytes = file ? new Uint8Array(file, offset, len) : new Uint8Array(buffer);
        check(bytes.length === len);
        const tile = decode(bytes, wasm);
        const wantLabels = data.labels !== undefined ? data.labels : label;
        const labels = wantLabels ? anchors(tile, wasm) : new Float32Array();
        // Keep compressed inputs only for stacks needing cross-pack or cross-zoom labels.
        // Never transfer the worker's entire archive for a whole-file read.
        const payload = data.retain ? (file ? bytes.slice().buffer : buffer) : null;
        const transfers = [tile.samples.buffer, labels.buffer];
        if (payload) transfers.push(payload);
        self.postMessage({index, reqId, ...tile, labels, payload}, transfers);
      }
    } catch (e) {
      self.postMessage({error: String(e), index: data.index, reqId: data.reqId, query: data.query});
    }
  };
}
