// Regional DEMPACK1. Large directories load on demand. A legacy pack
// (no hashes) or an HTTP server ignoring Range supplies the whole file.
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
  if (!ok) throw Error('Invalid or unsupported regional DEMPACK1');
}

const HEX = Array.from({length: 256}, (_, i) => i.toString(16).padStart(2, '0'));

// Flag 6: only this root needs to be present at open. Each root record
// describes a disjoint Hilbert interval and authenticates one leaf.
function storeKey(buffer, pos) {
  const b = new Uint8Array(buffer, pos, 16);
  let s = 's';
  for (let i = 0; i < 16; i++) s += HEX[b[i]];
  return s;
}

// Sparse overlays already fade to the base inside their original rectangle.
// Store its half-open bounds at maximum zoom in the last eight header bytes.
function footprint(view, max) {
  if (view.getBigUint64(56,true) === 0n) return null;
  const [left,top,right,bottom] = [56,58,60,62].map(p => view.getUint16(p,true));
  check(view.getUint8(13) !== 0 && left<right && top<bottom && right<=2**max && bottom<=2**max);
  return {left,top,right,bottom};
}

function pagedRoot(buffer) {
  const v = new DataView(buffer);
  check(buffer.byteLength >= 96 && new TextDecoder().decode(new Uint8Array(buffer, 0, 8)) === 'DEMPACK1');
  const min = v.getUint8(8), max = v.getUint8(9), n = v.getUint16(14, true);
  const u64 = i => Number(v.getBigUint64(i, true));
  const leaves = u64(24), data = u64(32), size = data + u64(40);
  const count = v.getUint32(48, true), unique = v.getUint32(52, true);
  check(min <= max && max <= 15 && v.getUint16(10,true) === 256 && v.getUint8(12) === 2);
  check(v.getUint8(13) === 6 && n > 0 && u64(16) === 64 && leaves === 64 + n*32);
  check(count > 0 && count <= 65535*256 && unique <= count && leaves <= buffer.byteLength);
  check(buffer.byteLength === leaves || buffer.byteLength === size || buffer.byteLength === data);
  check(data <= leaves + count*36 && size >= data + 20*unique && size <= data + 524287*unique);
  let end = (4**min-1)/3, offset = leaves;
  const pages = [];
  for (let p = 64; p < leaves; p += 32) {
    const first = v.getUint32(p,true), stop = v.getUint32(p+4,true), len = v.getUint32(p+12,true);
    check(first >= end && first < stop && stop <= (4**(max+1)-1)/3);
    check(v.getUint32(p+8,true) === offset-leaves && len > 0 && len <= 256*36 && len%36 === 0);
    pages.push({first,stop,offset,len,key:storeKey(buffer,p+16)});
    end = stop;
    offset += len;
  }
  check(offset === data);
  return {min,max,data,size,count,unique,pages,footprint:footprint(v,max),whole:buffer.byteLength === size};
}

function readLeaf(root, page, buffer) {
  check(buffer.byteLength === page.len);
  const v = new DataView(buffer), rows = [];
  let end = page.first;
  for (let p = 0; p < page.len; p += 36) {
    const first = v.getUint32(p,true), run = v.getUint32(p+4,true);
    const hi = v.getUint32(p+12,true), index = v.getUint32(p+16,true);
    check(first >= end && (p || first === page.first) && run > 0 && run <= root.count);
    end = first + run;
    check(end <= page.stop);
    if (hi >>> 31) {
      check(hi === 0x80000000 && Number.isFinite(v.getFloat32(p+8,true)) && index === 0);
      rows.push({first,end,height:v.getFloat32(p+8,true)});
    } else {
      const offset = root.data + v.getUint32(p+8,true) + (hi & 4095)*2**32, len = hi >>> 12;
      check(index < root.unique && len >= 20 && offset + len <= root.size);
      rows.push({first,end,blob:{index,offset,len,key:storeKey(buffer,p+20)}});
    }
  }
  check(end === page.stop);
  return rows;
}

// Return just the Hilbert intervals intersecting these XYZ rectangles.
// A completely covered quadrant contributes one interval at any scale.
function intervals(boxes) {
  const ranges = [];
  for (const {z,left,top,right,bottom} of boxes) {
    check([z,left,top,right,bottom].every(Number.isInteger) && z >= 0 && z <= 15);
    if (left >= right || top >= bottom) continue;
    function visit(first, width) {
      const {x,y} = xyz(first,z);
      const l = x & -width, t = y & -width;
      if (l >= right || t >= bottom || l+width <= left || t+width <= top) return;
      if (left <= l && top <= t && l+width <= right && t+width <= bottom) {
        const last = ranges.at(-1), end = first+width*width;
        if (last && last.end === first) last.end = end;
        else ranges.push({first,end});
      } else {
        const half = width/2;
        for (let i=0; i<4; i++) visit(first+i*half*half,half);
      }
    }
    visit((4**z-1)/3,2**z);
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
          check(storeKey(await crypto.subtle.digest('SHA-256',buf),0) === page.key);
        return readLeaf(root,page,buf);
      }).catch(error => {
        if (cache.get(page) === promise) cache.delete(page);
        throw error;
      });
    }
    cache.set(page,promise);
    if (cache.size > 32) cache.delete(cache.keys().next().value);
    return promise;
  }
  return async (boxes, region, halo = false) => {
    const ranges = intervals(boxes), pages = [];
    // Pin the neighbour directory pages needed to reconstruct blend masks
    // offline, but keep the payload filter on the original region.
    const pageRanges = halo ? intervals(boxes.map(({z,left,top,right,bottom}) =>
      ({z,left:left-1,top:top-1,right:right+1,bottom:bottom+1}))) : ranges;
    let cursor = 0;
    for (const r of pageRanges) {
      // Binary search past gaps, even on near-world archives.
      let hi = root.pages.length;
      while (cursor < hi) {
        const mid = (cursor+hi) >>> 1;
        if (root.pages[mid].stop <= r.first) cursor = mid+1;
        else hi = mid;
      }
      while (cursor < root.pages.length && root.pages[cursor].first < r.end)
        pages.push(root.pages[cursor++]);
    }
    const blobs = new Map(), tiles = [];
    let j = 0, z = root.min;
    for (let i=0; i<pages.length; i+=6) {
      const batch = await Promise.all(pages.slice(i,i+6).map(get));
      for (const rows of batch) for (const {first,end,blob} of rows) {
        if (!blob && (region || !includeFlat)) continue;
        while (j < ranges.length && ranges[j].end <= first) j++;
        for (let k=j; k<ranges.length && ranges[k].first<end; k++) {
          const r = ranges[k];
          if (blob) blobs.set(blob.index,blob);
          if (region) break;
          for (let id=Math.max(first,r.first); id<Math.min(end,r.end); id++) {
            while (id >= (4**(z+1)-1)/3) z++;
            tiles.push({...xyz(id,z),index:blob ? blob.index : -1});
          }
        }
      }
    }
    return {tiles,blobs:[...blobs.values()],pages,cached:cache.size,requests};
  };
}

// Full-file inspection for command-line checks. The browser uses pager().
function fullPaged(buffer, includeFlat) {
  const root = pagedRoot(buffer);
  check(buffer.byteLength === root.size || buffer.byteLength === root.data);
  const tiles = [], blobs = [];
  let next = root.data, z = root.min, total = 0;
  for (const page of root.pages) {
    const bytes = buffer.slice(page.offset,page.offset+page.len);
    const hash = require('node:crypto').createHash('sha256').update(new Uint8Array(bytes));
    check('s' + hash.digest('hex').slice(0,32) === page.key);
    for (const {first,end,blob} of readLeaf(root,page,bytes)) {
      total += end-first;
      check(total <= root.count);
      if (!blob) {
        if (includeFlat) for (let id=first; id<end; id++) {
          while (id >= (4**(z+1)-1)/3) z++;
          tiles.push({...xyz(id,z),index:-1});
        }
        continue;
      }
      const {index,offset,len,key} = blob;
      if (index === blobs.length) {
        check(offset === next);
        next += len;
        blobs.push({offset,len,key});
      }
      const b = blobs[index];
      check(b && b.offset === offset && b.len === len && b.key === key);
      for (let id=first; id<end; id++) {
        while (id >= (4**(z+1)-1)/3) z++;
        tiles.push({...xyz(id,z),index});
      }
    }
  }
  check(total === root.count && blobs.length === root.unique && next === root.size);
  return {min:root.min,max:root.max,footprint:root.footprint,whole:root.whole,tiles,blobs};
}

function directory(buffer, includeFlat = false) {
  if (buffer.byteLength >= 64 && new DataView(buffer).getUint8(13) === 6) return fullPaged(buffer, includeFlat);
  const view = new DataView(buffer);
  const u16 = i => view.getUint16(i, true);
  const u32 = i => view.getUint32(i, true);
  const u64 = i => Number(view.getBigUint64(i, true));
  const f32 = i => view.getFloat32(i, true);
  check(buffer.byteLength >= 96 && new TextDecoder().decode(new Uint8Array(buffer, 0, 8)) === 'DEMPACK1');
  const min = view.getUint8(8), max = view.getUint8(9);
  const data = u64(32), count = u32(48), unique = u32(52);
  const flags = view.getUint8(13), hashed = flags === 2;
  const pages = u16(14), leaves = u64(24), size = data + u64(40);
  const whole = size === buffer.byteLength;
  check((flags === 0 || hashed) && (whole || (hashed && data === buffer.byteLength)));
  check(min <= max && max <= 15 && u16(10) === 256 && view.getUint8(12) === 2);
  check(count > 0 && count <= 16384 && unique <= count && pages > 0 && pages <= 64);
  check(u64(16) === 64 && leaves === 64 + 16 * pages);
  const hashes = data - (hashed ? 16 * unique : 0);
  let cursor = leaves;
  for (let r = 64; r < leaves; r += 16) {
    const n = u32(r + 12);
    // Older single-page packs can have up to 1024 entries per leaf.
    check(n > 0 && n <= 1024 && cursor + 16 * n <= hashes);
    check(u32(r + 4) === cursor - leaves && u32(r + 8) === 16 * n && u32(r) === u32(cursor));
    cursor += 16 * n;
  }
  check(cursor === hashes && hashes - leaves <= 16 * count);

  const tiles = [], blobs = [], seen = new Map();
  let end = (4 ** min - 1) / 3, total = 0, next = data, z = min;
  for (let p = leaves; p < hashes; p += 16) {
    const first = u32(p), run = u32(p + 4), hi = u32(p + 12);
    check(first >= end && run > 0);
    end = first + run;
    total += run;
    check(total <= count && end <= (4 ** (max + 1) - 1) / 3);
    if (hi >>> 31) {
      check(hi === 0x80000000 && Number.isFinite(f32(p + 8)));
      // In an overlay a constant tile masks lower-priority relief.
      if (includeFlat) for (let id=first; id<end; id++) {
        while (id >= (4 ** (z + 1) - 1) / 3) z++;
        tiles.push({...xyz(id, z), index:-1});
      }
      continue;
    }
    const offset = data + u32(p + 8) + (hi & 4095) * 2 ** 32, len = hi >>> 12;
    check(len >= 20 && offset + len <= size);
    let index = seen.get(offset);
    if (index === undefined) {
      index = blobs.length;
      check(offset === next && index < unique);
      next += len;
      let key = '';
      if (hashed) {
        const bytes = new Uint8Array(buffer, hashes + index * 16, 16);
        key = 's' + Array.from(bytes, b => b.toString(16).padStart(2, '0')).join('');
      }
      seen.set(offset, index);
      blobs.push({offset, len, key});
    }
    check(blobs[index].len === len);
    for (let id = first; id < end; id++) {
      while (id >= (4 ** (z + 1) - 1) / 3) z++;
      tiles.push({...xyz(id, z), index});
    }
  }
  check(total === count && blobs.length === unique && next === size);
  return {min, max, tiles, blobs, whole, footprint:footprint(view,max)};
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
                                       scale, 256*x, 256*y, mask, width);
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
  async function load(page) {
    if (file) return file.slice(page.offset,page.offset+page.len);
    const id = ++serial;
    return new Promise((resolve,reject) => {
      waiting.set(id,{resolve,reject});
      self.postMessage({page:id,...page});
    });
  }
  self.onmessage = async ({data}) => {
    try {
      if (data.open) {
        label = data.labels;
        if (data.open.byteLength >= 14 && new Uint8Array(data.open)[13] === 6) {
          const root = pagedRoot(data.open);
          query = pager(root,load,data.includeFlat);
          pack = {min:root.min,max:root.max,footprint:root.footprint,whole:root.whole,unique:root.unique,
                  paged:true,tiles:[],blobs:[]};
        } else pack = directory(data.open,data.includeFlat);
        if (pack.whole) file = data.open;
        const response = await fetch('data/dem.wasm');
        if (!response.ok) throw Error('dem.wasm HTTP ' + response.status);
        const {instance} = await WebAssembly.instantiate(await response.arrayBuffer());
        wasm = instance.exports;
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
        self.postMessage({query:data.query, labels}, [labels.buffer]);
      } else if (data.query) {
        if (!query) throw Error('DEM worker not ready');
        self.postMessage({query:data.query,...await query(data.boxes,data.region,data.halo)});
      } else {
        if (!wasm || !pack) throw Error('DEM worker not ready');
        const {index, buffer} = data;
        const desc = query ? data : pack.blobs[index];
        check(desc && (file || buffer));
        const {offset, len} = desc;
        const bytes = file ? new Uint8Array(file, offset, len) : new Uint8Array(buffer);
        check(bytes.length === len);
        const tile = decode(bytes, wasm);
        const labels = label ? anchors(tile, wasm) : new Float32Array();
        // Keep compressed inputs only for stacks needing cross-pack labels.
        // Never transfer the worker's entire archive for a whole-file read.
        const payload = data.retain ? (file ? bytes.slice().buffer : buffer) : null;
        const transfers = [tile.samples.buffer, labels.buffer];
        if (payload) transfers.push(payload);
        self.postMessage({index, ...tile, labels, payload}, transfers);
      }
    } catch (e) {
      self.postMessage({error: String(e), index: data.index, query:data.query});
    }
  };
}
