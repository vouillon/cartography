// Regional DEMPACK1. Only the directory stays resident. A legacy pack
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

function directory(buffer) {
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
  check(u64(16) === 64 && leaves === 64 + 16 * pages && u64(56) === 0);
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
  return {min, max, tiles, blobs, whole};
}

function decode(bytes, wasm) {
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.length);
  const input = wasm.dem_input();
  new Uint8Array(wasm.memory.buffer, input, bytes.length).set(bytes);
  const output = wasm.dem_decode(bytes.length);
  check(output !== 0);
  const samples = new Uint16Array(wasm.memory.buffer, output, 260 * 260).slice();
  return {base: view.getFloat32(8, true), step: view.getFloat32(12, true), samples};
}

// Seven floats per candidate, including the straight half-span in texels. Copy before the
// next decode reuses the worker's fixed-size Wasm arena.
function anchors(tile, wasm) {
  const count = wasm.dem_labels(tile.base, tile.step);
  return new Float32Array(wasm.memory.buffer, wasm.dem_anchors(), count * 7).slice();
}

if (typeof module !== 'undefined') module.exports = {directory, decode, anchors};
else {
  let wasm, pack, file, label;
  self.onmessage = async ({data}) => {
    try {
      if (data.open) {
        label = data.labels;
        pack = directory(data.open);
        if (pack.whole) file = data.open;
        const response = await fetch('data/dem.wasm');
        if (!response.ok) throw Error('dem.wasm HTTP ' + response.status);
        const {instance} = await WebAssembly.instantiate(await response.arrayBuffer());
        wasm = instance.exports;
        self.postMessage(pack);
      } else {
        const {index, buffer} = data;
        const {offset, len} = pack.blobs[index];
        const bytes = file ? new Uint8Array(file, offset, len) : new Uint8Array(buffer);
        check(bytes.length === len);
        const tile = decode(bytes, wasm);
        const labels = label ? anchors(tile, wasm) : new Float32Array();
        self.postMessage({index, ...tile, labels}, [tile.samples.buffer, labels.buffer]);
      }
    } catch (e) {
      self.postMessage({error: String(e), index: data.index});
    }
  };
}
