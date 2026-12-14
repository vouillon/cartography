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
  const hashes = 80 + u32(72), size = data + u64(40);
  const whole = size === buffer.byteLength;
  check((flags === 0 || hashed) && (whole || (hashed && data === buffer.byteLength)));
  check(min <= max && max <= 15 && u16(10) === 256 && view.getUint8(12) === 2 && u16(14) === 1);
  check(u64(16) === 64 && u64(24) === 80 && u64(56) === 0);
  check(count > 0 && count <= 1024 && unique <= count && u32(76) <= count);
  check(u32(68) === 0 && u32(72) === 16 * u32(76) && data === hashes + (hashed ? 16 * unique : 0) && u32(64) === u32(80));

  const tiles = [], blobs = [], seen = new Map();
  let end = (4 ** min - 1) / 3, total = 0, next = data, z = min;
  for (let p = 80; p < hashes; p += 16) {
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

if (typeof module !== 'undefined') module.exports = {directory, decode};
else {
  let wasm, pack, file;
  self.onmessage = async ({data}) => {
    try {
      if (data.open) {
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
        self.postMessage({index, ...tile}, [tile.samples.buffer]);
      }
    } catch (e) {
      self.postMessage({error: String(e), index: data.index});
    }
  };
}
