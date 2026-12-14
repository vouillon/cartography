// Regional DEMPACK1 reader. Its complete directory and all unique R16UI
// slices fit in memory. Constant tiles need no slice or draw call.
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

function unpack(buffer, wasm) {
  const view = new DataView(buffer);
  const u16 = i => view.getUint16(i, true);
  const u32 = i => view.getUint32(i, true);
  const u64 = i => Number(view.getBigUint64(i, true));
  const f32 = i => view.getFloat32(i, true);
  const check = ok => { if (!ok) throw Error('Invalid or unsupported regional DEMPACK1'); };
  check(buffer.byteLength >= 96 && new TextDecoder().decode(new Uint8Array(buffer, 0, 8)) === 'DEMPACK1');
  const min = view.getUint8(8), max = view.getUint8(9);
  const data = u64(32), count = u32(48), unique = u32(52);
  check(min <= max && max <= 15 && u16(10) === 256 && u16(12) === 2 && u16(14) === 1);
  check(u64(16) === 64 && u64(24) === 80 && u64(56) === 0 && data + u64(40) === buffer.byteLength);
  check(count > 0 && count <= 128 && unique <= count && u32(76) <= count);
  check(u32(68) === 0 && u32(72) === 16 * u32(76) && data === 80 + u32(72) && u32(64) === u32(80));

  const tiles = [], slices = [], seen = new Map();
  let end = (4 ** min - 1) / 3, total = 0, next = data, z = min;
  for (let p = 80; p < data; p += 16) {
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
    check(len >= 20 && offset + len <= buffer.byteLength);
    let slice = seen.get(offset);
    if (!slice) {
      check(offset === next && slices.length < unique);
      next += len;
      const input = wasm.dem_input();
      new Uint8Array(wasm.memory.buffer, input, len).set(new Uint8Array(buffer, offset, len));
      const output = wasm.dem_decode(len);
      check(output !== 0);
      slice = {slot: slices.length, len};
      seen.set(offset, slice);
      slices.push(new Uint16Array(wasm.memory.buffer, output, 260 * 260).slice());
    }
    check(slice.len === len);
    for (let id = first; id < end; id++) {
      while (id >= (4 ** (z + 1) - 1) / 3) z++;
      tiles.push({...xyz(id, z), slot: slice.slot, base: f32(offset + 8), step: f32(offset + 12)});
    }
  }
  check(total === count && slices.length === unique && next === buffer.byteLength);
  return {min, max, tiles, slices};
}

if (typeof module !== 'undefined') module.exports = {unpack}; // Node tests
else self.onmessage = async ({data}) => {
  try {
    const response = await fetch('data/dem.wasm');
    if (!response.ok) throw Error('dem.wasm HTTP ' + response.status);
    const {instance} = await WebAssembly.instantiate(await response.arrayBuffer());
    const pack = unpack(data, instance.exports);
    self.postMessage(pack, pack.slices.map(s => s.buffer));
  } catch (e) {
    self.postMessage({error: String(e)});
  }
};
