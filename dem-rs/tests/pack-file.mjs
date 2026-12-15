// Test helpers for archives too large to load into a single ArrayBuffer.
import assert from 'node:assert/strict';
import {closeSync, fstatSync, openSync, readSync} from 'node:fs';

export function range(fd, offset, length) {
  const b = new Uint8Array(length);
  let pos = 0;
  while (pos < length) {
    const n = readSync(fd, b, pos, length-pos, offset+pos);
    assert(n > 0, 'short DEM range');
    pos += n;
  }
  return b;
}

export function inspect(path) {
  const fd = openSync(path, 'r');
  try {
    const size = fstatSync(fd).size;
    const h = new DataView(range(fd,0,64).buffer);
    const data = Number(h.getBigUint64(32,true));
    assert.equal(data + Number(h.getBigUint64(40,true)), size);
    // The hashless legacy reader requires the entire pack.
    const bytes = range(fd, 0, h.getUint8(13) === 0 ? size : data);
    return {size,bytes};
  } finally {
    closeSync(fd);
  }
}
