// node dem-rs/tests/regions.mjs REFERENCE.dempack PART1.dempack PART2.dempack ...
// Compare tile payloads independently of pack-local offsets and deduplication.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {directory} from '../../web/dem_worker.js';

function payloads(path) {
  const file = Buffer.from(Uint8Array.from(readFileSync(path)).buffer);
  const {tiles, blobs} = directory(file.buffer);
  const entries = new Map();
  for (const {z, x, y, index} of tiles) {
    const {offset, len} = blobs[index];
    entries.set(`${z}/${x}/${y}`, file.subarray(offset, offset+len));
  }
  // The viewer omits inline constant tiles. Include them by Hilbert ID
  // and compare their float32 heights bit for bit, even across run splits.
  const leaves = Number(file.readBigUInt64LE(24));
  const end = Number(file.readBigUInt64LE(32)) - (file[13] === 2 ? 16*blobs.length : 0);
  for (let p = leaves; p < end; p += file[13] === 6 ? 36 : 16) {
    if (file.readUInt32LE(p+12) !== 0x80000000) continue;
    const first = file.readUInt32LE(p), run = file.readUInt32LE(p+4);
    for (let i = 0; i < run; i++) entries.set(first+i, file.subarray(p+8, p+12));
  }
  assert.equal(entries.size, file.readUInt32LE(48));
  return entries;
}

const [reference, ...parts] = process.argv.slice(2);
assert(parts.length >= 2, 'expected a reference pack and at least two partitions');
const remaining = payloads(reference);
const total = remaining.size;
let changed = 0;
for (const path of parts) {
  for (const [key, payload] of payloads(path)) {
    const expected = remaining.get(key);
    assert(expected, `${path}: unexpected or repeated tile ${key}`);
    if (!expected.equals(payload)) changed++;
    remaining.delete(key);
  }
}
assert.equal(remaining.size, 0, 'partitions omit reference tiles');
assert.equal(changed, 0, `${changed} of ${total} tiles differ from the reference`);
console.log(`${parts.length} partitions, ${total} byte-identical tiles`);
