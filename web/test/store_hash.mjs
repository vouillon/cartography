// Checks web/store_hash.js (the hashes of the offline store) against the files the
// build wrote: every chunk of a chunked map against the BLAKE2b-128 of its manifest, and
// every chunk of a routing cell pack against the hash64 of its manifest; also BLAKE2b-128
// of a few strings against Python's hashlib (values below). Prints the throughput.
//
//   node web/test/store_hash.mjs [NAME.map ...] [NAME.rcells ...]
//
// Exit code 1 on any difference.

import { readFileSync, openSync, readSync, closeSync, fstatSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import vm from 'node:vm';

const here = dirname(fileURLToPath(import.meta.url));
vm.runInThisContext(readFileSync(join(here, '..', 'store_hash.js'), 'utf8'));
const { blake2b128, hash64 } = globalThis.StoreHash;

let failures = 0;
const fail = (m) => { failures++; console.log('FAIL ' + m); };

// python3 -c "import hashlib; print(hashlib.blake2b(b'...', digest_size=16).hexdigest())"
const known = [
  ['', 'cae66941d9efbd404e4d88758ea67670'],
  ['abc', 'cf4ab791c62b8d2b2109c90275287816'],
  ['a'.repeat(128), null],
  ['a'.repeat(129), null],
];
for (const [s, want] of known) {
  const got = blake2b128(new TextEncoder().encode(s));
  if (want && got !== want) fail(`blake2b128(${JSON.stringify(s.slice(0, 10))}...) = ${got}, expected ${want}`);
}

// A section container (osm/render/format/container.mli): { name: { dtype, offset, count } }.
function sections(buf) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const n = dv.getUint32(12, true);
  const out = {};
  for (let i = 0; i < n; i++) {
    const e = 32 + 48 * i;
    const name = new TextDecoder().decode(buf.subarray(e, e + 24)).replace(/\0+$/, '');
    out[name] = { dtype: dv.getUint32(e + 24, true), offset: Number(dv.getBigUint64(e + 32, true)), count: Number(dv.getBigUint64(e + 40, true)) };
  }
  return { dv, out };
}

function readRange(fd, offset, length) {
  const b = Buffer.alloc(length);
  readSync(fd, b, 0, length, offset);
  return new Uint8Array(b.buffer, b.byteOffset, length);
}

for (const file of process.argv.slice(2)) {
  const man = new Uint8Array(readFileSync(file));
  const { dv, out } = sections(man);
  let n = 0, bytes = 0, ms = 0;
  if (file.endsWith('.map')) {
    const data = join(dirname(file), new TextDecoder().decode(man.subarray(out.data_file.offset, out.data_file.offset + out.data_file.count)));
    const fd = openSync(data, 'r');
    const chunks = out.chunks.count / 8;
    for (let i = 0; i < chunks; i++) {
      const off = dv.getFloat64(out.chunks.offset + 64 * i, true), len = dv.getFloat64(out.chunks.offset + 64 * i + 8, true);
      const want = Array.from(man.subarray(out.chunk_hash.offset + 16 * i, out.chunk_hash.offset + 16 * i + 16), (b) => b.toString(16).padStart(2, '0')).join('');
      const b = readRange(fd, off, len);
      const t0 = performance.now();
      const got = blake2b128(b);
      ms += performance.now() - t0;
      n++; bytes += len;
      if (got !== want) fail(`${file} chunk ${i}: ${got} != ${want}`);
    }
    closeSync(fd);
    console.log(`${file}: ${n} chunks, BLAKE2b-128 equal to the manifest's: ${failures === 0}; ${(bytes / 1048576 / (ms / 1000)).toFixed(0)} MB/s`);
  } else {
    const fd = openSync(file.replace(/\.rcells$/, '.rchunks'), 'r');
    const chunks = out.chunk_offset.count - 1;
    for (let i = 0; i < chunks; i++) {
      const off = dv.getFloat64(out.chunk_offset.offset + 8 * i, true), end = dv.getFloat64(out.chunk_offset.offset + 8 * i + 8, true);
      const lo = dv.getUint32(out.chunk_hash.offset + 8 * i, true), hi = dv.getUint32(out.chunk_hash.offset + 8 * i + 4, true);
      const want = hi.toString(16).padStart(8, '0') + lo.toString(16).padStart(8, '0');
      const b = readRange(fd, off, end - off);
      const t0 = performance.now();
      const got = hash64(b);
      ms += performance.now() - t0;
      n++; bytes += end - off;
      if (got !== want) fail(`${file} chunk ${i}: ${got} != ${want}`);
    }
    closeSync(fd);
    console.log(`${file}: ${n} chunks, hash64 equal to the manifest's: ${failures === 0}; ${(bytes / 1048576 / (ms / 1000)).toFixed(0)} MB/s`);
  }
}
console.log(failures ? `FAILED: ${failures}` : 'ok');
process.exit(failures ? 1 : 0);
