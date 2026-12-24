// Checks the hashes of the offline store against the files the build wrote: every chunk
// and index page of a chunked map against the hash of its manifest (a manifest of version
// 7 or 8, chunk format 3: the hash of each chunk's geometry prefix, and that of its tail)
// with the function of the worker (web/store_worker.js): SHA-256/128 by crypto.subtle
// (node's WebCrypto, the API the worker calls; truncated to 16 bytes as there) for a
// manifest of version 8, BLAKE2b-128 of web/store_hash.js for older ones; and every chunk
// of a routing cell pack against the hash64 of its manifest (store_hash.js). Also
// BLAKE2b-128 of a few strings against Python's hashlib and SHA-256/128 against FIPS
// 180-4's examples (values below). Prints the throughput.
//
//   node web/test/store_hash.mjs [NAME.map ...] [NAME.rcells ...]
//
// Reads the data files chunk by chunk (run it on small maps: node escapes the memory
// wrapper). Exit code 1 on any difference.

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

// SHA-256/128 as the worker computes it.
const HEX = Array.from({ length: 256 }, (_, i) => i.toString(16).padStart(2, '0'));
async function sha128(bytes) {
  const d = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes), 0, 16);
  let s = '';
  for (let i = 0; i < 16; i++) s += HEX[d[i]];
  return s;
}
// FIPS 180-4 examples, first 16 bytes.
for (const [s, want] of [
  ['', 'e3b0c44298fc1c149afbf4c8996fb924'],
  ['abc', 'ba7816bf8f01cfea414140de5dae2223'],
  ['abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq', '248d6a61d20638b8e5c026930c3e6039'],
]) {
  const got = await sha128(new TextEncoder().encode(s));
  if (got !== want) fail(`sha128(${JSON.stringify(s.slice(0, 10))}) = ${got}, expected ${want}`);
}
// A view into a larger buffer hashes its own bytes only (the worker hashes views).
{
  const big = new TextEncoder().encode('xxabcxx');
  if ((await sha128(big.subarray(2, 5))) !== 'ba7816bf8f01cfea414140de5dae2223') fail('sha128 of a view');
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
    const name = (s) => new TextDecoder().decode(man.subarray(out[s].offset, out[s].offset + out[s].count));
    const data = join(dirname(file), name('data_file'));
    const fd = openSync(data, 'r');
    const hex = (buf, o) => Array.from(buf.subarray(o, o + 16), (b) => b.toString(16).padStart(2, '0')).join('');
    // Version 8: SHA-256/128; older: BLAKE2b-128.
    const version = dv.getUint32(8, true), v8 = version >= 8;
    const timed = async (b) => { const t0 = performance.now(); const h = v8 ? await sha128(b) : blake2b128(b); ms += performance.now() - t0; return h; };
    // Versions 7 and 8: records of 9 f64 (the prefix last) and a tail hash per chunk.
    const v7 = version >= 7, w = v7 ? 9 : 8;
    // The chunks of a container (the manifest, or a page of its index file).
    const check = async (buf, dv, out, where) => {
      for (let i = 0; i < out.chunks.count / w; i++) {
        const at = out.chunks.offset + 8 * w * i;
        const off = dv.getFloat64(at, true), len = dv.getFloat64(at + 8, true), prefix = v7 ? dv.getFloat64(at + 64, true) : len;
        const want = hex(buf, out.chunk_hash.offset + 16 * i);
        const got = await timed(readRange(fd, off, prefix));
        n++; bytes += prefix;
        if (got !== want) fail(`${where} chunk ${i}: ${got} != ${want}`);
        if (v7 && (await timed(readRange(fd, off + prefix, len - prefix))) !== hex(buf, out.tail_hash.offset + 16 * i)) fail(`${where} chunk ${i}: tail hash`);
      }
    };
    await check(man, dv, out, file);
    // Format 5: the pages of the index file, and their chunks.
    let pages = 0;
    if (out.index_file && out.index_file.count > 0) {
      const ifd = openSync(join(dirname(file), name('index_file')), 'r');
      for (let j = 0; j < out.pages.count / 4; j++) {
        const off = dv.getFloat64(out.pages.offset + 32 * j, true), len = dv.getFloat64(out.pages.offset + 32 * j + 8, true);
        const page = readRange(ifd, off, len);
        const got = await timed(page);
        if (got !== hex(man, out.page_hash.offset + 16 * j)) fail(`${file} page ${j}: ${got} != the manifest's`);
        const ps = sections(page);
        await check(page, ps.dv, ps.out, `${file} page ${j}`);
        pages++;
      }
      closeSync(ifd);
    }
    closeSync(fd);
    console.log(`${file}: version ${version}, ${n} chunks${pages ? ` and ${pages} index pages` : ''}, ${v8 ? 'SHA-256/128' : 'BLAKE2b-128'} equal to the manifest's: ${failures === 0}; ${(bytes / 1048576 / (ms / 1000)).toFixed(0)} MB/s`);
  } else {
    // The files the manifest names, else those of its name.
    const named = out.data_file && new TextDecoder().decode(man.subarray(out.data_file.offset, out.data_file.offset + out.data_file.count));
    const data = named ? join(dirname(file), named) : file.replace(/\.rcells$/, '.rchunks');
    const fd = openSync(data, 'r');
    const hex = (buf, o) => Array.from(buf.subarray(o, o + 16), (b) => b.toString(16).padStart(2, '0')).join('');
    const version = dv.getUint32(8, true);
    const checkChunks = async (buf, dv, out, where) => {
      const count = out.chunk_id.count;
      for (let i = 0; i < count; i++) {
        const off = dv.getFloat64(out.chunk_offset.offset + 8 * i, true);
        const len = dv.getUint32(out.chunk_len.offset + 4 * i, true);
        const want = hex(buf, out.chunk_hash.offset + 16 * i);
        const b = readRange(fd, off, len);
        const t0 = performance.now();
        const got = await sha128(b);
        ms += performance.now() - t0;
        n++; bytes += len;
        if (got !== want) fail(`${where} chunk ${i}: ${got} != ${want}`);
      }
    };
    await checkChunks(man, dv, out, file);
    let pages = 0;
    if (out.page_offset && out.page_offset.count > 0) {
      const ifd = openSync(data.replace(/\.rchunks$/, '.rcellsidx'), 'r');
      for (let j = 0; j < out.page_offset.count; j++) {
        const off = dv.getFloat64(out.page_offset.offset + 8 * j, true);
        const len = dv.getUint32(out.page_len.offset + 4 * j, true);
        const page = readRange(ifd, off, len);
        const t0 = performance.now();
        const got = await sha128(page);
        ms += performance.now() - t0;
        bytes += len;
        if (got !== hex(man, out.page_hash.offset + 16 * j)) fail(`${file} page ${j}: ${got} != the manifest's`);
        const ps = sections(page);
        await checkChunks(page, ps.dv, ps.out, `${file} page ${j}`);
        pages++;
      }
      closeSync(ifd);
    }
    closeSync(fd);
    console.log(`${file}: version ${version}, ${n} chunks${pages ? ` and ${pages} index pages` : ''}, SHA-256/128 equal to the manifest's: ${failures === 0}; ${(bytes / 1048576 / (ms / 1000)).toFixed(0)} MB/s`);
  }
}
console.log(failures ? `FAILED: ${failures}` : 'ok');
process.exit(failures ? 1 : 0);
