// The two content hashes of the offline store (M8), in plain JavaScript for the storage
// worker (store_worker.js, which loads this file with importScripts) and the tests (node,
// web/test/store_hash.mjs):
//
// - blake2b128(bytes): BLAKE2b with a 16-byte digest and no key (RFC 7693), the hash of
//   every chunk of a chunked map in its manifest up to version 7
//   (osm/render/format/map_manifest.mli, OCaml's Digest.BLAKE128) and the identity of
//   such a manifest and of a .rcells; maps of manifest version 8 use SHA-256/128 instead,
//   computed by the worker with crypto.subtle (store_worker.js). Needed as long as
//   format-2 and version-7 maps are served;
// - hash64(bytes): the 64-bit hash of the chunks of a routing cell pack
//   (routing-rs/cch/src/cells.rs, `hash64`), which the runtime checks at load.
//
// Both return lowercase hex strings (hash64: the high word first, as a u64 printed in
// hex). 64-bit arithmetic is done on pairs of 32-bit words: BigInt would be an order of
// magnitude slower, and the worker hashes every chunk it receives before storing it.
(function (global) {
  'use strict';

  // ---- BLAKE2b (after RFC 7693 section 3 and its reference code; words low half first) ----

  const IV = new Uint32Array([
    0xf3bcc908, 0x6a09e667, 0x84caa73b, 0xbb67ae85, 0xfe94f82b, 0x3c6ef372, 0x5f1d36f1, 0xa54ff53a,
    0xade682d1, 0x510e527f, 0x2b3e6c1f, 0x9b05688c, 0xfb41bd6b, 0x1f83d9ab, 0x137e2179, 0x5be0cd19,
  ]);
  const SIGMA = [
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
    14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3,
    11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4,
    7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8,
    9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13,
    2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9,
    12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11,
    13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10,
    6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5,
    10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0,
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
    14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3,
  ].map((x) => 2 * x);

  // The state is kept in 32 local int32 variables (v0 .. v31, the low word of 64-bit
  // word i in v(2i)), the message words in m (Int32Array, low word first), and every
  // operation stays on int32 (the carry of a low-word addition is the top bit of
  // (a & b) | ((a | b) & ~sum)): values converted to uint32 (x >>> 0) leave V8's int32
  // representation and made this 2 to 4 times slower. The round body was generated (one
  // line per step of G).
  const m = new Int32Array(32);
  const h = new Int32Array(16);
  const block = new Uint8Array(128);
  const S = Int32Array.from(SIGMA);

  // Compresses the 128 bytes of src at pos; t: bytes hashed so far, this block included.
  function compress(src, pos, t0, last) {
    for (let i = 0; i < 32; i++) {
      const p = pos + 4 * i;
      m[i] = src[p] | (src[p + 1] << 8) | (src[p + 2] << 16) | (src[p + 3] << 24);
    }
    let v0 = h[0], v1 = h[1], v2 = h[2], v3 = h[3], v4 = h[4], v5 = h[5], v6 = h[6], v7 = h[7];
    let v8 = h[8], v9 = h[9], v10 = h[10], v11 = h[11], v12 = h[12], v13 = h[13], v14 = h[14], v15 = h[15];
    let v16 = IV[0] | 0, v17 = IV[1] | 0, v18 = IV[2] | 0, v19 = IV[3] | 0, v20 = IV[4] | 0, v21 = IV[5] | 0;
    let v22 = IV[6] | 0, v23 = IV[7] | 0;
    let v24 = (IV[8] ^ t0) | 0, v25 = (IV[9] ^ Math.floor(t0 / 0x100000000)) | 0, v26 = IV[10] | 0, v27 = IV[11] | 0;
    let v28 = IV[12] | 0, v29 = IV[13] | 0, v30 = IV[14] | 0, v31 = IV[15] | 0;
    if (last) {
      v28 = ~v28;
      v29 = ~v29;
    }
    let t = 0, u = 0, w = 0, xi = 0, yi = 0;
    for (let s = 0; s < 192; s += 16) {
    // G(0, 4, 8, 12)
    xi = S[s + 0]; yi = S[s + 1];
    w = v8; t = (v0 + w) | 0; v1 = (v1 + v9 + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    w = m[xi]; t = (v0 + w) | 0; v1 = (v1 + m[xi + 1] + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    t = v24 ^ v0; v24 = v25 ^ v1; v25 = t;
    w = v24; t = (v16 + w) | 0; v17 = (v17 + v25 + (((v16 & w) | ((v16 | w) & ~t)) >>> 31)) | 0; v16 = t;
    t = v8 ^ v16; u = v9 ^ v17; v8 = (t >>> 24) | (u << 8); v9 = (u >>> 24) | (t << 8);
    w = v8; t = (v0 + w) | 0; v1 = (v1 + v9 + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    w = m[yi]; t = (v0 + w) | 0; v1 = (v1 + m[yi + 1] + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    t = v24 ^ v0; u = v25 ^ v1; v24 = (t >>> 16) | (u << 16); v25 = (u >>> 16) | (t << 16);
    w = v24; t = (v16 + w) | 0; v17 = (v17 + v25 + (((v16 & w) | ((v16 | w) & ~t)) >>> 31)) | 0; v16 = t;
    t = v8 ^ v16; u = v9 ^ v17; v8 = (u >>> 31) | (t << 1); v9 = (t >>> 31) | (u << 1);
    // G(1, 5, 9, 13)
    xi = S[s + 2]; yi = S[s + 3];
    w = v10; t = (v2 + w) | 0; v3 = (v3 + v11 + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    w = m[xi]; t = (v2 + w) | 0; v3 = (v3 + m[xi + 1] + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    t = v26 ^ v2; v26 = v27 ^ v3; v27 = t;
    w = v26; t = (v18 + w) | 0; v19 = (v19 + v27 + (((v18 & w) | ((v18 | w) & ~t)) >>> 31)) | 0; v18 = t;
    t = v10 ^ v18; u = v11 ^ v19; v10 = (t >>> 24) | (u << 8); v11 = (u >>> 24) | (t << 8);
    w = v10; t = (v2 + w) | 0; v3 = (v3 + v11 + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    w = m[yi]; t = (v2 + w) | 0; v3 = (v3 + m[yi + 1] + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    t = v26 ^ v2; u = v27 ^ v3; v26 = (t >>> 16) | (u << 16); v27 = (u >>> 16) | (t << 16);
    w = v26; t = (v18 + w) | 0; v19 = (v19 + v27 + (((v18 & w) | ((v18 | w) & ~t)) >>> 31)) | 0; v18 = t;
    t = v10 ^ v18; u = v11 ^ v19; v10 = (u >>> 31) | (t << 1); v11 = (t >>> 31) | (u << 1);
    // G(2, 6, 10, 14)
    xi = S[s + 4]; yi = S[s + 5];
    w = v12; t = (v4 + w) | 0; v5 = (v5 + v13 + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    w = m[xi]; t = (v4 + w) | 0; v5 = (v5 + m[xi + 1] + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    t = v28 ^ v4; v28 = v29 ^ v5; v29 = t;
    w = v28; t = (v20 + w) | 0; v21 = (v21 + v29 + (((v20 & w) | ((v20 | w) & ~t)) >>> 31)) | 0; v20 = t;
    t = v12 ^ v20; u = v13 ^ v21; v12 = (t >>> 24) | (u << 8); v13 = (u >>> 24) | (t << 8);
    w = v12; t = (v4 + w) | 0; v5 = (v5 + v13 + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    w = m[yi]; t = (v4 + w) | 0; v5 = (v5 + m[yi + 1] + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    t = v28 ^ v4; u = v29 ^ v5; v28 = (t >>> 16) | (u << 16); v29 = (u >>> 16) | (t << 16);
    w = v28; t = (v20 + w) | 0; v21 = (v21 + v29 + (((v20 & w) | ((v20 | w) & ~t)) >>> 31)) | 0; v20 = t;
    t = v12 ^ v20; u = v13 ^ v21; v12 = (u >>> 31) | (t << 1); v13 = (t >>> 31) | (u << 1);
    // G(3, 7, 11, 15)
    xi = S[s + 6]; yi = S[s + 7];
    w = v14; t = (v6 + w) | 0; v7 = (v7 + v15 + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    w = m[xi]; t = (v6 + w) | 0; v7 = (v7 + m[xi + 1] + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    t = v30 ^ v6; v30 = v31 ^ v7; v31 = t;
    w = v30; t = (v22 + w) | 0; v23 = (v23 + v31 + (((v22 & w) | ((v22 | w) & ~t)) >>> 31)) | 0; v22 = t;
    t = v14 ^ v22; u = v15 ^ v23; v14 = (t >>> 24) | (u << 8); v15 = (u >>> 24) | (t << 8);
    w = v14; t = (v6 + w) | 0; v7 = (v7 + v15 + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    w = m[yi]; t = (v6 + w) | 0; v7 = (v7 + m[yi + 1] + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    t = v30 ^ v6; u = v31 ^ v7; v30 = (t >>> 16) | (u << 16); v31 = (u >>> 16) | (t << 16);
    w = v30; t = (v22 + w) | 0; v23 = (v23 + v31 + (((v22 & w) | ((v22 | w) & ~t)) >>> 31)) | 0; v22 = t;
    t = v14 ^ v22; u = v15 ^ v23; v14 = (u >>> 31) | (t << 1); v15 = (t >>> 31) | (u << 1);
    // G(0, 5, 10, 15)
    xi = S[s + 8]; yi = S[s + 9];
    w = v10; t = (v0 + w) | 0; v1 = (v1 + v11 + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    w = m[xi]; t = (v0 + w) | 0; v1 = (v1 + m[xi + 1] + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    t = v30 ^ v0; v30 = v31 ^ v1; v31 = t;
    w = v30; t = (v20 + w) | 0; v21 = (v21 + v31 + (((v20 & w) | ((v20 | w) & ~t)) >>> 31)) | 0; v20 = t;
    t = v10 ^ v20; u = v11 ^ v21; v10 = (t >>> 24) | (u << 8); v11 = (u >>> 24) | (t << 8);
    w = v10; t = (v0 + w) | 0; v1 = (v1 + v11 + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    w = m[yi]; t = (v0 + w) | 0; v1 = (v1 + m[yi + 1] + (((v0 & w) | ((v0 | w) & ~t)) >>> 31)) | 0; v0 = t;
    t = v30 ^ v0; u = v31 ^ v1; v30 = (t >>> 16) | (u << 16); v31 = (u >>> 16) | (t << 16);
    w = v30; t = (v20 + w) | 0; v21 = (v21 + v31 + (((v20 & w) | ((v20 | w) & ~t)) >>> 31)) | 0; v20 = t;
    t = v10 ^ v20; u = v11 ^ v21; v10 = (u >>> 31) | (t << 1); v11 = (t >>> 31) | (u << 1);
    // G(1, 6, 11, 12)
    xi = S[s + 10]; yi = S[s + 11];
    w = v12; t = (v2 + w) | 0; v3 = (v3 + v13 + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    w = m[xi]; t = (v2 + w) | 0; v3 = (v3 + m[xi + 1] + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    t = v24 ^ v2; v24 = v25 ^ v3; v25 = t;
    w = v24; t = (v22 + w) | 0; v23 = (v23 + v25 + (((v22 & w) | ((v22 | w) & ~t)) >>> 31)) | 0; v22 = t;
    t = v12 ^ v22; u = v13 ^ v23; v12 = (t >>> 24) | (u << 8); v13 = (u >>> 24) | (t << 8);
    w = v12; t = (v2 + w) | 0; v3 = (v3 + v13 + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    w = m[yi]; t = (v2 + w) | 0; v3 = (v3 + m[yi + 1] + (((v2 & w) | ((v2 | w) & ~t)) >>> 31)) | 0; v2 = t;
    t = v24 ^ v2; u = v25 ^ v3; v24 = (t >>> 16) | (u << 16); v25 = (u >>> 16) | (t << 16);
    w = v24; t = (v22 + w) | 0; v23 = (v23 + v25 + (((v22 & w) | ((v22 | w) & ~t)) >>> 31)) | 0; v22 = t;
    t = v12 ^ v22; u = v13 ^ v23; v12 = (u >>> 31) | (t << 1); v13 = (t >>> 31) | (u << 1);
    // G(2, 7, 8, 13)
    xi = S[s + 12]; yi = S[s + 13];
    w = v14; t = (v4 + w) | 0; v5 = (v5 + v15 + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    w = m[xi]; t = (v4 + w) | 0; v5 = (v5 + m[xi + 1] + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    t = v26 ^ v4; v26 = v27 ^ v5; v27 = t;
    w = v26; t = (v16 + w) | 0; v17 = (v17 + v27 + (((v16 & w) | ((v16 | w) & ~t)) >>> 31)) | 0; v16 = t;
    t = v14 ^ v16; u = v15 ^ v17; v14 = (t >>> 24) | (u << 8); v15 = (u >>> 24) | (t << 8);
    w = v14; t = (v4 + w) | 0; v5 = (v5 + v15 + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    w = m[yi]; t = (v4 + w) | 0; v5 = (v5 + m[yi + 1] + (((v4 & w) | ((v4 | w) & ~t)) >>> 31)) | 0; v4 = t;
    t = v26 ^ v4; u = v27 ^ v5; v26 = (t >>> 16) | (u << 16); v27 = (u >>> 16) | (t << 16);
    w = v26; t = (v16 + w) | 0; v17 = (v17 + v27 + (((v16 & w) | ((v16 | w) & ~t)) >>> 31)) | 0; v16 = t;
    t = v14 ^ v16; u = v15 ^ v17; v14 = (u >>> 31) | (t << 1); v15 = (t >>> 31) | (u << 1);
    // G(3, 4, 9, 14)
    xi = S[s + 14]; yi = S[s + 15];
    w = v8; t = (v6 + w) | 0; v7 = (v7 + v9 + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    w = m[xi]; t = (v6 + w) | 0; v7 = (v7 + m[xi + 1] + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    t = v28 ^ v6; v28 = v29 ^ v7; v29 = t;
    w = v28; t = (v18 + w) | 0; v19 = (v19 + v29 + (((v18 & w) | ((v18 | w) & ~t)) >>> 31)) | 0; v18 = t;
    t = v8 ^ v18; u = v9 ^ v19; v8 = (t >>> 24) | (u << 8); v9 = (u >>> 24) | (t << 8);
    w = v8; t = (v6 + w) | 0; v7 = (v7 + v9 + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    w = m[yi]; t = (v6 + w) | 0; v7 = (v7 + m[yi + 1] + (((v6 & w) | ((v6 | w) & ~t)) >>> 31)) | 0; v6 = t;
    t = v28 ^ v6; u = v29 ^ v7; v28 = (t >>> 16) | (u << 16); v29 = (u >>> 16) | (t << 16);
    w = v28; t = (v18 + w) | 0; v19 = (v19 + v29 + (((v18 & w) | ((v18 | w) & ~t)) >>> 31)) | 0; v18 = t;
    t = v8 ^ v18; u = v9 ^ v19; v8 = (u >>> 31) | (t << 1); v9 = (t >>> 31) | (u << 1);
    }
    h[0] ^= v0 ^ v16; h[1] ^= v1 ^ v17; h[2] ^= v2 ^ v18; h[3] ^= v3 ^ v19;
    h[4] ^= v4 ^ v20; h[5] ^= v5 ^ v21; h[6] ^= v6 ^ v22; h[7] ^= v7 ^ v23;
    h[8] ^= v8 ^ v24; h[9] ^= v9 ^ v25; h[10] ^= v10 ^ v26; h[11] ^= v11 ^ v27;
    h[12] ^= v12 ^ v28; h[13] ^= v13 ^ v29; h[14] ^= v14 ^ v30; h[15] ^= v15 ^ v31;
  }

  const HEX = Array.from({ length: 256 }, (_, i) => i.toString(16).padStart(2, '0'));
  const hex = (x) => (x >>> 0).toString(16).padStart(8, '0');
  function hexBytes(u8) {
    let s = '';
    for (let i = 0; i < u8.length; i++) s += HEX[u8[i]];
    return s;
  }

  // BLAKE2b-128 of a Uint8Array, as 32 hex digits (the digest's bytes in order).
  function blake2b128(bytes) {
    const outlen = 16;
    h.set(IV);
    h[0] ^= 0x01010000 ^ outlen;
    const n = bytes.length;
    let pos = 0;
    // Every full block but the last one (the last block, full or not, is compressed
    // with the final flag).
    while (n - pos > 128) {
      compress(bytes, pos, pos + 128, false);
      pos += 128;
    }
    block.fill(0);
    block.set(bytes.subarray(pos, n));
    compress(block, 0, n, true);
    const out = new Uint8Array(outlen);
    for (let i = 0; i < outlen; i++) out[i] = h[i >> 2] >>> (8 * (i & 3));
    return hexBytes(out);
  }

  // ---- hash64 (routing-rs/cch/src/cells.rs) ----

  const K_HI = 0x9e3779b9, K_LO = 0x7f4a7c15;
  const F1_HI = 0xbf58476d, F1_LO = 0x1ce4e5b9;
  const F2_HI = 0x94d049bb, F2_LO = 0x133111eb;

  // Low 64 bits of (ah, al) * (bh, bl), into r[0] (high), r[1] (low).
  const r = [0, 0];
  function mul(ah, al, bh, bl) {
    const a0 = al & 0xffff, a1 = al >>> 16, b0 = bl & 0xffff, b1 = bl >>> 16;
    const mid = a0 * b1 + a1 * b0; // < 2^33
    const lo = a0 * b0 + (mid % 0x10000) * 0x10000; // < 2^33
    const hi = a1 * b1 + Math.floor(mid / 0x10000) + Math.floor(lo / 0x100000000);
    r[0] = (hi + Math.imul(ah, bl) + Math.imul(al, bh)) >>> 0;
    r[1] = lo >>> 0;
  }

  const lastBuf = new Uint8Array(8);
  const lastDv = new DataView(lastBuf.buffer);

  function hash64(bytes) {
    const n = bytes.length;
    const dv = new DataView(bytes.buffer, bytes.byteOffset, n);
    let hh = Math.floor(n / 0x100000000) >>> 0, hl = n >>> 0;
    const word = (wl, wh) => {
      hl = (hl ^ wl) >>> 0;
      hh = (hh ^ wh) >>> 0;
      // rotate left 29
      const nh = ((hh << 29) | (hl >>> 3)) >>> 0, nl = ((hl << 29) | (hh >>> 3)) >>> 0;
      mul(nh, nl, K_HI, K_LO);
      hh = r[0];
      hl = r[1];
    };
    const full = n - (n % 8);
    for (let p = 0; p < full; p += 8) word(dv.getUint32(p, true), dv.getUint32(p + 4, true));
    if (full < n) {
      lastBuf.fill(0);
      lastBuf.set(bytes.subarray(full, n));
      word(lastDv.getUint32(0, true), lastDv.getUint32(4, true));
    }
    // h ^= h >> s, for s < 32.
    const xs = (s) => {
      hl = (hl ^ ((hl >>> s) | (hh << (32 - s)))) >>> 0;
      hh = (hh ^ (hh >>> s)) >>> 0;
    };
    xs(30);
    mul(hh, hl, F1_HI, F1_LO);
    hh = r[0]; hl = r[1];
    xs(27);
    mul(hh, hl, F2_HI, F2_LO);
    hh = r[0]; hl = r[1];
    xs(31);
    return hex(hh) + hex(hl);
  }

  global.StoreHash = { blake2b128, hash64 };
})(typeof self !== 'undefined' ? self : globalThis);
