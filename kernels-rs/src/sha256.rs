//! SHA-256 (FIPS 180-4), for the content hashes of the chunked maps: a map of chunk
//! format 3 written as manifest version 8 names its chunks and index pages by the first
//! 16 bytes of their SHA-256 ("SHA-256/128"), which the browser computes with
//! `crypto.subtle.digest('SHA-256', ...)` (web/store_worker.js). Portable scalar code,
//! no dependency; with the SHA extensions of x86-64 (SHA-NI), detected at run time, the
//! compression function uses them (same digests: the tests compare the two).

const K: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

const H0: [u32; 8] = [
    0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
];

/// Compresses consecutive 64-byte blocks into the state (portable).
fn compress_scalar(state: &mut [u32; 8], blocks: &[u8]) {
    let mut w = [0u32; 64];
    for block in blocks.chunks_exact(64) {
        for (i, word) in block.chunks_exact(4).enumerate() {
            w[i] = u32::from_be_bytes([word[0], word[1], word[2], word[3]]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16]
                .wrapping_add(s0)
                .wrapping_add(w[i - 7])
                .wrapping_add(s1);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut h] = *state;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let t1 = h
                .wrapping_add(s1)
                .wrapping_add(ch)
                .wrapping_add(K[i])
                .wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            h = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (s, v) in state.iter_mut().zip([a, b, c, d, e, f, g, h]) {
            *s = s.wrapping_add(v);
        }
    }
}

/// The same with the SHA extensions (after Intel's "Intel SHA Extensions" white paper).
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "sha,sse2,ssse3,sse4.1")]
unsafe fn compress_shani(state: &mut [u32; 8], blocks: &[u8]) {
    use std::arch::x86_64::*;
    unsafe {
        let mask = _mm_set_epi64x(0x0c0d_0e0f_0809_0a0b, 0x0405_0607_0001_0203);
        // State as ABEF and CDGH.
        let tmp = _mm_loadu_si128(state.as_ptr() as *const __m128i); // DCBA
        let mut state1 = _mm_loadu_si128(state.as_ptr().add(4) as *const __m128i); // HGFE
        let tmp = _mm_shuffle_epi32(tmp, 0xB1); // CDAB
        state1 = _mm_shuffle_epi32(state1, 0x1B); // EFGH
        let mut state0 = _mm_alignr_epi8(tmp, state1, 8); // ABEF
        state1 = _mm_blend_epi16(state1, tmp, 0xF0); // CDGH
        for block in blocks.chunks_exact(64) {
            let abef_save = state0;
            let cdgh_save = state1;
            let p = block.as_ptr() as *const __m128i;
            let mut msgs = [
                _mm_shuffle_epi8(_mm_loadu_si128(p), mask),
                _mm_shuffle_epi8(_mm_loadu_si128(p.add(1)), mask),
                _mm_shuffle_epi8(_mm_loadu_si128(p.add(2)), mask),
                _mm_shuffle_epi8(_mm_loadu_si128(p.add(3)), mask),
            ];
            // 16 groups of 4 rounds; the message schedule kept in msgs[i % 4].
            for i in 0..16 {
                let k = _mm_loadu_si128(K.as_ptr().add(4 * i) as *const __m128i);
                if i >= 4 {
                    // W[4i..4i+4] from the four previous groups.
                    let m0 = msgs[i % 4]; // W[4(i-4)..]
                    let m1 = msgs[(i + 1) % 4]; // W[4(i-3)..]
                    let m2 = msgs[(i + 2) % 4]; // W[4(i-2)..]
                    let m3 = msgs[(i + 3) % 4]; // W[4(i-1)..]
                    let t = _mm_sha256msg1_epu32(m0, m1);
                    let t = _mm_add_epi32(t, _mm_alignr_epi8(m3, m2, 4));
                    msgs[i % 4] = _mm_sha256msg2_epu32(t, m3);
                }
                let msg = _mm_add_epi32(msgs[i % 4], k);
                state1 = _mm_sha256rnds2_epu32(state1, state0, msg);
                let msg = _mm_shuffle_epi32(msg, 0x0E);
                state0 = _mm_sha256rnds2_epu32(state0, state1, msg);
            }
            state0 = _mm_add_epi32(state0, abef_save);
            state1 = _mm_add_epi32(state1, cdgh_save);
        }
        let tmp = _mm_shuffle_epi32(state0, 0x1B); // FEBA
        state1 = _mm_shuffle_epi32(state1, 0xB1); // DCHG
        let s0 = _mm_blend_epi16(tmp, state1, 0xF0); // DCBA
        let s1 = _mm_alignr_epi8(state1, tmp, 8); // ABEF -> HGFE
        _mm_storeu_si128(state.as_mut_ptr() as *mut __m128i, s0);
        _mm_storeu_si128(state.as_mut_ptr().add(4) as *mut __m128i, s1);
    }
}

fn compress(state: &mut [u32; 8], blocks: &[u8], accel: bool) {
    #[cfg(target_arch = "x86_64")]
    if accel {
        // SAFETY: the caller checked that the CPU has the SHA extensions and SSE4.1.
        unsafe { compress_shani(state, blocks) };
        return;
    }
    let _ = accel;
    compress_scalar(state, blocks);
}

fn has_shani() -> bool {
    #[cfg(target_arch = "x86_64")]
    {
        std::is_x86_feature_detected!("sha")
            && std::is_x86_feature_detected!("sse4.1")
            && std::is_x86_feature_detected!("ssse3")
    }
    #[cfg(not(target_arch = "x86_64"))]
    {
        false
    }
}

fn digest_with(data: &[u8], accel: bool) -> [u8; 32] {
    let mut state = H0;
    let full = data.len() - data.len() % 64;
    compress(&mut state, &data[..full], accel);
    // The padding: 0x80, zeros, the length in bits (big endian), in one or two blocks.
    let rest = &data[full..];
    let mut last = [0u8; 128];
    last[..rest.len()].copy_from_slice(rest);
    last[rest.len()] = 0x80;
    let n = if rest.len() < 56 { 64 } else { 128 };
    last[n - 8..n].copy_from_slice(&((data.len() as u64) * 8).to_be_bytes());
    compress(&mut state, &last[..n], accel);
    let mut out = [0u8; 32];
    for (o, s) in out.chunks_exact_mut(4).zip(state) {
        o.copy_from_slice(&s.to_be_bytes());
    }
    out
}

/// SHA-256 of `data`.
pub fn sha256(data: &[u8]) -> [u8; 32] {
    use std::sync::OnceLock;
    static ACCEL: OnceLock<bool> = OnceLock::new();
    digest_with(data, *ACCEL.get_or_init(has_shani))
}

/// SHA-256 of the `len` bytes at `ptr` into the 32 bytes at `out`; `accel` 0: the portable
/// code, 1: the SHA extensions when the CPU has them (the default).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_sha256(ptr: *const u8, len: usize, out: *mut u8, accel: i32) {
    let data = if len == 0 {
        &[][..]
    } else {
        unsafe { std::slice::from_raw_parts(ptr, len) }
    };
    let d = if accel != 0 {
        sha256(data)
    } else {
        digest_with(data, false)
    };
    unsafe { std::ptr::copy_nonoverlapping(d.as_ptr(), out, 32) };
}

#[cfg(test)]
mod tests {
    use super::*;

    fn hex(d: &[u8]) -> String {
        d.iter().map(|b| format!("{b:02x}")).collect()
    }

    fn both(data: &[u8]) -> String {
        let s = hex(&digest_with(data, false));
        if has_shani() {
            assert_eq!(
                s,
                hex(&digest_with(data, true)),
                "SHA-NI and portable differ on {} bytes",
                data.len()
            );
        }
        assert_eq!(s, hex(&sha256(data)));
        s
    }

    // FIPS 180-4 examples (NIST CSRC "Example Algorithms", SHA-256).
    #[test]
    fn nist_vectors() {
        assert_eq!(
            both(b""),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            both(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        assert_eq!(
            both(b"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"),
            "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
        );
        assert_eq!(
            both(b"abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"),
            "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1"
        );
        assert_eq!(
            both(&vec![b'a'; 1_000_000]),
            "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
        );
    }

    // Every length around the padding boundaries, portable against SHA-NI (when present).
    #[test]
    fn lengths() {
        let data: Vec<u8> = (0..1000u32)
            .map(|i| (i.wrapping_mul(2654435761) >> 13) as u8)
            .collect();
        for n in 0..300 {
            both(&data[..n]);
        }
        both(&data);
    }
}
