//! Exact bit-for-bit Rust port of `Map_format.Zlib_deflate.raw` (zlib level 6,
//! `deflate_slow`, `longest_match`, `trees.c`; `windowBits = -15`, `memLevel = 8`).
//!
//! Because `Chunk_unpack.repack` in the browser re-deflates patched label chunks
//! with `Map_format.Zlib_deflate.raw` and verifies `SHA-256/128`, this kernel
//! must produce the **exact** same byte stream as `osm/render/format/zlib_deflate.ml`
//! on every input, independent of any host C zlib implementation.

use std::cell::RefCell;

const W_MASK: usize = 32767;
const MIN_LOOKAHEAD: usize = 262;
const MAX_DIST: usize = 32768 - MIN_LOOKAHEAD;
const GOOD_MATCH: usize = 8;
const MAX_LAZY: usize = 16;
const NICE_MATCH: usize = 128;
const MAX_CHAIN: usize = 128;
const TOO_FAR: usize = 4096;
const BLOCK_SYMBOLS: usize = 16383;

const L_CODES: usize = 286;
const D_CODES: usize = 30;
const BL_CODES: usize = 19;
const END_BLOCK: usize = 256;
const HEAP_SIZE: usize = 2 * L_CODES + 1;

const EXTRA_LBITS: [u8; 29] = [
    0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0,
];

const EXTRA_DBITS: [u8; 30] = [
    0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13,
    13,
];

const EXTRA_BLBITS: [u8; 19] = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 3, 7];

const BL_ORDER: [usize; 19] = [
    16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15,
];

struct Tables {
    base_length: [u16; 29],
    length_code: [u8; 256],
    base_dist: [u16; 30],
    dist_code: [u8; 512],
    static_llen: [u8; 288],
    static_lcode: [u16; 288],
    static_dlen: [u8; 30],
    static_dcode: [u16; 30],
}

const fn bit_reverse(mut code: u16, len: u8) -> u16 {
    let mut r = 0u16;
    let mut i = 0;
    while i < len {
        r = (r << 1) | (code & 1);
        code >>= 1;
        i += 1;
    }
    r
}

const TABLES: Tables = {
    let mut base_length = [0u16; 29];
    let mut length_code = [0u8; 256];
    let mut l = 0usize;
    let mut code = 0usize;
    while code < 28 {
        base_length[code] = l as u16;
        let count = 1usize << EXTRA_LBITS[code];
        let mut k = 0;
        while k < count {
            length_code[l] = code as u8;
            l += 1;
            k += 1;
        }
        code += 1;
    }
    length_code[255] = 28;

    let mut base_dist = [0u16; 30];
    let mut dist_code = [0u8; 512];
    let mut d = 0usize;
    let mut code = 0usize;
    while code < 16 {
        base_dist[code] = d as u16;
        let count = 1usize << EXTRA_DBITS[code];
        let mut k = 0;
        while k < count {
            dist_code[d] = code as u8;
            d += 1;
            k += 1;
        }
        code += 1;
    }
    d >>= 7;
    while code < 30 {
        base_dist[code] = (d << 7) as u16;
        let count = 1usize << (EXTRA_DBITS[code] - 7);
        let mut k = 0;
        while k < count {
            dist_code[256 + d] = code as u8;
            d += 1;
            k += 1;
        }
        code += 1;
    }

    let mut static_llen = [0u8; 288];
    let mut bl_count = [0u16; 16];
    let mut n = 0;
    while n < 288 {
        let len = if n < 144 {
            8
        } else if n < 256 {
            9
        } else if n < 280 {
            7
        } else {
            8
        };
        static_llen[n] = len;
        bl_count[len as usize] += 1;
        n += 1;
    }
    let mut next_code = [0u16; 16];
    let mut c = 0u16;
    let mut bits = 1usize;
    while bits <= 15 {
        c = (c + bl_count[bits - 1]) << 1;
        next_code[bits] = c;
        bits += 1;
    }
    let mut static_lcode = [0u16; 288];
    let mut n = 0;
    while n < 288 {
        let len = static_llen[n];
        if len != 0 {
            static_lcode[n] = bit_reverse(next_code[len as usize], len);
            next_code[len as usize] += 1;
        }
        n += 1;
    }

    let static_dlen = [5u8; 30];
    let mut static_dcode = [0u16; 30];
    let mut n = 0;
    while n < 30 {
        static_dcode[n] = bit_reverse(n as u16, 5);
        n += 1;
    }

    Tables {
        base_length,
        length_code,
        base_dist,
        dist_code,
        static_llen,
        static_lcode,
        static_dlen,
        static_dcode,
    }
};

#[inline(always)]
fn d_code(d: usize) -> usize {
    if d < 256 {
        TABLES.dist_code[d] as usize
    } else {
        TABLES.dist_code[256 + (d >> 7)] as usize
    }
}

struct Tree {
    freq: [u32; HEAP_SIZE],
    len: [u16; HEAP_SIZE],
    codes: [u16; HEAP_SIZE],
    dad: [u16; HEAP_SIZE],
    extra_base: usize,
    elems: usize,
    max_length: usize,
    max_code: usize,
}

impl Tree {
    fn new(extra_base: usize, elems: usize, max_length: usize) -> Self {
        Self {
            freq: [0; HEAP_SIZE],
            len: [0; HEAP_SIZE],
            codes: [0; HEAP_SIZE],
            dad: [0; HEAP_SIZE],
            extra_base,
            elems,
            max_length,
            max_code: 0,
        }
    }
}

struct DeflateState {
    out: Vec<u8>,
    bits: u64,
    n_bits: u32,
    l: Tree,
    d: Tree,
    bl: Tree,
    heap: [u64; HEAP_SIZE + 1],
    bl_count: [u16; 16],
    opt_len: usize,
    static_len: usize,
    sym_dist: Box<[u16; BLOCK_SYMBOLS]>,
    sym_lc: Box<[u8; BLOCK_SYMBOLS]>,
    syms: usize,
    head: Box<[u32; 32768]>,
    prev: Box<[u32; 32768]>,
    base: u32,
}

impl DeflateState {
    fn new() -> Self {
        Self {
            out: Vec::with_capacity(16384),
            bits: 0,
            n_bits: 0,
            l: Tree::new(257, L_CODES, 15),
            d: Tree::new(0, D_CODES, 15),
            bl: Tree::new(0, BL_CODES, 7),
            heap: [0; HEAP_SIZE + 1],
            bl_count: [0; 16],
            opt_len: 0,
            static_len: 0,
            sym_dist: Box::new([0u16; BLOCK_SYMBOLS]),
            sym_lc: Box::new([0u8; BLOCK_SYMBOLS]),
            syms: 0,
            head: Box::new([0u32; 32768]),
            prev: Box::new([0u32; 32768]),
            base: 1,
        }
    }

    #[inline(always)]
    fn send(&mut self, v: u32, n: u32) {
        self.bits |= (v as u64) << self.n_bits;
        self.n_bits += n;
        if self.n_bits >= 32 {
            self.out
                .extend_from_slice(&(self.bits as u32).to_le_bytes());
            self.bits >>= 32;
            self.n_bits -= 32;
        }
    }

    #[inline(always)]
    fn windup(&mut self) {
        while self.n_bits >= 8 {
            self.out.push((self.bits & 0xff) as u8);
            self.bits >>= 8;
            self.n_bits -= 8;
        }
        if self.n_bits > 0 {
            self.out.push((self.bits & 0xff) as u8);
            self.bits = 0;
            self.n_bits = 0;
        }
    }

    #[inline]
    fn init_block(&mut self) {
        self.l.freq[..L_CODES].fill(0);
        self.d.freq[..D_CODES].fill(0);
        self.bl.freq[..BL_CODES].fill(0);
        self.l.freq[END_BLOCK] = 1;
        self.opt_len = 0;
        self.static_len = 0;
        self.syms = 0;
    }

    #[inline(always)]
    fn symbol(&mut self, dist: usize, lc: usize) -> bool {
        let idx = self.syms;
        self.sym_dist[idx] = dist as u16;
        self.sym_lc[idx] = lc as u8;
        self.syms = idx + 1;
        if dist == 0 {
            self.l.freq[lc] += 1;
        } else {
            self.l.freq[TABLES.length_code[lc] as usize + 257] += 1;
            self.d.freq[d_code(dist - 1)] += 1;
        }
        self.syms == BLOCK_SYMBOLS
    }
}

/// Packs `(freq, depth, node)` into a `u64` key so `a <= (b | 0xffff)` is
/// bit-for-bit identical to `freq[a] < freq[b] || (freq[a] == freq[b] && depth[a] <= depth[b])`
/// with zero array indirections inside `down_heap`.
#[inline(always)]
fn pack_heap(freq: u32, depth: u32, node: usize) -> u64 {
    ((freq as u64) << 26) | ((depth as u64) << 16) | (node as u64)
}

#[inline(always)]
fn down_heap(heap: &mut [u64; HEAP_SIZE + 1], heap_len: usize, mut k: usize) {
    unsafe {
        let p = heap.as_mut_ptr();
        let v = *p.add(k);
        let mut j = k << 1;
        while j <= heap_len {
            let mut hj = *p.add(j);
            if j < heap_len {
                let hj1 = *p.add(j + 1);
                if hj1 <= (hj | 0xffff) {
                    j += 1;
                    hj = hj1;
                }
            }
            if v <= (hj | 0xffff) {
                break;
            }
            *p.add(k) = hj;
            k = j;
            j <<= 1;
        }
        *p.add(k) = v;
    }
}

fn gen_codes(
    len: &[u16; HEAP_SIZE],
    codes: &mut [u16; HEAP_SIZE],
    max_code: usize,
    bl_count: &[u16; 16],
) {
    let mut next = [0u16; 16];
    let mut code = 0u16;
    for bits in 1..=15 {
        code = (code + bl_count[bits - 1]) << 1;
        next[bits] = code;
    }
    for n in 0..=max_code {
        let l = len[n] as usize;
        if l != 0 {
            codes[n] = bit_reverse(next[l], l as u8);
            next[l] += 1;
        }
    }
}

fn build_tree(
    tr: &mut Tree,
    static_len_tbl: &[u8],
    extra_tbl: &[u8],
    heap: &mut [u64; HEAP_SIZE + 1],
    bl_count: &mut [u16; 16],
    opt_len: &mut usize,
    static_len: &mut usize,
) {
    let mut heap_len = 0usize;
    let mut heap_max = HEAP_SIZE;
    let mut max_code: isize = -1;

    for n in 0..tr.elems {
        let f = tr.freq[n];
        if f != 0 {
            heap_len += 1;
            heap[heap_len] = pack_heap(f, 0, n);
            max_code = n as isize;
        } else {
            tr.len[n] = 0;
        }
    }
    while heap_len < 2 {
        let n = if max_code < 2 {
            max_code += 1;
            max_code as usize
        } else {
            0
        };
        heap_len += 1;
        heap[heap_len] = pack_heap(1, 0, n);
        tr.freq[n] = 1;
        *opt_len = opt_len.wrapping_sub(1);
        if !static_len_tbl.is_empty() {
            *static_len = static_len.wrapping_sub(static_len_tbl[n] as usize);
        }
    }
    tr.max_code = max_code as usize;

    for k in (1..=(heap_len / 2)).rev() {
        down_heap(heap, heap_len, k);
    }

    let mut node = tr.elems;
    loop {
        let en = heap[1];
        let n = (en & 0xffff) as usize;
        heap[1] = heap[heap_len];
        heap_len -= 1;
        down_heap(heap, heap_len, 1);
        let em = heap[1];
        let m = (em & 0xffff) as usize;
        heap_max -= 1;
        heap[heap_max] = n as u64;
        heap_max -= 1;
        heap[heap_max] = m as u64;
        let fn_val = (en >> 26) as u32 + (em >> 26) as u32;
        let dn_val = 1 + (((en >> 16) & 0x3ff) as u32).max(((em >> 16) & 0x3ff) as u32);
        tr.dad[n] = node as u16;
        tr.dad[m] = node as u16;
        heap[1] = pack_heap(fn_val, dn_val, node);
        node += 1;
        down_heap(heap, heap_len, 1);
        if heap_len < 2 {
            break;
        }
    }
    heap_max -= 1;
    heap[heap_max] = heap[1] & 0xffff;

    // gen_bitlen
    bl_count.fill(0);
    tr.len[heap[heap_max] as usize] = 0;
    let mut overflow = 0i32;
    for h in (heap_max + 1)..HEAP_SIZE {
        let n = heap[h] as usize;
        let mut bits = tr.len[tr.dad[n] as usize] as usize + 1;
        if bits > tr.max_length {
            overflow += 1;
            bits = tr.max_length;
        }
        tr.len[n] = bits as u16;
        if n <= tr.max_code {
            bl_count[bits] += 1;
            let extra = if n >= tr.extra_base {
                extra_tbl[n - tr.extra_base] as usize
            } else {
                0
            };
            let f = tr.freq[n] as usize;
            *opt_len = opt_len.wrapping_add(f * (bits + extra));
            if !static_len_tbl.is_empty() {
                *static_len = static_len.wrapping_add(f * (static_len_tbl[n] as usize + extra));
            }
        }
    }
    if overflow > 0 {
        while overflow > 0 {
            let mut bits = tr.max_length - 1;
            while bl_count[bits] == 0 {
                bits -= 1;
            }
            bl_count[bits] -= 1;
            bl_count[bits + 1] += 2;
            bl_count[tr.max_length] -= 1;
            overflow -= 2;
        }
        let mut h = HEAP_SIZE;
        for bits in (1..=tr.max_length).rev() {
            let mut n = bl_count[bits];
            while n != 0 {
                h -= 1;
                let m = heap[h] as usize;
                if m <= tr.max_code {
                    if tr.len[m] as usize != bits {
                        let diff = (bits as isize) - (tr.len[m] as isize);
                        *opt_len = (*opt_len as isize + diff * (tr.freq[m] as isize)) as usize;
                        tr.len[m] = bits as u16;
                    }
                    n -= 1;
                }
            }
        }
    }

    gen_codes(&tr.len, &mut tr.codes, tr.max_code, bl_count);
}

#[inline]
fn run_limits(next: u16, current: u16) -> (usize, usize) {
    if next == 0 {
        (138, 3)
    } else if current == next {
        (6, 3)
    } else {
        (7, 4)
    }
}

fn scan_tree(tr: &mut Tree, bl_freq: &mut [u32; HEAP_SIZE]) {
    tr.len[tr.max_code + 1] = 0xffff;
    let mut previous: i32 = -1;
    let mut count = 0usize;
    let (mut max_count, mut min_count) = run_limits(tr.len[0], u16::MAX);
    for n in 0..=tr.max_code {
        let current = tr.len[n];
        let next = tr.len[n + 1];
        count += 1;
        if !(count < max_count && current == next) {
            if count < min_count {
                bl_freq[current as usize] += count as u32;
            } else if current != 0 {
                if current as i32 != previous {
                    bl_freq[current as usize] += 1;
                }
                bl_freq[16] += 1;
            } else if count <= 10 {
                bl_freq[17] += 1;
            } else {
                bl_freq[18] += 1;
            }
            count = 0;
            previous = current as i32;
            (max_count, min_count) = run_limits(next, current);
        }
    }
}

fn send_tree(
    len: &[u16; HEAP_SIZE],
    max_code: usize,
    bl_codes: &[u16; HEAP_SIZE],
    bl_len: &[u16; HEAP_SIZE],
    bits: &mut u64,
    n_bits: &mut u32,
    out: &mut Vec<u8>,
) {
    let mut send = |v: u32, n: u32| {
        *bits |= (v as u64) << *n_bits;
        *n_bits += n;
        if *n_bits >= 32 {
            out.extend_from_slice(&(*bits as u32).to_le_bytes());
            *bits >>= 32;
            *n_bits -= 32;
        }
    };
    let mut previous: i32 = -1;
    let mut count = 0usize;
    let (mut max_count, mut min_count) = run_limits(len[0], u16::MAX);
    for n in 0..=max_code {
        let current = len[n];
        let next = len[n + 1];
        count += 1;
        if !(count < max_count && current == next) {
            if count < min_count {
                let c = bl_codes[current as usize] as u32;
                let cl = bl_len[current as usize] as u32;
                for _ in 0..count {
                    send(c, cl);
                }
            } else if current != 0 {
                let mut rem = count;
                if current as i32 != previous {
                    send(
                        bl_codes[current as usize] as u32,
                        bl_len[current as usize] as u32,
                    );
                    rem -= 1;
                }
                send(bl_codes[16] as u32, bl_len[16] as u32);
                send((rem - 3) as u32, 2);
            } else if count <= 10 {
                send(bl_codes[17] as u32, bl_len[17] as u32);
                send((count - 3) as u32, 3);
            } else {
                send(bl_codes[18] as u32, bl_len[18] as u32);
                send((count - 11) as u32, 7);
            }
            count = 0;
            previous = current as i32;
            (max_count, min_count) = run_limits(next, current);
        }
    }
}

impl DeflateState {
    fn compress_block_static(&mut self) {
        let lcodes = &TABLES.static_lcode;
        let llen = &TABLES.static_llen;
        let dcodes = &TABLES.static_dcode;
        let dlen = &TABLES.static_dlen;
        let syms = self.syms;
        let mut bits = self.bits;
        let mut n_bits = self.n_bits;
        let out = &mut self.out;
        let sym_dist = &*self.sym_dist;
        let sym_lc = &*self.sym_lc;
        let mut send = |v: u32, n: u32| {
            bits |= (v as u64) << n_bits;
            n_bits += n;
            if n_bits >= 32 {
                out.extend_from_slice(&(bits as u32).to_le_bytes());
                bits >>= 32;
                n_bits -= 32;
            }
        };
        for i in 0..syms {
            let dist = sym_dist[i] as usize;
            let lc = sym_lc[i] as usize;
            if dist == 0 {
                send(lcodes[lc] as u32, llen[lc] as u32);
            } else {
                let code = TABLES.length_code[lc] as usize;
                send(lcodes[code + 257] as u32, llen[code + 257] as u32);
                let extra = EXTRA_LBITS[code] as u32;
                if extra != 0 {
                    send((lc - TABLES.base_length[code] as usize) as u32, extra);
                }
                let dist = dist - 1;
                let code = d_code(dist);
                send(dcodes[code] as u32, dlen[code] as u32);
                let extra = EXTRA_DBITS[code] as u32;
                if extra != 0 {
                    send((dist - TABLES.base_dist[code] as usize) as u32, extra);
                }
            }
        }
        send(lcodes[END_BLOCK] as u32, llen[END_BLOCK] as u32);
        self.bits = bits;
        self.n_bits = n_bits;
    }

    fn compress_block_dynamic(&mut self) {
        let lcodes = &self.l.codes;
        let llen = &self.l.len;
        let dcodes = &self.d.codes;
        let dlen = &self.d.len;
        let syms = self.syms;
        let mut bits = self.bits;
        let mut n_bits = self.n_bits;
        let out = &mut self.out;
        let sym_dist = &*self.sym_dist;
        let sym_lc = &*self.sym_lc;
        let mut send = |v: u32, n: u32| {
            bits |= (v as u64) << n_bits;
            n_bits += n;
            if n_bits >= 32 {
                out.extend_from_slice(&(bits as u32).to_le_bytes());
                bits >>= 32;
                n_bits -= 32;
            }
        };
        for i in 0..syms {
            let dist = sym_dist[i] as usize;
            let lc = sym_lc[i] as usize;
            if dist == 0 {
                send(lcodes[lc] as u32, llen[lc] as u32);
            } else {
                let code = TABLES.length_code[lc] as usize;
                send(lcodes[code + 257] as u32, llen[code + 257] as u32);
                let extra = EXTRA_LBITS[code] as u32;
                if extra != 0 {
                    send((lc - TABLES.base_length[code] as usize) as u32, extra);
                }
                let dist = dist - 1;
                let code = d_code(dist);
                send(dcodes[code] as u32, dlen[code] as u32);
                let extra = EXTRA_DBITS[code] as u32;
                if extra != 0 {
                    send((dist - TABLES.base_dist[code] as usize) as u32, extra);
                }
            }
        }
        send(lcodes[END_BLOCK] as u32, llen[END_BLOCK] as u32);
        self.bits = bits;
        self.n_bits = n_bits;
    }

    fn flush_block(&mut self, s: &[u8], first: usize, length: usize, last: bool) {
        let last_bit: u32 = if last { 1 } else { 0 };
        build_tree(
            &mut self.l,
            &TABLES.static_llen,
            &EXTRA_LBITS,
            &mut self.heap,
            &mut self.bl_count,
            &mut self.opt_len,
            &mut self.static_len,
        );
        build_tree(
            &mut self.d,
            &TABLES.static_dlen,
            &EXTRA_DBITS,
            &mut self.heap,
            &mut self.bl_count,
            &mut self.opt_len,
            &mut self.static_len,
        );
        scan_tree(&mut self.l, &mut self.bl.freq);
        scan_tree(&mut self.d, &mut self.bl.freq);
        build_tree(
            &mut self.bl,
            &[],
            &EXTRA_BLBITS,
            &mut self.heap,
            &mut self.bl_count,
            &mut self.opt_len,
            &mut self.static_len,
        );
        let mut max_bl = 18usize;
        while max_bl >= 3 && self.bl.len[BL_ORDER[max_bl]] == 0 {
            max_bl -= 1;
        }
        self.opt_len += 3 * (max_bl + 1) + 14;
        let static_bytes = (self.static_len + 10) >> 3;
        let opt_bytes = (self.opt_len + 10) >> 3;
        let best = static_bytes.min(opt_bytes);
        if length + 4 <= best && length < 65536 {
            self.send(last_bit, 3);
            self.windup();
            let len16 = length as u16;
            self.out.extend_from_slice(&len16.to_le_bytes());
            self.out.extend_from_slice(&(!len16).to_le_bytes());
            self.out.extend_from_slice(&s[first..first + length]);
        } else if static_bytes == best {
            self.send(2 + last_bit, 3);
            self.compress_block_static();
        } else {
            self.send(4 + last_bit, 3);
            self.send((self.l.max_code - 256) as u32, 5);
            self.send(self.d.max_code as u32, 5);
            self.send((max_bl - 3) as u32, 4);
            for k in 0..=max_bl {
                self.send(self.bl.len[BL_ORDER[k]] as u32, 3);
            }
            send_tree(
                &self.l.len,
                self.l.max_code,
                &self.bl.codes,
                &self.bl.len,
                &mut self.bits,
                &mut self.n_bits,
                &mut self.out,
            );
            send_tree(
                &self.d.len,
                self.d.max_code,
                &self.bl.codes,
                &self.bl.len,
                &mut self.bits,
                &mut self.n_bits,
                &mut self.out,
            );
            self.compress_block_dynamic();
        }
        self.init_block();
    }

    #[inline(always)]
    fn insert(&mut self, s: &[u8], i: usize, base: u32) -> usize {
        let p = s.as_ptr();
        let h = unsafe {
            (((*p.add(i) as usize) << 10)
                ^ ((*p.add(i + 1) as usize) << 5)
                ^ (*p.add(i + 2) as usize))
                & 32767
        };
        let raw_p = self.head[h];
        self.prev[i & W_MASK] = raw_p;
        self.head[h] = base + (i as u32);
        if raw_p > base {
            (raw_p - base) as usize
        } else {
            0
        }
    }

    fn deflate_raw(&mut self, s: &[u8]) {
        let n = s.len();
        self.out.clear();
        let cap_hint = (n >> 1).max(64);
        if self.out.capacity() < cap_hint {
            self.out.reserve(cap_hint - self.out.capacity());
        }
        self.bits = 0;
        self.n_bits = 0;
        self.init_block();

        // Advance monotonic base so we avoid zeroing the 128 KB head table per call.
        if (self.base as u64) + (n as u64) + 2 >= (u32::MAX as u64) {
            self.head.fill(0);
            self.base = 1;
        }
        let base = self.base;

        let sp = s.as_ptr();
        let mut at = 0usize;
        let mut block = 0usize;
        let mut length = 2usize;
        let mut start = 0usize;
        let mut available = false;

        while at < n {
            let p = if at + 2 < n {
                self.insert(s, at, base)
            } else {
                0
            };
            let prev_length = length;
            let prev_start = start;
            let found = if p != 0 && prev_length < MAX_LAZY && at - p <= MAX_DIST {
                let left = n - at;
                let most = 258usize.min(left);
                let nice = NICE_MATCH.min(left);
                let limit = at.saturating_sub(MAX_DIST);
                let mut best = prev_length;
                let mut chain = if prev_length >= GOOD_MATCH {
                    MAX_CHAIN / 4
                } else {
                    MAX_CHAIN
                };
                let mut cur = p;
                let mut end_b = if best < most {
                    unsafe { (*sp.add(at + best), *sp.add(at + best - 1)) }
                } else {
                    (0, 0)
                };
                let prev_tbl = &*self.prev;
                loop {
                    let b = best;
                    let mut better = false;
                    if b < most
                        && unsafe { *sp.add(cur + b) == end_b.0 && *sp.add(cur + b - 1) == end_b.1 }
                    {
                        let mut l = 0usize;
                        unsafe {
                            let pa = sp.add(cur);
                            let pb = sp.add(at);
                            while l + 8 <= most {
                                let wa = (pa.add(l) as *const u64).read_unaligned();
                                let wb = (pb.add(l) as *const u64).read_unaligned();
                                let diff = wa ^ wb;
                                if diff != 0 {
                                    #[cfg(target_endian = "little")]
                                    {
                                        l += (diff.trailing_zeros() >> 3) as usize;
                                    }
                                    #[cfg(target_endian = "big")]
                                    {
                                        l += (diff.leading_zeros() >> 3) as usize;
                                    }
                                    break;
                                }
                                l += 8;
                            }
                            if l + 8 > most {
                                while l < most && *pa.add(l) == *pb.add(l) {
                                    l += 1;
                                }
                            }
                        }
                        if l > b {
                            start = cur;
                            best = l;
                            better = true;
                            if best < most {
                                end_b = unsafe { (*sp.add(at + best), *sp.add(at + best - 1)) };
                            }
                        }
                    }
                    if better && best >= nice {
                        break;
                    }
                    let raw_next = prev_tbl[cur & W_MASK];
                    if raw_next > base && chain > 1 {
                        let next = (raw_next - base) as usize;
                        if next > limit {
                            cur = next;
                            chain -= 1;
                            continue;
                        }
                    }
                    break;
                }
                let l = best.min(left);
                if l == 3 && at - start > TOO_FAR { 2 } else { l }
            } else {
                2
            };
            length = found;
            if prev_length >= 3 && found <= prev_length {
                let full = self.symbol(at - 1 - prev_start, prev_length - 3);
                let end_ins = at + prev_length - 2;
                for i in (at + 1)..=end_ins {
                    if i + 2 < n {
                        self.insert(s, i, base);
                    }
                }
                at += prev_length - 1;
                available = false;
                length = 2;
                if full {
                    self.flush_block(s, block, at - block, false);
                    block = at;
                }
            } else {
                if available {
                    let full = self.symbol(0, unsafe { *sp.add(at - 1) } as usize);
                    if full {
                        self.flush_block(s, block, at - block, false);
                        block = at;
                    }
                } else {
                    available = true;
                }
                at += 1;
            }
        }
        if available {
            let _ = self.symbol(0, unsafe { *sp.add(n - 1) } as usize);
        }
        self.flush_block(s, block, at - block, true);
        self.windup();
        self.base = base.wrapping_add(n as u32).wrapping_add(1);
        if self.out.capacity() > 512 * 1024 && self.out.len() <= 65536 {
            self.out.shrink_to(65536);
        }
    }
}

thread_local! {
    static DEFLATE_STATE: RefCell<DeflateState> = RefCell::new(DeflateState::new());
}

/// Raw DEFLATE (RFC 1951, zlib level 6) bit-for-bit identical to
/// `Map_format.Zlib_deflate.raw`. Returns the output length and writes a
/// thread-local pointer to `out_ptr` (valid until the next call on this thread).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_zlib_deflate_raw(
    src: *const u8,
    len: usize,
    out_ptr: *mut *const u8,
) -> usize {
    let input = if len == 0 {
        &[][..]
    } else {
        unsafe { std::slice::from_raw_parts(src, len) }
    };
    DEFLATE_STATE.with(|cell| {
        let mut st = cell.borrow_mut();
        st.deflate_raw(input);
        unsafe {
            *out_ptr = st.out.as_ptr();
        }
        st.out.len()
    })
}
