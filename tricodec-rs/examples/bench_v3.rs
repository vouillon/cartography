//! Benchmark of the v3 decoding, natively (thread CPU time, the best of the passes):
//! the streams of real chunks: `part_lens` (BP32), with the first, bit-at-a-time
//! decoder (copied below) and with `bp32::decode`; the point streams (`pt_anchors_rice`,
//! `pt_deltas_rice`) with `rice::decode`; then the points alone (`decode_points`) and
//! chunks through the export table (`td_decode`: points and triangles of a v3 chunk's
//! geometry prefix, the triangles of a v2 chunk).
//!
//!   cargo run --release --example bench_v3 -- DIR NAME [PASSES]
//!
//! (DIR/NAME.map and DIR/NAME.chunks: a map of chunk format 2 or 3.)

use std::time::Duration;
use tricodec::container::{Container, DType};
use tricodec::ffi::{td_decode, td_input, td_reserve};
use tricodec::{bp32, rice};

#[repr(C)]
struct Timespec {
    sec: i64,
    nsec: i64,
}
unsafe extern "C" {
    fn clock_gettime(clock: i32, ts: *mut Timespec) -> i32;
}
/// Thread CPU time.
fn cpu() -> Duration {
    let mut t = Timespec { sec: 0, nsec: 0 };
    unsafe { clock_gettime(3, &mut t) };
    Duration::new(t.sec as u64, t.nsec as u32)
}

/// The first decoder of the crate (commit a15e213): one bit at a time.
fn decode_bitwise(bytes: &[u8], count: usize, out: &mut [u32]) -> Option<()> {
    let mut at = 0usize;
    let mut dst = 0usize;
    while dst < count {
        let bw = *bytes.get(at)? as usize;
        at += 1;
        if bw > 32 {
            return None;
        }
        let n = core::cmp::min(32, count - dst);
        let payload = (n * bw).div_ceil(8);
        let data = bytes.get(at..at + payload)?;
        let mut bit = 0usize;
        for i in 0..n {
            let mut value = 0u32;
            for j in 0..bw {
                if data[(bit + j) / 8] & (1 << ((bit + j) & 7)) != 0 {
                    value |= 1u32 << j;
                }
            }
            out[dst + i] = value;
            bit += bw;
        }
        at += payload;
        dst += n;
    }
    if at == bytes.len() { Some(()) } else { None }
}

fn f64s(b: &[u8]) -> Vec<f64> {
    b.chunks_exact(8)
        .map(|x| f64::from_le_bytes(x.try_into().unwrap()))
        .collect()
}

fn uleb(b: &[u8], at: &mut usize) -> u64 {
    let (mut v, mut s) = (0u64, 0);
    loop {
        let c = b[*at];
        *at += 1;
        v |= ((c & 127) as u64) << s;
        if c < 128 {
            return v;
        }
        s += 7;
    }
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let dir = std::path::PathBuf::from(&args[1]);
    let name = &args[2];
    let passes: usize = args.get(3).map_or(7, |s| s.parse().unwrap());
    let map = std::fs::read(dir.join(format!("{name}.map"))).unwrap();
    let data = std::fs::read(dir.join(format!("{name}.chunks"))).unwrap();
    // Version 7 (format 3): records of 9 values, the geometry prefix last (what is
    // decoded, as in the browser), pages of version 2.
    let (c, w) = match Container::parse(&map, b"OSMMAP\0\0", 7) {
        Ok(c) => (c, 9),
        Err(_) => (
            Container::parse(&map, b"OSMMAP\0\0", 6)
                .or_else(|_| Container::parse(&map, b"OSMMAP\0\0", 5))
                .unwrap(),
            8,
        ),
    };
    let rec = |v: Vec<f64>| {
        v.chunks_exact(w)
            .map(|r| {
                (
                    r[0] as usize,
                    r[if w == 9 { 8 } else { 1 }] as usize,
                    r[6] as usize,
                    r[7] as usize,
                )
            })
            .collect::<Vec<_>>()
    };
    let mut records = rec(f64s(c.section(b"chunks", DType::F64).unwrap().bytes));
    let index = c.section(b"index_file", DType::U8).unwrap().bytes;
    if !index.is_empty() {
        let idx = std::fs::read(dir.join(std::str::from_utf8(index).unwrap())).unwrap();
        for p in f64s(c.section(b"pages", DType::F64).unwrap().bytes).chunks_exact(4) {
            let page = Container::parse(
                &idx[p[0] as usize..(p[0] + p[1]) as usize],
                b"OSMMPAGE",
                if w == 9 { 2 } else { 1 },
            )
            .unwrap();
            records.extend(rec(f64s(
                page.section(b"chunks", DType::F64).unwrap().bytes,
            )));
        }
    }
    records.sort();
    records.retain(|&(o, _, _, _)| &data[o..o + 8] == b"OSMCHUNK");
    let v3 = u32::from_le_bytes(
        data[records[0].0 + 8..records[0].0 + 12]
            .try_into()
            .unwrap(),
    ) == tricodec::chunk_v3::VERSION;
    let mut groups =
        vec![0u32; tricodec::chunk_v3::groups_len(records.iter().map(|r| r.1).max().unwrap())];

    // ---- Streams: part_lens (BP32), points (Rice) ----
    let mut bp: Vec<(&[u8], usize)> = Vec::new();
    let mut lens_only: Vec<(&[u8], usize)> = Vec::new();
    let mut points: Vec<(&[u8], usize)> = Vec::new();
    let mut hist = [0usize; 33];
    let mut rice = false;
    if v3 {
        for &(o, l, _, _) in &records {
            let b = &data[o..o + l];
            let c = tricodec::chunk_v3::ChunkV3::parse(b, &mut groups).unwrap();
            let [part_lens, mp, anchors, deltas, _, _] = c.streams();
            let nf = c.feature_count();
            let (mut at, mut extra) = (0, 0);
            while at < mp.len() {
                uleb(mp, &mut at);
                extra += uleb(mp, &mut at) as usize;
            }
            let parts = nf + extra;
            let mut lens = vec![0u32; parts];
            bp32::decode(part_lens, parts, &mut lens).unwrap();
            let stored: usize = lens.iter().map(|&x| x as usize).sum();
            bp.push((part_lens, parts));
            lens_only.push((part_lens, parts));
            rice = true;
            let pts = [(anchors, 2 * nf), (deltas, 2 * (stored - nf))];
            for (s, n) in pts {
                points.push((s, n));
                if !rice {
                    bp.push((s, n));
                }
                // Block widths (BP32) or parameters k (Rice).
                let mut at = if rice {
                    let mut a = 0;
                    let u = uleb(s, &mut a);
                    a + u as usize
                } else {
                    0
                };
                let mut left = n;
                while left > 0 {
                    let m = left.min(32);
                    let bw = s[at] as usize;
                    hist[bw] += m;
                    at += 1 + (m * bw).div_ceil(8);
                    left -= m;
                }
            }
        }
        let max = bp.iter().chain(&points).map(|s| s.1).max().unwrap();
        let mut out = vec![0u32; max + 32];
        let mut q = vec![0u8; max + 32];
        let mut escm = vec![0u32; max.div_ceil(32)];
        let total: usize = hist.iter().sum();
        print!(
            "{name}: point values by block {} (%):",
            if rice { "k" } else { "width" }
        );
        for (w, &n) in hist.iter().enumerate() {
            if n * 1000 >= total {
                print!(" {w}:{:.1}", 100.0 * n as f64 / total as f64);
            }
        }
        println!();
        let mean_bits: f64 = hist
            .iter()
            .enumerate()
            .map(|(w, &n)| (w * n) as f64)
            .sum::<f64>()
            / total as f64;
        let mut time =
            |streams: &[(&[u8], usize)],
             f: &mut dyn FnMut(&[u8], usize, &mut [u32], &mut [u8], &mut [u32])| {
                let mut best = Duration::MAX;
                for _ in 0..passes {
                    let t0 = cpu();
                    for &(s, n) in streams {
                        f(s, n, &mut out, &mut q, &mut escm);
                    }
                    best = best.min(cpu() - t0);
                }
                best
            };
        let report = |label: &str, streams: &[(&[u8], usize)], t: Duration| {
            let ints: usize = streams.iter().map(|s| s.1).sum();
            let bytes: usize = streams.iter().map(|s| s.0.len()).sum();
            let s = t.as_secs_f64();
            println!(
                "  {label:34}: {:7.2} ms, {ints:9} integers in {bytes:9} bytes, {:6.2} ns/integer, {:7.0} MB/s decoded (u32), {:6.0} MB/s coded",
                1e3 * s,
                1e9 * s / ints as f64,
                4.0 * ints as f64 / s / 1e6,
                bytes as f64 / s / 1e6
            );
        };
        println!(
            "{name}: mean point {} {mean_bits:.2} bits",
            if rice { "k" } else { "width" }
        );
        let t = time(&bp, &mut |s, n, o, _, _| decode_bitwise(s, n, o).unwrap());
        report("BP32 streams, bit at a time", &bp, t);
        let t = time(&bp, &mut |s, n, o, _, _| {
            bp32::decode(s, n, o).unwrap();
        });
        report("BP32 streams, bp32::decode", &bp, t);
        let t = time(&lens_only, &mut |s, n, o, _, _| {
            bp32::decode(s, n, o).unwrap();
        });
        report("part_lens, bp32::decode", &lens_only, t);
        let t = time(&points, &mut |s, n, o, qq, e| {
            if rice {
                rice::decode(s, n, o, qq, e).unwrap();
            } else {
                bp32::decode(s, n, o).unwrap();
            }
        });
        report(
            if rice {
                "points, rice::decode"
            } else {
                "points, bp32::decode"
            },
            &points,
            t,
        );
    }

    // ---- Points only (v3): parse, part lengths, Rice, reconstruction ----
    if v3 && rice {
        let mp = records.iter().map(|r| r.3).max().unwrap();
        let mf = records.iter().map(|r| r.2).max().unwrap();
        let (mut out, mut fp, mut lens, mut extra, mut values) = (
            vec![0f32; 2 * mp],
            vec![0u32; mf],
            vec![0u32; mp],
            vec![0u32; mf],
            vec![0u32; 2 * mp],
        );
        let (mut q, mut escm) = (vec![0u8; 2 * mp + 32], vec![0u32; (2 * mp).div_ceil(32)]);
        let mut best = Duration::MAX;
        for _ in 0..passes {
            let t0 = cpu();
            for &(o, l, _, _) in &records {
                let c = tricodec::chunk_v3::ChunkV3::parse(&data[o..o + l], &mut groups).unwrap();
                c.decode_points(
                    &mut out,
                    &mut fp,
                    &mut lens,
                    &mut extra,
                    &mut values,
                    &mut q,
                    &mut escm,
                )
                .unwrap();
            }
            best = best.min(cpu() - t0);
        }
        let points: usize = records.iter().map(|r| r.3).sum();
        println!(
            "  points only (parse + decode_points): {:.1} ms in all, {:.3} ms/chunk, {:.2} ns/point",
            1e3 * best.as_secs_f64(),
            1e3 * best.as_secs_f64() / records.len() as f64,
            1e9 * best.as_secs_f64() / points as f64
        );
    }
    if v3 && !rice {
        println!(
            "  (BP32 points: a chunk of the first format-3 maps, refused by td_decode: whole chunks not timed)"
        );
        return;
    }

    // ---- Whole chunks through the export table ----
    let max_len = records.iter().map(|r| r.1).max().unwrap();
    let max_f = records.iter().map(|r| r.2).max().unwrap();
    let max_p = records.iter().map(|r| r.3).max().unwrap();
    let max_i = records
        .iter()
        .map(|&(o, l, _, _)| {
            if v3 {
                tricodec::chunk_v3::ChunkV3::parse(&data[o..o + l], &mut groups)
                    .unwrap()
                    .index_count()
            } else {
                tricodec::Chunk::parse(&data[o..o + l])
                    .unwrap()
                    .index_count()
            }
        })
        .max()
        .unwrap();
    assert_eq!(
        td_reserve(max_len as u32, max_p as u32, max_i as u32, max_f as u32),
        1
    );
    let mut per = vec![Duration::MAX; records.len()];
    let mut best = Duration::MAX;
    for _ in 0..passes {
        let t0 = cpu();
        for (k, &(o, l, _, _)) in records.iter().enumerate() {
            let t = cpu();
            unsafe { std::ptr::copy_nonoverlapping(data[o..].as_ptr(), td_input(), l) };
            let n = td_decode(l as u32);
            assert!(n >= 0, "chunk at {o}: error {n}");
            per[k] = per[k].min(cpu() - t);
        }
        best = best.min(cpu() - t0);
    }
    let points: usize = records.iter().map(|r| r.3).sum();
    let mut ms: Vec<f64> = per.iter().map(|d| 1e3 * d.as_secs_f64()).collect();
    ms.sort_by(|a, b| a.partial_cmp(b).unwrap());
    println!(
        "  td_decode (format {}, copy included): {} chunks, {:.1} ms in all, {:.3} ms/chunk mean, p50 {:.3}, max {:.3}; {:.1} ns/point",
        if v3 { 3 } else { 2 },
        records.len(),
        1e3 * best.as_secs_f64(),
        1e3 * best.as_secs_f64() / records.len() as f64,
        ms[ms.len() / 2],
        ms[ms.len() - 1],
        1e9 * best.as_secs_f64() / points as f64
    );
}
