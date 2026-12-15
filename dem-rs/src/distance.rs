//! Exact squared Euclidean distance to a zero byte, clipped at the fade radius.
//! Only the native overlay builder uses this filter.
use std::io::{self, Read, Write};

pub fn run(
    args: impl Iterator<Item = String>,
    mut input: impl Read,
    mut out: impl Write,
) -> io::Result<()> {
    let bad = || io::Error::other("expected --distance WIDTH HEIGHT RADIUS");
    let mut args = args.map(|s| s.parse::<usize>().map_err(|_| bad()));
    let width = args.next().ok_or_else(bad)??;
    let height = args.next().ok_or_else(bad)??;
    let radius = args.next().ok_or_else(bad)??;
    // The largest supported patch, including both halos, is 1305 square.
    // These limits also keep squared costs and intersections in i32.
    if args.next().is_some()
        || !(1..=2048).contains(&width)
        || !(1..=2048).contains(&height)
        || !(1..=128).contains(&radius)
    {
        return Err(bad());
    }
    let mut mask = vec![0; width * height];
    input.read_exact(&mut mask)?;
    let result = squared(&mask, width, radius as u16);
    for d in result {
        out.write_all(&d.to_le_bytes())?;
    }
    out.flush()
}

fn squared(mask: &[u8], width: usize, radius: u16) -> Vec<u16> {
    // Forward and backward vertical scans, contiguous within each row.
    let mut d = vec![radius; mask.len()];
    let mut previous = vec![radius; width];
    for (row, valid) in d.chunks_exact_mut(width).zip(mask.chunks_exact(width)) {
        for ((value, above), &v) in row.iter_mut().zip(&mut previous).zip(valid) {
            *value = if v == 0 { 0 } else { radius.min(*above + 1) };
            *above = *value;
        }
    }
    previous.fill(radius);
    let mut sites: Vec<(i32, i32, i32)> = Vec::with_capacity(width);
    for row in d.rchunks_exact_mut(width) {
        sites.clear();
        // Column x contributes cost (p-x)^2 + vertical[x]^2 at position p.
        // Store the lower envelope as (x, intercept, first winning pixel).
        // Each candidate enters and leaves the stack at most once.
        for (x, (&above, below)) in row.iter().zip(&mut previous).enumerate() {
            *below = above.min(*below + 1);
            if *below == radius {
                continue;
            }
            let x = x as i32;
            let intercept = x * x + i32::from(*below).pow(2);
            let mut start = 0;
            while let Some(&(last, cost, first)) = sites.last() {
                let crossing = (intercept - cost).div_euclid(2 * (x - last)) + 1;
                if crossing > first {
                    start = crossing;
                    break;
                }
                sites.pop();
            }
            sites.push((x, intercept, start));
        }
        let mut end = row.len();
        while let Some((x, intercept, first)) = sites.pop() {
            let start = (first as usize).min(end);
            for (p, value) in (start as i32..).zip(&mut row[start..end]) {
                let cost = p * p - 2 * p * x + intercept;
                *value = cost.min(i32::from(radius).pow(2)) as u16;
            }
            end = start;
        }
        row[..end].fill(radius * radius);
    }
    d
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exact_against_all_missing_vertices() {
        for (w, h) in [(1, 21), (19, 1), (23, 28), (57, 13)] {
            for stride in [1, 2, 7, 37, 101, 10000] {
                let mask: Vec<u8> = (0..w * h)
                    .map(|p| u8::from((p * 43 + 3) % stride != 0))
                    .collect();
                for radius in [1, 7, 24, 128] {
                    let actual = squared(&mask, w, radius);
                    for (p, &d) in actual.iter().enumerate() {
                        let expected = (0..mask.len())
                            .filter(|&q| mask[q] == 0)
                            .map(|q| {
                                (q % w).abs_diff(p % w).pow(2) + (q / w).abs_diff(p / w).pow(2)
                            })
                            .fold(usize::from(radius).pow(2), usize::min);
                        assert_eq!(usize::from(d), expected);
                    }
                }
            }
        }
    }

    #[test]
    fn binary_protocol() {
        let filter = |args: &str, data: &[u8]| {
            let mut bytes = vec![];
            run(args.split_whitespace().map(str::to_owned), data, &mut bytes)?;
            Ok::<_, io::Error>(bytes)
        };
        assert_eq!(
            filter("2 2 24", &[1, 0, 1, 1]).unwrap(),
            [1, 0, 0, 0, 2, 0, 1, 0]
        );
        for args in ["2 2", "2 2 0", "2 2 129", "0 2 1", "2 2 1 extra", "2 3 2"] {
            assert!(filter(args, &[0; 4]).is_err());
        }
    }
}
