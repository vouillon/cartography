//! Road centre lines, in local Mercator metres. Adapted from the centripetal
//! Catmull–Rom interpolator in Jérôme Vouillon's osm/line_smoothing.ml.
//! Work one span at a time so long roads need no temporary allocation.

use crate::chunk_v3::sqrt_f64;

// Half a CSS pixel at z19. Keep one geometry for the full-detail tier.
const FLATNESS: f64 = 0.149;
const MAX_DEVIATION: f64 = 1.1132; // 100 * 1e-7 projected degrees
const DEPTH: u32 = 2;
pub(crate) const MAX_SEGMENTS: usize = 1 << DEPTH;

#[derive(Clone, Copy, PartialEq)]
struct Point(f64, f64);

impl Point {
    fn mid(self, b: Self) -> Self {
        Self((self.0 + b.0) * 0.5, (self.1 + b.1) * 0.5)
    }
    fn sub(self, b: Self) -> Self {
        Self(self.0 - b.0, self.1 - b.1)
    }
    fn cross(self, b: Self) -> f64 {
        self.0 * b.1 - self.1 * b.0
    }
    fn write(self, dst: &mut [f32], at: &mut usize) {
        dst[*at] = self.0 as f32;
        dst[*at + 1] = self.1 as f32;
        *at += 2;
    }
}

// Incoming and outgoing Bézier controls at b. Reject sharp corners, coincident
// neighbours and excessive deviations on either side of the vertex.
fn controls(a: Point, b: Point, c: Point) -> Option<(Point, Point)> {
    let u = b.sub(a);
    let v = c.sub(b);
    let l = sqrt_f64(u.0 * u.0 + u.1 * u.1);
    let r = sqrt_f64(v.0 * v.0 + v.1 * v.1);
    if l == 0. || r == 0. || u.0 * v.0 + u.1 * v.1 < 0.8 * l * r {
        return None;
    }
    let sl = sqrt_f64(l);
    let sr = sqrt_f64(r);
    let left = l * sr / (sl + sr);
    let right = r * sl / (sl + sr);
    if left.max(right) * u.cross(v).abs() > 4. * MAX_DEVIATION * l * r {
        return None;
    }
    let dx = (u.0 / l + v.0 / r) / 3.;
    let dy = (u.1 / l + v.1 / r) / 3.;
    Some((
        Point(b.0 - left * dx, b.1 - left * dy),
        Point(b.0 + right * dx, b.1 + right * dy),
    ))
}

// De Casteljau subdivision. The control polygon bounds the distance from
// the chord. The depth limit also bounds decoder memory on arbitrary inputs.
fn flatten([a, b, c, d]: [Point; 4], depth: u32, tolerance: f64, dst: &mut [f32], at: &mut usize) {
    let chord = d.sub(a);
    let h = chord.cross(b.sub(a)).abs().max(chord.cross(c.sub(a)).abs());
    if depth == 0 || h * h <= tolerance * tolerance * (chord.0 * chord.0 + chord.1 * chord.1) {
        d.write(dst, at);
        return;
    }
    let ab = a.mid(b);
    let bc = b.mid(c);
    let cd = c.mid(d);
    let p = ab.mid(bc);
    let q = bc.mid(cd);
    let m = p.mid(q);
    flatten([a, ab, p, m], depth - 1, tolerance, dst, at);
    flatten([m, q, cd, d], depth - 1, tolerance, dst, at);
}

// Interleaved xy pairs without a break. Preserve all original vertices,
// including junctions. Wrap neighbours on roundabouts.
pub(crate) fn line(src: &[f32], dst: &mut [f32]) -> usize {
    let last = src.len() / 2 - 1;
    let point = |i: usize| Point(src[2 * i] as f64, src[2 * i + 1] as f64);
    let closed = last >= 3 && point(0) == point(last);
    // Small roundabouts show faceting on the entire circumference at z20+.
    // Use z21 precision for loops, still subject to the same subdivision cap.
    let tolerance = if closed { FLATNESS / 4. } else { FLATNESS };
    let wrap = if closed {
        controls(point(last - 1), point(0), point(1))
    } else {
        None
    };
    let mut at = 0;
    let mut prev = wrap;
    point(0).write(dst, &mut at);
    for i in 0..last {
        let a = point(i);
        let d = point(i + 1);
        let next = if i + 1 == last {
            wrap
        } else {
            controls(a, d, point(i + 2))
        };
        // At an open end or corner impose zero second derivative on its side.
        let (b, c) = match (prev, next) {
            (Some((_, b)), Some((c, _))) => (b, c),
            (Some((_, b)), None) => (b, b.mid(d)),
            (None, Some((c, _))) => (a.mid(c), c),
            (None, None) => {
                d.write(dst, &mut at);
                prev = next;
                continue;
            }
        };
        flatten([a, b, c, d], DEPTH, tolerance, dst, &mut at);
        prev = next;
    }
    at / 2
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{vec, vec::Vec};

    fn sample(src: &[f32]) -> Vec<f32> {
        let mut dst = vec![0.; (src.len() - 2) * MAX_SEGMENTS + 2];
        let n = line(src, &mut dst);
        dst.truncate(2 * n);
        dst
    }

    #[test]
    fn keeps_straights_corners_duplicates_and_excessive_deviations() {
        for src in [
            [0., 0., 10., 0., 20., 0.],
            [0., 0., 10., 0., 10., 10.],
            [0., 0., 0., 0., 10., 10.],
            [0., 0., 100., 0., 200., 30.],
        ] {
            assert_eq!(sample(&src), src);
        }
    }

    #[test]
    fn interpolates_unequal_spans_in_both_directions() {
        let src = [0., 0., 10., 0., 25., 6.];
        let dst = sample(&src);
        assert!(dst.len() > src.len());
        assert!(dst[3] < 0.);
        assert!(dst.chunks_exact(2).any(|p| p == [10., 0.]));
        let rev = sample(&[25., 6., 10., 0., 0., 0.]);
        assert!(dst.chunks_exact(2).eq(rev.chunks_exact(2).rev()));
    }

    #[test]
    fn closed_curve_wraps_across_the_first_vertex() {
        let src = [0., 0., 10., 2., 10., 20., -10., 20., -10., 2., 0., 0.];
        let dst = sample(&src);
        let last = dst.len() - 2;
        assert_eq!(dst[..2], dst[last..]);
        assert!(dst[2] > 0. && dst[2] < 10.);
        assert_eq!(dst[2], -dst[last - 2]);
        assert_eq!(dst[3], dst[last - 1]);
        // A non-wrapped endpoint would follow the chord (slope 0.2).
        assert!(dst[3] < 0.1 * dst[2]);
    }
}
