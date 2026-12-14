//! Sparse contour seeds reused across zooms. Intersect two offset
//! transects of each 8x8 patch with the 50 m family of index contours.
//! No vector line geometry or per-tile heap allocations.
use super::{N, SIZE};

const PATCH: usize = 8;
const SIDE: usize = 256 / PATCH;
pub const PATCHES: usize = SIDE * SIDE;
// Position (core texels), unit tangent, elevation, gradient, straight half-span.
pub type Anchor = [f32; 7];

fn weights(t: f32) -> ([f32; 4], [f32; 4]) {
    let s = 1. - t;
    let u = t * t;
    let v = u * t;
    (
        [
            s * s * s / 6.,
            (3. * v - 6. * u + 4.) / 6.,
            (-3. * v + 3. * u + 3. * t + 1.) / 6.,
            v / 6.,
        ],
        [-0.5 * s * s, 1.5 * u - 2. * t, -1.5 * u + t + 0.5, 0.5 * u],
    )
}

// The cubic B-spline and partial derivatives used in relief.ml, in grid units.
fn surface(q: &[u16; SIZE], x: f32, y: f32) -> (f32, f32, f32) {
    let (wx, dx) = weights(x.fract());
    let (wy, dy) = weights(y.fract());
    let start = (y as usize + 1) * N + x as usize + 1;
    let (mut h, mut gx, mut gy) = (0., 0., 0.);
    for j in 0..4 {
        let (mut z, mut d) = (0., 0.);
        for k in 0..4 {
            let v = q[start + j * N + k] as f32;
            z += wx[k] * v;
            d += dx[k] * v;
        }
        h += wy[j] * z;
        gx += wy[j] * d;
        gy += dy[j] * z;
    }
    (h, gx, gy)
}

fn snap(
    q: &[u16; SIZE],
    mut x: f32,
    mut y: f32,
    target: f32,
    step: f32,
    elevation: f32,
) -> Option<(Anchor, f32)> {
    for _ in 0..2 {
        if !(4.0..252.).contains(&x) || !(4.0..252.).contains(&y) {
            return None;
        }
        let (h, gx, gy) = surface(q, x, y);
        let norm2 = gx * gx + gy * gy;
        if norm2 < 1e-6 {
            return None;
        }
        let delta = (target - h) / norm2;
        x += gx * delta;
        y += gy * delta;
    }
    if !(4.0..252.).contains(&x) || !(4.0..252.).contains(&y) {
        return None;
    }
    let (h, gx, gy) = surface(q, x, y);
    let g = (gx * gx + gy * gy).sqrt();
    if g * step < 0.2 || (h - target).abs() > 0.01 * g {
        return None;
    }
    // Flip the tangent for upright text. Check both ends of a short chord
    // for bends and steep changes of slope, including near saddles.
    let sign = if gy < 0. { -1. } else { 1. };
    let (tx, ty) = (sign * gy / g, -sign * gx / g);
    let mut cost: f32 = 0.;
    for d in [-3., 3.] {
        let (z, u, v) = surface(q, x + d * tx, y + d * ty);
        if u * gx + v * gy < 0.4 * g * g {
            return None;
        }
        cost = cost
            .max((z - target).abs() / g)
            .max((u * tx + v * ty).abs() / g);
    }
    (cost < 0.55).then_some(([x, y, tx, ty, elevation, g * step, 0.], cost))
}

// Starting at the snapped anchor, follow the level set in both directions.
// Advance along the text baseline, predicting the next lateral offset from
// the last tangent and correcting along the normal. Stop at a turn, saddle,
// tile boundary or excessive departure from the baseline. Only trace the
// winning seed of each patch. One span serves all display zooms.
fn straight_span(q: &[u16; SIZE], base: f32, step: f32, a: Anchor) -> f32 {
    let [x, y, tx, ty, elevation, gradient, _] = a;
    let target = (elevation - base) / step;
    // Keep the high side consistent: a sign reversal would jump across
    // a ridge onto a neighbouring contour with the same elevation.
    let (_, gx, gy) = surface(q, x, y);
    let initial_normal = gy * tx - gx * ty;
    let mut span = 20.;
    for sign in [-1., 1.] {
        let mut offset = 0.;
        let mut slope = 0.;
        let mut reached = 0.;
        for distance in [1.5, 3., 5., 7., 9., 12., 15., 18., 20.] {
            if distance > span {
                break;
            }
            offset += slope * sign * (distance - reached);
            let u = x + sign * distance * tx - offset * ty;
            let v = y + sign * distance * ty + offset * tx;
            if !(0.0..256.).contains(&u) || !(0.0..256.).contains(&v) {
                break;
            }
            let (h, gx, gy) = surface(q, u, v);
            let normal = gy * tx - gx * ty;
            if normal * initial_normal <= 0. || normal.abs() * step < 0.3 * gradient {
                break;
            }
            slope = -(gx * tx + gy * ty) / normal;
            let correction = (target - h) / normal;
            offset += correction;
            if slope.abs() > 0.7 || correction.abs() > 1. || offset.abs() > 0.24 * distance {
                break;
            }
            reached = distance;
        }
        span = reached;
    }
    span
}

pub fn extract(q: &[u16; SIZE], base: f32, step: f32, out: &mut [Anchor; PATCHES]) -> usize {
    let mut count = 0;
    for row in 0..SIDE {
        for col in 0..SIDE {
            let mut best = f32::INFINITY;
            // Jitter the transects deterministically so labels do not
            // line up in regular screen rows under overzoom.
            let seed = ((row * SIDE + col) as u32).wrapping_mul(2654435761);
            let offset = |bits: u32| 1 + bits as usize % (PATCH - 1);
            for (dx, dy) in [(1, 0), (0, 1)] {
                let x0 = col * PATCH + dy * offset(seed >> 16);
                let y0 = row * PATCH + dx * offset(seed >> 24);
                for k in 0..PATCH {
                    let x = x0 + dx * k;
                    let y = y0 + dy * k;
                    let i = (y + 2) * N + x + 2;
                    let a = base + step * q[i] as f32;
                    let b = base + step * q[i + dx + N * dy] as f32;
                    // Half-open segments count an exact vertex once. Ignore
                    // cliffs spanning more than one index interval per sample.
                    let level = (a.max(b) / 50.).floor() * 50.;
                    if a.min(b) >= level || (b - a).abs() > 50. || level.abs() > 20000. {
                        continue;
                    }
                    let f = (level - a) / (b - a);
                    if let Some((anchor, cost)) = snap(
                        q,
                        x as f32 + f * dx as f32,
                        y as f32 + f * dy as f32,
                        (level - base) / step,
                        step,
                        level,
                    ) {
                        let penalty = if level % 250. == 0. {
                            0.
                        } else if level % 100. == 0. {
                            0.08
                        } else {
                            0.16
                        };
                        if cost + penalty < best {
                            out[count] = anchor;
                            best = cost + penalty;
                        }
                    }
                }
            }
            if best.is_finite() {
                let span = straight_span(q, base, step, out[count]);
                if span > 0. {
                    out[count][6] = span;
                    count += 1;
                }
            }
        }
    }
    count
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn repeated_positions_along_a_straight_contour() {
        // One 50 m contour crosses the tile from north to south. Even
        // after overzoom there should be a choice of nearby positions.
        let mut q = [0; SIZE];
        for (i, h) in q.iter_mut().enumerate() {
            *h = (i % N) as u16;
        }
        let mut out = [[0.; 7]; PATCHES];
        let count = extract(&q, 0., 0.25, &mut out);
        assert!(count >= 30);
        for &[x, _, _, _, z, _, _] in &out[..count] {
            assert!((x - 198.).abs() < 0.001);
            assert_eq!(z, 50.);
        }
    }

    #[test]
    fn trace_shortens_at_bends_and_edges() {
        let mut q = [0; SIZE];
        for (i, h) in q.iter_mut().enumerate() {
            *h = (i / N * 8) as u16;
        }
        // A straight east-west contour at y=128, then the same contour
        // close to the left edge, then a sharp bend just to the east.
        let mut a = [128., 128., 1., 0., 260., 2., 0.];
        assert_eq!(straight_span(&q, 0., 0.25, a), 20.);
        a[0] = 8.;
        assert_eq!(straight_span(&q, 0., 0.25, a), 7.);
        a[0] = 128.;
        for (i, h) in q.iter_mut().enumerate() {
            *h += (i % N).saturating_sub(136) as u16 * 8;
        }
        let span = straight_span(&q, 0., 0.25, a);
        assert!((3.0..7.).contains(&span));
    }

    #[test]
    fn plane_and_plateau() {
        let mut out = [[0.; 7]; PATCHES];
        let mut q = [0; SIZE];
        assert_eq!(extract(&q, 100., 0.25, &mut out), 0);
        for (i, h) in q.iter_mut().enumerate() {
            *h = (4 * (i % N) + 8 * (i / N)) as u16;
        }
        let count = extract(&q, -206., 0.25, &mut out);
        assert!(count > 50);
        for &[x, y, tx, ty, z, g, _] in &out[..count] {
            assert_eq!(z % 50., 0.);
            assert!((x + 2. * y - 200. - z).abs() < 0.001);
            assert!(tx >= 0. && (tx + 2. * ty).abs() < 0.001);
            assert!((g - 5f32.sqrt()).abs() < 0.001);
        }
    }
}
