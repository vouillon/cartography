//! Sparse contour seeds reused across zooms. Intersect two offset
//! transects of each 8x8 patch with the 50 m family of index contours,
//! falling back to 10 m minor contours when a patch has no index crossing.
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
    // A transect can end at 256. Evaluate the final cell at t=1 as in GLSL.
    let ix = (x as usize).min(255);
    let iy = (y as usize).min(255);
    let (wx, dx) = weights(x - ix as f32);
    let (wy, dy) = weights(y - iy as f32);
    let start = (iy + 1) * N + ix + 1;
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

pub struct Blend<'a> {
    pub parent: &'a [u16; SIZE],
    pub base: f32,
    pub step: f32,
    pub scale: f32,
    pub offset: [f32; 2], // parent texels
    pub mask: u16,
    pub width: f32,
}

impl Blend<'_> {
    // Match detailWeight in web/relief.ml. Partial derivatives are wrt
    // detail texels, including at a diagonal-only contact.
    fn weight(&self, x: f32, y: f32) -> (f32, f32, f32) {
        let (w, dx, dy) = Self::edge_weight(self.mask as u8, self.width, x, y);
        if self.mask < 256 {
            return (w, dx, dy);
        }
        let (v, vx, vy) = Self::edge_weight((self.mask >> 8) as u8, 2., x, y);
        (w * v, dx * v + w * vx, dy * v + w * vy)
    }

    fn edge_weight(mask: u8, width: f32, x: f32, y: f32) -> (f32, f32, f32) {
        if mask == 0 {
            return (1., 0., 0.);
        }
        let east = u8::from(x > 128.);
        let south = u8::from(y > 128.);
        let ramp = |v: f32| {
            let t = (v.min(256. - v) / width).clamp(0., 1.);
            (
                t * t * (3. - 2. * t),
                6. * t * (1. - t) * (128. - v).signum() / width,
            )
        };
        let (u, du) = ramp(x);
        let (v, dv) = ramp(y);
        match (mask & (1 << east) != 0, mask & (4 << south) != 0) {
            (true, true) => (u * v, du * v, u * dv),
            (true, false) => (u, du, 0.),
            (false, true) => (v, 0., dv),
            _ if mask & (16 << (east + 2 * south)) != 0 => {
                (1. - (1. - u) * (1. - v), du * (1. - v), (1. - u) * dv)
            }
            _ => (1., 0., 0.),
        }
    }

    fn sample(&self, x: f32, y: f32) -> (f32, f32, f32) {
        surface(
            self.parent,
            self.offset[0] + x * self.scale,
            self.offset[1] + y * self.scale,
        )
    }
}

struct Terrain<'a> {
    q: &'a [u16; SIZE],
    base: f32,
    step: f32,
    blend: Option<Blend<'a>>,
}

impl Terrain<'_> {
    // Use the existing cheap raw grid transects to seed the search. Blend
    // their heights too, so contours introduced by the parent can be found.
    fn seed(&self, x: usize, y: usize) -> f32 {
        let h = self.base + self.step * self.q[(y + 2) * N + x + 2] as f32;
        if let Some(b) = &self.blend {
            let w = b.weight(x as f32, y as f32).0;
            if w < 1. {
                let p = b.base + b.step * b.sample(x as f32, y as f32).0;
                return h + (1. - w) * (p - h);
            }
        }
        h
    }

    // Keep snap, curvature and span checks in the detail grid's units.
    fn sample(&self, x: f32, y: f32) -> (f32, f32, f32) {
        let (h, gx, gy) = surface(self.q, x, y);
        if let Some(b) = &self.blend {
            let (w, wx, wy) = b.weight(x, y);
            if w < 1. {
                let (p, px, py) = b.sample(x, y);
                let delta = ((b.base - self.base) + p * b.step) / self.step - h;
                let k = (1. - w) * b.scale * b.step / self.step;
                return (
                    h + (1. - w) * delta,
                    w * gx + k * px - delta * wx,
                    w * gy + k * py - delta * wy,
                );
            }
        }
        (h, gx, gy)
    }
}

fn snap(terrain: &Terrain<'_>, mut x: f32, mut y: f32, elevation: f32) -> Option<(Anchor, f32)> {
    let step = terrain.step;
    let target = (elevation - terrain.base) / step;
    for _ in 0..4 {
        if !(4.0..252.).contains(&x) || !(4.0..252.).contains(&y) {
            return None;
        }
        let (h, gx, gy) = terrain.sample(x, y);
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
    let (h, gx, gy) = terrain.sample(x, y);
    let g = (gx * gx + gy * gy).sqrt();
    if g * step < 0.2 || (h - target).abs() > 0.01 * g {
        return None;
    }
    // Flip the tangent for upright text. Check both ends of a short chord
    // for bends and steep changes of slope, including near saddles; longer
    // straightness requirements are enforced later in CSS pixels via straight_span.
    let sign = if gy < 0. { -1. } else { 1. };
    let (tx, ty) = (sign * gy / g, -sign * gx / g);
    let mut cost: f32 = 0.;
    for d in [-1.5, 1.5] {
        let (z, u, v) = terrain.sample(x + d * tx, y + d * ty);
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
fn straight_span(terrain: &Terrain<'_>, a: Anchor) -> f32 {
    let step = terrain.step;
    let base = terrain.base;
    let [x, y, tx, ty, elevation, gradient, _] = a;
    let target = (elevation - base) / step;
    // Keep the high side consistent: a sign reversal would jump across
    // a ridge onto a neighbouring contour with the same elevation.
    let (_, gx, gy) = terrain.sample(x, y);
    let initial_normal = gy * tx - gx * ty;
    let mut span = 20.;
    for sign in [-1., 1.] {
        let mut offset = 0.;
        let mut slope = 0.;
        let mut reached = 0.;
        for distance in [0.75, 1.5, 3., 5., 7., 9., 12., 15., 18., 20.] {
            if distance > span {
                break;
            }
            offset += slope * sign * (distance - reached);
            let u = x + sign * distance * tx - offset * ty;
            let v = y + sign * distance * ty + offset * tx;
            if !(0.0..256.).contains(&u) || !(0.0..256.).contains(&v) {
                break;
            }
            let (h, gx, gy) = terrain.sample(u, v);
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
    extract_surface(q, base, step, None, out)
}

pub fn extract_surface(
    q: &[u16; SIZE],
    base: f32,
    step: f32,
    blend: Option<Blend<'_>>,
    out: &mut [Anchor; PATCHES],
) -> usize {
    if !base.is_finite() || !(step > 0. && step.is_finite()) {
        return 0;
    }
    if let Some(b) = &blend
        && (!b.base.is_finite()
            || !(b.step > 0. && b.step.is_finite())
            || !(b.scale > 0. && b.scale.is_finite())
            || !b.offset[0].is_finite()
            || !b.offset[1].is_finite()
            || (b.mask as u8 != 0 && !(b.width > 0. && b.width <= 128.)))
    {
        return 0;
    }
    let terrain = Terrain {
        q,
        base,
        step,
        blend,
    };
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
                let mut last = terrain.seed(x0, y0);
                for k in 0..PATCH {
                    let x = x0 + dx * k;
                    let y = y0 + dy * k;
                    let a = last;
                    let b = terrain.seed(x + dx, y + dy);
                    last = b;
                    // Half-open segments count an exact vertex once. Ignore
                    // sea level (0 m) and cliffs spanning more than one interval.
                    // Index contours (50 m family, score < 1) always beat minor
                    // contours (20 m at 1+, odd 10 m at 2+) in the same patch.
                    let level50 = (a.max(b) / 50.).floor() * 50.;
                    if a.min(b) < level50
                        && (b - a).abs() <= 50.
                        && level50 != 0.
                        && level50.abs() <= 20000.
                    {
                        let penalty = if level50 % 250. == 0. {
                            0.
                        } else if level50 % 100. == 0. {
                            0.08
                        } else {
                            0.16
                        };
                        if penalty < best {
                            let f = (level50 - a) / (b - a);
                            if let Some((anchor, cost)) = snap(
                                &terrain,
                                x as f32 + f * dx as f32,
                                y as f32 + f * dy as f32,
                                level50,
                            ) && cost + penalty < best
                            {
                                out[count] = anchor;
                                best = cost + penalty;
                            }
                        }
                    } else if best >= 1. && (b - a).abs() <= 10. {
                        let level10 = (a.max(b) / 10.).floor() * 10.;
                        if a.min(b) < level10
                            && level10 != 0.
                            && level10 % 50. != 0.
                            && level10.abs() <= 20000.
                        {
                            let penalty = if level10 % 20. == 0. { 1. } else { 2. };
                            if penalty < best {
                                let f = (level10 - a) / (b - a);
                                if let Some((anchor, cost)) = snap(
                                    &terrain,
                                    x as f32 + f * dx as f32,
                                    y as f32 + f * dy as f32,
                                    level10,
                                ) && cost + penalty < best
                                {
                                    out[count] = anchor;
                                    best = cost + penalty;
                                }
                            }
                        }
                    }
                }
            }
            if best.is_finite() {
                let span = straight_span(&terrain, out[count]);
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
        let fifties: Vec<_> = out[..count].iter().filter(|a| a[4] == 50.).collect();
        assert!(fifties.len() >= 30);
        for &&[x, _, _, _, z, _, _] in &fifties {
            assert!((x - 198.).abs() < 0.001);
            assert_eq!(z, 50.);
        }
        // Minor contours fill other patches without displacing the 50 m line.
        assert!(out[..count].iter().any(|a| a[4] == 20.));
        assert!(out[..count].iter().all(|a| a[4] != 0. && a[4] % 10. == 0.));
    }

    #[test]
    fn transition_introduces_a_contour_between_two_flat_surfaces() {
        let q = [0; SIZE];
        let mut out = [[0.; 7]; PATCHES];
        assert_eq!(extract(&q, 40., 0.25, &mut out), 0);
        // The entire slope is the derivative of the blend weight. At the
        // midpoint of this west ramp it is -20 * 1.5 / 24 metres per texel.
        let blend = Blend {
            parent: &q,
            base: 60.,
            step: 1.,
            scale: 0.5,
            offset: [128., 128.],
            mask: 1,
            width: 24.,
        };
        let count = extract_surface(&q, 40., 0.25, Some(blend), &mut out);
        assert!(count >= 30);
        for &[x, _, tx, ty, z, g, span] in &out[..count] {
            assert_eq!(z, 50.);
            assert!((x - 12.).abs() < 0.001);
            assert!(tx.abs() < 0.001 && (ty.abs() - 1.).abs() < 0.001);
            assert!((g - 1.25).abs() < 0.001 && span > 0.);
        }
    }

    #[test]
    fn sparse_seam_meets_outer_ramp() {
        let q = [0; SIZE];
        let blend = Blend {
            parent: &q,
            base: 0.,
            step: 1.,
            scale: 0.125,
            offset: [0., 0.],
            mask: (1 << 8) | 4,
            width: 96.,
        };
        // West is an internal hole, north the outer perimeter.
        assert_eq!(blend.weight(0., 48.), (0., 0., 0.));
        assert_eq!(blend.weight(1., 48.), (0.25, 0.375, 0.75 / 96.));
        assert_eq!(blend.weight(2., 48.), (0.5, 0., 1.5 / 96.));
        assert_eq!(blend.weight(2., 96.), (1., 0., 0.));
        let corner = Blend {
            mask: 16 << 8,
            ..blend
        };
        assert_eq!(corner.weight(0., 0.), (0., 0., 0.));
        assert_eq!(corner.weight(1., 1.), (0.75, 0.375, 0.375));
    }

    #[test]
    fn trace_shortens_at_bends_and_edges() {
        let mut q = [0; SIZE];
        for (i, h) in q.iter_mut().enumerate() {
            *h = (i / N * 8) as u16;
        }
        // A straight east-west contour at y=128, then the same contour
        // close to the left edge, then a sharp bend just to the east.
        let span = |q: &[u16; SIZE], a| {
            straight_span(
                &Terrain {
                    q,
                    base: 0.,
                    step: 0.25,
                    blend: None,
                },
                a,
            )
        };
        let mut a = [128., 128., 1., 0., 260., 2., 0.];
        assert_eq!(span(&q, a), 20.);
        a[0] = 8.;
        assert_eq!(span(&q, a), 7.);
        a[0] = 128.;
        for (i, h) in q.iter_mut().enumerate() {
            *h += (i % N).saturating_sub(136) as u16 * 8;
        }
        let span = span(&q, a);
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
        assert!(out[..count].iter().any(|a| a[4] == -50.));
        assert!(out[..count].iter().any(|a| a[4] == 50.));
        for &[x, y, tx, ty, z, g, _] in &out[..count] {
            assert!(z != 0. && z % 10. == 0.);
            assert!((x + 2. * y - 200. - z).abs() < 0.001);
            assert!(tx >= 0. && (tx + 2. * ty).abs() < 0.001);
            assert!((g - 5f32.sqrt()).abs() < 0.001);
        }
    }

    #[test]
    fn index_contours_beat_minor_contours_in_same_patch() {
        // Gentle ramp crossing both 40 m and 50 m inside the same 8x8 patch.
        let mut q = [0; SIZE];
        for (i, h) in q.iter_mut().enumerate() {
            *h = ((i % N) * 10) as u16;
        }
        let mut out = [[0.; 7]; PATCHES];
        let count = extract(&q, 0., 0.25, &mut out);
        // x = 18 -> 50 m, x = 14 -> 40 m (both in patch col 2, x in 16..24? Use x in 16..24).
        // At step 0.25 * 10 = 2.5 m/texel: 40 m at x=14, 50 m at x=18; 100 m at x=38, 90 m at x=34 (both in col 4, x in 32..40).
        let col4: Vec<_> = out[..count]
            .iter()
            .filter(|a| (32.0..40.0).contains(&a[0]))
            .collect();
        assert!(col4.len() >= 25);
        assert!(col4.iter().all(|a| a[4] == 100.));
    }

    #[test]
    fn invalid_surface_parameters_return_empty() {
        let mut q = [0; SIZE];
        for (i, h) in q.iter_mut().enumerate() {
            *h = (i % N) as u16;
        }
        let mut out = [[0.; 7]; PATCHES];
        assert_eq!(extract(&q, f32::NAN, 0.25, &mut out), 0);
        assert_eq!(extract(&q, 0., 0., &mut out), 0);
        assert_eq!(extract(&q, 0., -0.25, &mut out), 0);
        let valid = Blend {
            parent: &q,
            base: 0.,
            step: 0.25,
            scale: 0.5,
            offset: [0., 0.],
            mask: 1,
            width: 24.,
        };
        for bad in [
            Blend { width: 0., ..valid },
            Blend {
                width: 129.,
                ..valid
            },
            Blend {
                width: f32::NAN,
                ..valid
            },
            Blend { scale: 0., ..valid },
            Blend { step: 0., ..valid },
        ] {
            assert_eq!(extract_surface(&q, 0., 0.25, Some(bad), &mut out), 0);
        }
        // High-byte sparse seam mask does not use width.
        let seam_only = Blend {
            mask: 1 << 8,
            width: 0.,
            ..valid
        };
        assert!(extract_surface(&q, 0., 0.25, Some(seam_only), &mut out) > 0);
    }
}
