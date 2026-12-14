//! The decoder: `Tri_codec.decode_ints`, `decode_feature` and `tree`
//! (`osm/render/format/tri_codec.ml`), with the same checks, in the same
//! order where it matters for the output.
//!
//! Streams, per feature of every group with triangles (`index_count > 0`),
//! in order, in `tri_topology` (unsigned LEB128 varints, at most 4 bytes;
//! `z` marks a zigzagged signed value):
//!
//! ```text
//! h = 0                     no triangle
//! h = 4 m  (m >= 3)         one component whose walk is the feature's points
//!                           0, 1, ..., m - 1
//! h = 4 C + 2               C components; per component:
//!     R                     runs of its walk (R >= 1), then per run:
//!       z(start - cursor)   first point, relative to the feature's first point,
//!                           minus the cursor (0 at each feature, then
//!                           start + len of the last run)
//!       z(len)              len > 0: start, start + 1, ...;
//!                           len < 0: start, start - 1, ... (|len| points)
//! h = 2 T + 1               explicit: T triangles, 3 T varints (points
//!                           relative to the feature's first point)
//! ```
//!
//! and in `tri_bits`, per component, the masks of its `m - 2` triangles in
//! the preorder of the tree on the edge from the walk's last point to its
//! first (1: a left child, 2: a right one), four to a byte from the low bits
//! up. The triangle on walk positions `(i, j)` with apex `k` is
//! `(L[i], L[k], L[j])`.
//!
//! # The walk
//!
//! [`tree`] is iterative (a fan gives a tree as deep as its walk is long). A
//! position `at` goes round the walk: a triangle's first point is where it
//! stands when the triangle comes, its second where it stands once the left
//! subtree is done (one step on if there is none), its third likewise after
//! the right subtree. A triangle waiting for a subtree is on the stack as
//! its slot (index position) times 4 plus a state: 0 (its left subtree, no
//! right one), 1 (its left one, a right one to come) or 2 (its right one).
//! Its slots are written as if known, then again once they are: the masks
//! are about as random as two bits can be, so the loop has as few branches
//! as it can (the one left is the end of an unwinding).
//!
//! # Bounds
//!
//! The chunk is checked first ([`crate::Chunk::parse`]): the output holds
//! the sum of the groups' `index_count`, every group's range starts where
//! the previous one with triangles ended, every feature's points are within
//! the chunk's. Then before any write: a feature's indices fit in its group's
//! range (`limit`), a walk is at most `(limit - ni) / 3 + 2` points (the
//! triangles the group still has room for, plus 2) and fits in the walk
//! scratch, its triangles' masks are in `tri_bits`, and the stack scratch
//! holds one entry per triangle plus one. In the tree, every step is
//! checked against the walk's end. The hot loop indexes without bounds
//! checks on the strength of these (with `debug_assert!`s, on in the tests
//! and the fuzz).

use crate::Error;
use crate::chunk::Chunk;

/// The length each scratch array (`walk`, `stack`) needs for a chunk of up
/// to `max_indices` indices: a walk has at most `max_indices / 3 + 2`
/// points (its triangles plus 2), the stack at most one entry per triangle
/// plus one.
pub const fn scratch_len(max_indices: usize) -> usize {
    max_indices / 3 + 2
}

/// An index type of the output: `u16` or `u32`, stored little-endian.
pub trait Index: Copy {
    /// The index `v` (less than the chunk's points: it fits).
    fn of(v: u32) -> Self;
}

impl Index for u16 {
    #[inline(always)]
    fn of(v: u32) -> u16 {
        (v as u16).to_le()
    }
}

impl Index for u32 {
    #[inline(always)]
    fn of(v: u32) -> u32 {
        v.to_le()
    }
}

/// The decoder's state over one chunk's streams.
struct State<'a, 'o, T> {
    topo: &'a [u8],
    tp: usize,
    bits: &'a [u8],
    /// Masks read.
    mp: usize,
    out: &'o mut [T],
    /// Indices written.
    ni: usize,
    walk: &'o mut [u32],
    stack: &'o mut [u32],
}

/// The signed value of a zigzagged varint.
fn unzigzag(z: u32) -> i64 {
    (z >> 1) as i64 ^ -((z & 1) as i64)
}

#[inline(always)]
fn get<T: Copy>(a: &[T], i: usize) -> T {
    debug_assert!(i < a.len());
    // SAFETY: every caller's index is within bounds (module doc, "Bounds").
    unsafe { *a.get_unchecked(i) }
}

#[inline(always)]
fn set<T>(a: &mut [T], i: usize, v: T) {
    debug_assert!(i < a.len());
    // SAFETY: as `get`.
    unsafe { *a.get_unchecked_mut(i) = v }
}

impl<T: Index> State<'_, '_, T> {
    #[inline]
    fn varint(&mut self) -> Result<u32, Error> {
        let mut v = 0u32;
        let mut shift = 0u32;
        loop {
            let Some(&c) = self.topo.get(self.tp) else {
                return Err(Error::Varint);
            };
            if shift > 21 {
                return Err(Error::Varint);
            }
            self.tp += 1;
            v |= ((c & 0x7F) as u32) << shift;
            shift += 7;
            if c < 0x80 {
                return Ok(v);
            }
        }
    }

    /// The triangles of the walk of `m` points in `self.walk`, from the
    /// masks, into the indices `ni ..`, within `limit`.
    fn tree(&mut self, m: usize, limit: usize) -> Result<(), Error> {
        if m < 3 {
            return Err(Error::Range);
        }
        let nt = m - 2;
        if 3 * nt > limit - self.ni {
            return Err(Error::Range);
        }
        if self.mp + nt > 4 * self.bits.len() {
            return Err(Error::Bits);
        }
        if self.stack.len() <= nt || self.walk.len() < m {
            return Err(Error::Scratch);
        }
        debug_assert!(limit <= self.out.len());
        let w = &self.walk[..m];
        let stack = &mut *self.stack;
        let out = &mut *self.out;
        let bits = self.bits;
        let last = m - 1;
        let (mut at, mut sp, mut mp, mut slot) = (0usize, 0usize, self.mp, self.ni);
        // m - 2 triangles exactly: the masks of a well-formed tree end it there.
        for _ in 0..nt {
            let msk = ((get(bits, mp >> 2) >> ((mp & 3) << 1)) & 3) as usize;
            mp += 1;
            let s = slot;
            slot += 3;
            set(out, s, T::of(get(w, at)));
            // One step for no left child, one more for no child at all.
            let a1 = at + 1 - (msk & 1);
            let a2 = a1 + (msk == 0) as usize;
            if a2 > last {
                return Err(Error::Tree);
            }
            set(out, s + 1, T::of(get(w, a1)));
            set(out, s + 2, T::of(get(w, a2)));
            at = a2;
            // State 0 for a mask of 1, 2 for 2, 1 for 3; pushed for a leaf
            // too, but not counted.
            set(stack, sp, ((s as u32) << 2) | ((96u32 >> (2 * msk)) & 3));
            sp += (msk != 0) as usize;
            if msk == 0 {
                // A subtree done: on to the triangles waiting for it.
                while sp > 0 {
                    let top = sp - 1;
                    let e = get(stack, top);
                    let es = (e >> 2) as usize;
                    let st = (e & 3) as usize;
                    // State 2: its third point; 0 and 1: its second.
                    set(out, es + 1 + (st >> 1), T::of(get(w, at)));
                    at += (st == 0) as usize;
                    if at > last {
                        return Err(Error::Tree);
                    }
                    // State 0: its third point, one step on; 2: the same
                    // again; 1: a placeholder, written again later.
                    set(out, es + 2, T::of(get(w, at)));
                    if st == 1 {
                        set(stack, top, ((es as u32) << 2) | 2);
                        break;
                    }
                    sp = top;
                }
            }
        }
        self.mp = mp;
        self.ni = slot;
        if sp != 0 || at != last {
            return Err(Error::Tree);
        }
        Ok(())
    }

    /// One feature, whose points are `base .. base + npts - 1`, into the
    /// indices `ni .. limit - 1`.
    fn feature(&mut self, base: usize, npts: usize, limit: usize) -> Result<(), Error> {
        let h = self.varint()? as usize;
        if h == 0 {
            Ok(())
        } else if h & 1 == 1 {
            let t = h >> 1;
            if 3 * t > limit - self.ni {
                return Err(Error::Range);
            }
            for _ in 0..3 * t {
                let v = self.varint()? as usize;
                if v >= npts {
                    return Err(Error::Range);
                }
                self.out[self.ni] = T::of((base + v) as u32);
                self.ni += 1;
            }
            Ok(())
        } else if h & 3 == 0 {
            // One component, walking up from the feature's first point. Its
            // size is checked before it is written (the OCaml decoder grows
            // its walk first, `tree` checks it next: the same rejections).
            let m = h >> 2;
            if m > npts {
                return Err(Error::Range);
            }
            if m < 3 || 3 * (m - 2) > limit - self.ni {
                return Err(Error::Range);
            }
            if m > self.walk.len() {
                return Err(Error::Scratch);
            }
            for (t, p) in self.walk[..m].iter_mut().enumerate() {
                *p = (base + t) as u32;
            }
            self.tree(m, limit)
        } else {
            let ncomp = h >> 2;
            if ncomp > limit - self.ni {
                return Err(Error::Range);
            }
            let npts = npts as i64;
            let mut cursor = 0i64;
            for _ in 0..ncomp {
                // The walk: at most as many points as the group has triangles
                // left, plus 2.
                let room = (limit - self.ni) / 3 + 2;
                let nruns = self.varint()? as usize;
                if nruns < 1 || nruns > room {
                    return Err(Error::Range);
                }
                let mut m = 0usize;
                for _ in 0..nruns {
                    let s = cursor + unzigzag(self.varint()?);
                    let l = unzigzag(self.varint()?);
                    let k = l.unsigned_abs() as usize;
                    if l == 0 || m + k > room {
                        return Err(Error::Range);
                    }
                    let step = l.signum();
                    let e = s + l - step;
                    if s < 0 || s >= npts || e < 0 || e >= npts {
                        return Err(Error::Range);
                    }
                    if m + k > self.walk.len() {
                        return Err(Error::Scratch);
                    }
                    let first = base as i64 + s;
                    for (t, p) in self.walk[m..m + k].iter_mut().enumerate() {
                        *p = (first + step * t as i64) as u32;
                    }
                    m += k;
                    cursor = s + l;
                }
                self.tree(m, limit)?;
            }
            Ok(())
        }
    }
}

/// Decodes `chunk` into `out`, exactly `chunk.index_count()` long. Returns
/// the number of indices.
pub(crate) fn run<T: Index>(
    chunk: &Chunk,
    out: &mut [T],
    walk: &mut [u32],
    stack: &mut [u32],
) -> Result<usize, Error> {
    debug_assert_eq!(out.len(), chunk.index_count());
    let total = out.len();
    let np = chunk.points() as i64;
    let nf = chunk.feature_count() as i64;
    let mut st = State {
        topo: chunk.topology,
        tp: 0,
        bits: chunk.bits,
        mp: 0,
        out,
        ni: 0,
        walk,
        stack,
    };
    for k in 0..chunk.group_count() {
        let g = chunk.group(k);
        if g.index_count <= 0 {
            continue;
        }
        if g.index_first != st.ni as i64 {
            return Err(Error::Groups);
        }
        let limit = g.index_first + g.index_count;
        if limit > total as i64 {
            return Err(Error::Groups);
        }
        let limit = limit as usize;
        let last = g.feature_first + g.feature_count - 1;
        if g.feature_first < 0 || last >= nf {
            return Err(Error::Groups);
        }
        let gend = g.point_first + g.point_count;
        for f in g.feature_first..=last {
            let base = chunk.feat_point(f as usize);
            let stop = if f < last {
                chunk.feat_point(f as usize + 1)
            } else {
                gend
            };
            if base < 0 || stop < base || stop > np {
                return Err(Error::Groups);
            }
            st.feature(base as usize, (stop - base) as usize, limit)?;
        }
        if st.ni != limit {
            return Err(Error::Mismatch);
        }
    }
    if st.tp != st.topo.len() || (st.mp + 3) / 4 != st.bits.len() {
        return Err(Error::Mismatch);
    }
    Ok(st.ni)
}
