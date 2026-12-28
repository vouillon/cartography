//! Turn restrictions: the graph of a profile group where some vertices have
//! copies.
//!
//! A copy of a vertex stands for a way of having arrived there, from which
//! some turns are not allowed: it has the arcs of the allowed ones only. The
//! arcs of the group then join vertices or copies, and a shortest path among
//! them is a shortest route that obeys the restrictions. An edge next to a
//! restricted junction has several arcs in one direction, which differ by
//! their ends only: the weight, the length and the shape are the edge's.
//!
//! The builder (`cch_build::turns`) finds the copies; the pack stores, for a
//! group that has some:
//!
//! - the vertex of each copy (copy `i` is vertex `n + i` of the group's
//!   graph, `n` the vertices of the road graph);
//! - the arcs `(d, tail, head)` of each direction `d = 2 e + r` of an edge
//!   whose arcs are not just the road graph's own, ascending.
//!
//! [`Copies::new`] checks them against the road graph and makes the group's
//! graph. Its arcs, unlike those of the road graph, are only those open to
//! some profile of the group.

use crate::graph::Graph;
use crate::{Error, INVALID};
use alloc::borrow::Cow;
use alloc::vec;
use alloc::vec::Vec;

/// Bit 31 is reserved for `How` edge tags (`EDGE = 1 << 31`); also used in
/// `dir_slot[d]` to distinguish moved-direction groups from plain arc ids.
const EDGE: u32 = 1u32 << 31;
const MOVED_FLAG: u32 = EDGE;

/// The graph of a group with copies of vertices.
#[derive(Debug)]
pub struct Copies<'a> {
    /// The vertex of each copy, in the road graph.
    pub copy_of: Cow<'a, [u32]>,
    /// The arcs that are not the road graph's own: `d, tail, head`, ascending.
    pub moved: Cow<'a, [u32]>,
    /// The vertices, then the copies, and the arcs of the group: `first_out`
    /// and `head` only (no coordinates, no attributes).
    pub graph: Graph<'static>,
    /// Arc → arc of the road graph.
    pub base_arc: Vec<u32>,
    /// Per direction `d = 2 e + r`: `INVALID` if closed, sole arc id if plain,
    /// or `MOVED_FLAG | group_idx` if moved.
    dir_slot: Vec<u32>,
    /// Start offset of each moved group in both `moved_arcs` and `moved.as_chunks::<3>().0`.
    moved_first: Vec<u32>,
    /// Arc ids in `graph` for moved directions only.
    moved_arcs: Vec<u32>,
}

impl<'a> Copies<'a> {
    /// The graph of the arcs `open` of the road graph `g`, moved as the two
    /// arrays say (see the module). `arc_edge` gives the `2 e + r` of each
    /// arc of `g`, `edges` the number of edges.
    pub fn new(
        g: &Graph,
        arc_edge: &[u32],
        edges: usize,
        open: impl Fn(usize) -> bool,
        copy_of: Cow<'a, [u32]>,
        moved: Cow<'a, [u32]>,
    ) -> Result<Self, Error> {
        const BAD: Error = Error::Invalid("copies: arcs that do not match the road graph");
        let (n, m) = (g.node_count(), g.edge_count());
        let total = n + copy_of.len();
        if total >= EDGE as usize || edges >= (INVALID / 2) as usize || arc_edge.len() != m {
            return Err(Error::Invalid("copies: sizes"));
        }
        if copy_of.iter().any(|&v| v as usize >= n) {
            return Err(Error::Invalid("copies: no such vertex"));
        }
        let (moves, rest) = moved.as_chunks::<3>();
        if !rest.is_empty() || !moves.is_sorted_by(|a, b| a < b) {
            return Err(Error::Invalid("copies: arcs not in order"));
        }
        if moves
            .iter()
            .any(|&[d, u, v]| d as usize >= 2 * edges || u.max(v) as usize >= total)
        {
            return Err(BAD);
        }
        // Index every moved direction once in O(|moves|) so the two passes over
        // `g`'s arcs do O(1) slot lookups instead of billions of binary searches.
        let mut dir_slot = vec![INVALID; 2 * edges];
        let mut moved_first: Vec<u32> = Vec::new();
        let mut pos = 0usize;
        for chunk in moves.chunk_by(|a, b| a[0] == b[0]) {
            let gi = moved_first.len();
            if gi >= (EDGE as usize - 1) {
                return Err(Error::Invalid("copies: too many arcs"));
            }
            dir_slot[chunk[0][0] as usize] = MOVED_FLAG | gi as u32;
            moved_first.push(pos as u32);
            pos += chunk.len();
        }
        moved_first.push(pos as u32);
        let num_groups = moved_first.len() - 1;

        let vertex = |x: u32| match (x as usize).checked_sub(n) {
            None => x,
            Some(i) => copy_of[i],
        };
        let mut group_seen = vec![false; num_groups];
        let mut seen_groups = 0usize;
        let mut first_out = vec![0u32; total + 1];
        for u in 0..n as u32 {
            for a in g.out_edges(u) {
                let d = arc_edge[a];
                if d as usize >= 2 * edges {
                    return Err(Error::Invalid("arc_edge: no such edge"));
                }
                if !open(a) {
                    continue;
                }
                let slot = dir_slot[d as usize];
                if slot == INVALID {
                    first_out[u as usize + 1] += 1;
                    continue;
                }
                let gi = (slot & !MOVED_FLAG) as usize;
                if group_seen[gi] {
                    return Err(BAD);
                }
                group_seen[gi] = true;
                seen_groups += 1;
                let lo = moved_first[gi] as usize;
                let hi = moved_first[gi + 1] as usize;
                for &[_, x, y] in &moves[lo..hi] {
                    if vertex(x) != u || vertex(y) != g.head[a] {
                        return Err(BAD);
                    }
                    first_out[x as usize + 1] += 1;
                }
            }
        }
        drop(group_seen);
        // A moved direction that is not in the road graph, or is closed.
        if seen_groups != num_groups {
            return Err(BAD);
        }
        let mut s = 0u64;
        for x in first_out.iter_mut() {
            s += u64::from(*x);
            *x = s as u32;
        }
        if s >= u64::from(EDGE) {
            return Err(Error::Invalid("copies: too many arcs"));
        }
        let arcs = first_out[total] as usize;
        let (mut head, mut base_arc) = (vec![0u32; arcs], vec![0u32; arcs]);
        let mut next: Vec<u32> = first_out[..total].to_vec();
        let mut moved_arcs = vec![0u32; moves.len()];
        let mut moved_next: Vec<u32> = moved_first[..num_groups].to_vec();
        // Those of a vertex or a copy come in the order of the arcs of the
        // road graph.
        for u in 0..n as u32 {
            for a in g.out_edges(u).filter(|&a| open(a)) {
                let d = arc_edge[a] as usize;
                let slot = dir_slot[d];
                if slot == INVALID {
                    let i = next[u as usize] as usize;
                    next[u as usize] += 1;
                    head[i] = g.head[a];
                    base_arc[i] = a as u32;
                    dir_slot[d] = i as u32;
                } else if slot & MOVED_FLAG == 0 {
                    return Err(Error::Invalid("copies: duplicate arc for edge direction"));
                } else {
                    let gi = (slot & !MOVED_FLAG) as usize;
                    let lo = moved_first[gi] as usize;
                    let hi = moved_first[gi + 1] as usize;
                    for &[_, x, y] in &moves[lo..hi] {
                        let i = next[x as usize] as usize;
                        next[x as usize] += 1;
                        head[i] = y;
                        base_arc[i] = a as u32;
                        let mp = moved_next[gi] as usize;
                        moved_next[gi] += 1;
                        moved_arcs[mp] = i as u32;
                    }
                }
            }
        }
        drop((next, moved_next));
        Ok(Copies {
            copy_of,
            moved,
            graph: Graph {
                first_out: Cow::Owned(first_out),
                head: Cow::Owned(head),
                lon: Cow::Owned(Vec::new()),
                lat: Cow::Owned(Vec::new()),
                attrs: Vec::new(),
            },
            base_arc,
            dir_slot,
            moved_first,
            moved_arcs,
        })
    }

    /// The arcs along (`r = 0`) or against (1) the shape of edge `e`.
    #[inline]
    pub fn arcs(&self, e: u32, r: usize) -> &[u32] {
        let d = 2 * e as usize + r;
        let v = self.dir_slot[d];
        if v == INVALID {
            &[]
        } else if v & MOVED_FLAG == 0 {
            core::slice::from_ref(&self.dir_slot[d])
        } else {
            let gi = (v & !MOVED_FLAG) as usize;
            &self.moved_arcs[self.moved_first[gi] as usize..self.moved_first[gi + 1] as usize]
        }
    }

    /// If direction `(e, r)` has entries in `moved`, returns its `[d, tail, head]`
    /// slice in O(1); otherwise `None` (the direction is either closed or plain).
    #[inline]
    pub fn moved_ends(&self, e: u32, r: usize) -> Option<&[[u32; 3]]> {
        let d = 2 * e as usize + r;
        let v = self.dir_slot[d];
        if v == INVALID || v & MOVED_FLAG == 0 {
            None
        } else {
            let gi = (v & !MOVED_FLAG) as usize;
            let moves = self.moved.as_chunks::<3>().0;
            Some(&moves[self.moved_first[gi] as usize..self.moved_first[gi + 1] as usize])
        }
    }

    /// The vertex of the road graph of a vertex of [`Copies::graph`].
    #[inline]
    pub fn vertex(&self, x: u32) -> u32 {
        match (x as usize).checked_sub(self.graph.node_count() - self.copy_of.len()) {
            None => x,
            Some(i) => self.copy_of[i],
        }
    }

    /// Per arc of [`Copies::graph`], the weight of its arc of the road graph.
    pub fn weights(&self, w: &[u32]) -> Vec<u32> {
        self.base_arc.iter().map(|&a| w[a as usize]).collect()
    }
}
