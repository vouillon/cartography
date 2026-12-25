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
    /// `2 e + r` → its arcs in `dir_arcs`; length 2 E + 1.
    dir_first: Vec<u32>,
    dir_arcs: Vec<u32>,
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
        if total >= INVALID as usize || edges >= (INVALID / 2) as usize || arc_edge.len() != m {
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
        let vertex = |x: u32| match (x as usize).checked_sub(n) {
            None => x,
            Some(i) => copy_of[i],
        };
        // The arc of the road graph of each group of moves.
        let mut arc_of = vec![INVALID; moves.len()];
        // Arcs of each vertex, then of each direction.
        let mut first_out = vec![0u32; total + 1];
        let mut dir_first = vec![0u32; 2 * edges + 1];
        let own = |d: u32| moves.partition_point(|x| x[0] < d);
        let moved_dir = |d: u32| moves.get(own(d)).is_some_and(|x| x[0] == d);
        for u in 0..n as u32 {
            for a in g.out_edges(u) {
                let d = arc_edge[a];
                if d as usize >= 2 * edges {
                    return Err(Error::Invalid("arc_edge: no such edge"));
                }
                if !open(a) {
                    continue;
                }
                let mut i = own(d);
                if !moves.get(i).is_some_and(|x| x[0] == d) {
                    first_out[u as usize + 1] += 1;
                    dir_first[d as usize + 1] += 1;
                    continue;
                }
                while let Some(&[_, x, y]) = moves.get(i).filter(|x| x[0] == d) {
                    if vertex(x) != u || vertex(y) != g.head[a] || arc_of[i] != INVALID {
                        return Err(BAD);
                    }
                    arc_of[i] = a as u32;
                    first_out[x as usize + 1] += 1;
                    dir_first[d as usize + 1] += 1;
                    i += 1;
                }
            }
        }
        // An arc that is not in the road graph, or is closed.
        if arc_of.contains(&INVALID) {
            return Err(BAD);
        }
        let sum = |a: &mut [u32]| {
            let mut s = 0u64;
            for x in a.iter_mut() {
                s += u64::from(*x);
                *x = s as u32;
            }
            s
        };
        if sum(&mut first_out) >= u64::from(INVALID) || sum(&mut dir_first) >= u64::from(INVALID) {
            return Err(Error::Invalid("copies: too many arcs"));
        }
        let arcs = first_out[total] as usize;
        let (mut head, mut base_arc) = (vec![0u32; arcs], vec![0u32; arcs]);
        let mut next: Vec<u32> = first_out[..total].to_vec();
        let mut put = |x: u32, y: u32, a: u32| {
            let i = next[x as usize] as usize;
            next[x as usize] += 1;
            head[i] = y;
            base_arc[i] = a;
        };
        // Those of a vertex or a copy come in the order of the arcs of the
        // road graph.
        for u in 0..n as u32 {
            for a in g.out_edges(u).filter(|&a| open(a)) {
                let d = arc_edge[a];
                if !moved_dir(d) {
                    put(u, g.head[a], a as u32);
                    continue;
                }
                for &[_, x, y] in moves[own(d)..].iter().take_while(|x| x[0] == d) {
                    put(x, y, a as u32);
                }
            }
        }
        drop(next);
        let mut next: Vec<u32> = dir_first[..2 * edges].to_vec();
        let mut dir_arcs = vec![0u32; arcs];
        for (i, &a) in base_arc.iter().enumerate() {
            let d = arc_edge[a as usize] as usize;
            dir_arcs[next[d] as usize] = i as u32;
            next[d] += 1;
        }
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
            dir_first,
            dir_arcs,
        })
    }

    /// The arcs along (`r = 0`) or against (1) the shape of edge `e`.
    #[inline]
    pub fn arcs(&self, e: u32, r: usize) -> &[u32] {
        let d = 2 * e as usize + r;
        &self.dir_arcs[self.dir_first[d] as usize..self.dir_first[d + 1] as usize]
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
