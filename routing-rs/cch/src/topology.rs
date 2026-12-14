//! Metric-independent CCH topology.
//!
//! Built once per graph and order by `cch-build`, then customised any number
//! of times ([`crate::Metric`]). Everything is indexed by *rank* (position in
//! the contraction order) except `rank` itself and the original-edge map.
//!
//! - **Upward graph.** The chordal completion of the undirected graph, each
//!   undirected arc stored once at its lower-ranked endpoint. The arcs of
//!   `x` are `up_first_out[x]..up_first_out[x + 1]`, with heads strictly
//!   above `x`, sorted ascending. Arc ids are these positions.
//! - **Downward index.** The transpose of the upward graph: for each `y`,
//!   the lower endpoints `z` (ascending) of arcs `(z, y)`, with the arc id.
//!   Customisation uses it to enumerate lower triangles without searching.
//! - **Elimination tree.** `parent[x]` is the lowest upward neighbour of `x`
//!   ([`crate::INVALID`] for roots). The upward neighbours of `x` are all
//!   ancestors of `x`, which is what makes the elimination-tree query work.
//! - **Original-edge map.** For original edge `e = (u, v)`, the arc joining
//!   `rank[u]` and `rank[v]` and whether `e` runs up (towards the higher
//!   rank) or down along it. Self-loops map to no arc. Parallel edges map
//!   to the same arc; which one wins is metric-dependent and decided at
//!   customisation.
//! - **Topology of a subgraph.** A topology may cover only part of the
//!   graph (the arcs open to a group of profiles, PLAN.md M8): its ranks
//!   are then given to the vertices of those arcs only (`order` is shorter
//!   than `rank`, absent vertices have rank [`INVALID`]), and the arcs left
//!   out map to no arc, like self-loops. Vertex and edge ids stay those of
//!   the whole graph.
//! - **Separator tree.** The nested dissection that produced the order
//!   ([`SeparatorTree`]), kept so that the CCH can later be cut into
//!   downloadable cells (PLAN.md M8).
//!
//! # File format
//!
//! A [`crate::flat`] container with magic `OSMCCH\0\0`, version 1. With
//! `n` ranks, `N` graph vertices (`N = n` unless a subgraph), `a` arcs, `m`
//! original edges and `k` separator tree nodes:
//!
//! | name             | type | count | content                                        |
//! | :--------------- | :--- | :---- | :--------------------------------------------- |
//! | `order`          | u32  | n     | rank → original node id                        |
//! | `rank`           | u32  | N     | original node id → rank, `0xFFFFFFFF` for a vertex outside the topology |
//! | `up_first_out`   | u32  | n + 1 | CSR offsets of the upward graph                |
//! | `up_head`        | u32  | a     | upper endpoint (rank) of each arc              |
//! | `parent`         | u32  | n     | elimination-tree parent, `0xFFFFFFFF` for roots |
//! | `down_first_out` | u32  | n + 1 | CSR offsets of the downward index              |
//! | `down_tail`      | u32  | a     | lower endpoint (rank) of the arc               |
//! | `down_arc`       | u32  | a     | arc id                                         |
//! | `edge_arc`       | u32  | m     | arc of each original edge, `0xFFFFFFFF` for self-loops and edges outside the topology |
//! | `edge_dir`       | u8   | m     | 0 = up, 1 = down, 2 = none (self-loop, or outside) |
//! | `sep_parent`     | u32  | k     | separator tree parent, `0xFFFFFFFF` for the root |
//! | `sep_begin`      | u32  | k     | first rank of the subtree                      |
//! | `sep_own_begin`  | u32  | k     | first rank owned by the tree node itself       |
//! | `sep_end`        | u32  | k     | one past the last rank of the subtree          |
//!
//! `parent` and `down_*` are derivable from the upward graph; they are
//! stored so that a reader can use the file in place, and checked on load.

use crate::flat::{Container, Writer};
use crate::{Error, INVALID, check_first_out};
use alloc::borrow::Cow;
use alloc::vec;
use alloc::vec::Vec;

/// File magic.
pub const MAGIC: &[u8; 8] = b"OSMCCH\0\0";
/// File format version.
pub const VERSION: u32 = 1;

/// Direction of an original edge along its arc.
pub const DIR_UP: u8 = 0;
/// The original edge runs from the higher to the lower rank.
pub const DIR_DOWN: u8 = 1;
/// Self-loop, or an edge outside the topology: not represented in the CCH.
pub const DIR_NONE: u8 = 2;

/// The nested-dissection tree, in rank space.
///
/// Tree nodes are numbered in pre-order: node 0 is the root and every node's
/// parent has a smaller number. Ranks were assigned in post-order, so each
/// tree node `i` covers the contiguous rank range `begin[i]..end[i]`:
///
/// - `begin[i]..own_begin[i]` is covered by its children, in child order,
///   each child's range following the previous one's;
/// - `own_begin[i]..end[i]` are the ranks owned by the node itself: its
///   separator for an inner node (empty when the node only splits a
///   disconnected part into components), the whole cell for a leaf.
///
/// Every graph node is owned by exactly one tree node. No original edge,
/// and no CCH arc, joins the subtrees of two siblings: every arc goes from a
/// node to one owned by the same tree node or an ancestor.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SeparatorTree<'a> {
    /// Parent tree node, [`INVALID`] for the root.
    pub parent: Cow<'a, [u32]>,
    /// First rank of the subtree.
    pub begin: Cow<'a, [u32]>,
    /// First rank owned by the node itself.
    pub own_begin: Cow<'a, [u32]>,
    /// One past the last rank of the subtree.
    pub end: Cow<'a, [u32]>,
}

impl SeparatorTree<'_> {
    /// Number of tree nodes.
    pub fn len(&self) -> usize {
        self.parent.len()
    }

    /// Whether the tree is empty (only for the empty graph).
    pub fn is_empty(&self) -> bool {
        self.parent.is_empty()
    }

    /// Checks the invariants documented on the type against `n` ranks.
    pub fn validate(&self, n: usize) -> Result<(), Error> {
        let k = self.parent.len();
        if self.begin.len() != k || self.own_begin.len() != k || self.end.len() != k {
            return Err(Error::BadSection("separator tree"));
        }
        if k == 0 {
            return if n == 0 {
                Ok(())
            } else {
                Err(Error::Invalid("empty separator tree"))
            };
        }
        if self.parent[0] != INVALID || self.begin[0] != 0 || self.end[0] as usize != n {
            return Err(Error::Invalid("separator tree root"));
        }
        // `next[i]`: where the next child of `i` must begin.
        let mut next: Vec<u32> = self.begin.to_vec();
        for i in 0..k {
            let (b, o, e) = (self.begin[i], self.own_begin[i], self.end[i]);
            if b > o || o > e || e as usize > n {
                return Err(Error::Invalid("separator tree range"));
            }
            if i > 0 {
                let p = self.parent[i] as usize;
                if p >= i || next[p] != b || e > self.own_begin[p] {
                    return Err(Error::Invalid("separator tree nesting"));
                }
                next[p] = e;
            }
        }
        if (0..k).any(|i| next[i] != self.own_begin[i]) {
            return Err(Error::Invalid("separator tree children do not cover"));
        }
        Ok(())
    }

    /// For every rank, the tree node that owns it.
    pub fn owner_of_ranks(&self, n: usize) -> Vec<u32> {
        let mut owner = vec![INVALID; n];
        for i in 0..self.len() {
            for r in self.own_begin[i]..self.end[i] {
                owner[r as usize] = i as u32;
            }
        }
        owner
    }

    /// Depth of every tree node (root = 0).
    pub fn depths(&self) -> Vec<u32> {
        let mut d = vec![0u32; self.len()];
        for i in 1..self.len() {
            d[i] = d[self.parent[i] as usize] + 1;
        }
        d
    }

    /// An owned copy.
    pub fn into_owned(self) -> SeparatorTree<'static> {
        SeparatorTree {
            parent: Cow::Owned(self.parent.into_owned()),
            begin: Cow::Owned(self.begin.into_owned()),
            own_begin: Cow::Owned(self.own_begin.into_owned()),
            end: Cow::Owned(self.end.into_owned()),
        }
    }
}

/// The CCH topology. See the module documentation for the meaning of each
/// array. Construct with `cch_build::contract` or [`Cch::from_bytes`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Cch<'a> {
    /// Rank → original node id.
    pub order: Cow<'a, [u32]>,
    /// Original node id → rank ([`INVALID`] outside a subgraph's topology).
    pub rank: Cow<'a, [u32]>,
    /// Upward CSR offsets, length n + 1.
    pub up_first_out: Cow<'a, [u32]>,
    /// Upward arc heads (ranks), length a.
    pub up_head: Cow<'a, [u32]>,
    /// Elimination-tree parent, length n.
    pub parent: Cow<'a, [u32]>,
    /// Downward CSR offsets, length n + 1.
    pub down_first_out: Cow<'a, [u32]>,
    /// Lower endpoint of each downward entry, length a.
    pub down_tail: Cow<'a, [u32]>,
    /// Arc id of each downward entry, length a.
    pub down_arc: Cow<'a, [u32]>,
    /// Arc of each original edge, length m.
    pub edge_arc: Cow<'a, [u32]>,
    /// Direction of each original edge along its arc ([`DIR_UP`], ...).
    pub edge_dir: Cow<'a, [u8]>,
    /// The separator tree.
    pub tree: SeparatorTree<'a>,
}

impl<'a> Cch<'a> {
    /// Number of nodes (ranks).
    pub fn node_count(&self) -> usize {
        self.order.len()
    }

    /// Number of vertices of the graph (`rank`'s length; more than the
    /// ranks for the topology of a subgraph).
    pub fn graph_node_count(&self) -> usize {
        self.rank.len()
    }

    /// Rank of graph vertex `u`, if it is in the topology.
    #[inline]
    pub fn rank_of(&self, u: u32) -> Option<u32> {
        self.rank.get(u as usize).copied().filter(|&r| r != INVALID)
    }

    /// Number of upward arcs.
    pub fn arc_count(&self) -> usize {
        self.up_head.len()
    }

    /// Number of edges of the original graph.
    pub fn edge_count(&self) -> usize {
        self.edge_arc.len()
    }

    /// Arc ids of the upward arcs of rank `x`.
    #[inline]
    pub fn up_arcs(&self, x: u32) -> core::ops::Range<usize> {
        self.up_first_out[x as usize] as usize..self.up_first_out[x as usize + 1] as usize
    }

    /// Downward entries of rank `y` (indices into `down_tail`/`down_arc`).
    #[inline]
    pub fn down_entries(&self, y: u32) -> core::ops::Range<usize> {
        self.down_first_out[y as usize] as usize..self.down_first_out[y as usize + 1] as usize
    }

    /// The arc between ranks `lo < hi`, if any (binary search).
    #[inline]
    pub fn find_arc(&self, lo: u32, hi: u32) -> Option<u32> {
        let r = self.up_arcs(lo);
        let start = r.start;
        self.up_head[r]
            .binary_search(&hi)
            .ok()
            .map(|i| (start + i) as u32)
    }

    /// Lower endpoint of an arc (binary search on the offsets).
    #[inline]
    pub fn arc_tail(&self, arc: u32) -> u32 {
        (self.up_first_out.partition_point(|&o| o <= arc) - 1) as u32
    }

    /// Number of triangles of the chordal graph, i.e. the work of one
    /// basic customisation: every pair of upward arcs of a node.
    pub fn triangle_count(&self) -> u64 {
        (0..self.node_count() as u32)
            .map(|x| {
                let d = self.up_arcs(x).len() as u64;
                d * d.saturating_sub(1) / 2
            })
            .sum()
    }

    /// Checks every structural invariant the customisation and the query
    /// rely on for termination and memory safety. Chordality (closed upper
    /// triangles) is checked by the customisation itself, which has to
    /// enumerate the triangles anyway.
    pub fn validate(&self) -> Result<(), Error> {
        let n = self.order.len();
        let a = self.up_head.len();
        let m = self.edge_arc.len();
        // Ranks and edge ids must fit 31 bits (`customize::How` tags edges with bit 31).
        if n >= (1 << 31) || a >= INVALID as usize || m >= (1 << 31) {
            return Err(Error::Invalid("too large for u32 ids"));
        }
        if self.rank.len() < n || self.rank.len() >= INVALID as usize || self.parent.len() != n {
            return Err(Error::BadSection("rank/parent"));
        }
        for (x, &u) in self.order.iter().enumerate() {
            if u as usize >= self.rank.len() || self.rank[u as usize] as usize != x {
                return Err(Error::Invalid(
                    "order and rank are not inverse permutations",
                ));
            }
        }
        if self.rank.iter().filter(|&&r| r != INVALID).count() != n {
            return Err(Error::Invalid(
                "order and rank are not inverse permutations",
            ));
        }
        check_first_out(&self.up_first_out, n, a, "up_first_out")?;
        for x in 0..n as u32 {
            let heads = &self.up_head[self.up_arcs(x)];
            if heads.first().is_some_and(|&h| h <= x)
                || heads.last().is_some_and(|&h| h as usize >= n)
            {
                return Err(Error::Invalid("upward head not above its tail"));
            }
            if heads.windows(2).any(|w| w[0] >= w[1]) {
                return Err(Error::Invalid("upward heads not strictly increasing"));
            }
            let p = heads.first().copied().unwrap_or(INVALID);
            if self.parent[x as usize] != p {
                return Err(Error::Invalid("parent is not the lowest upward neighbour"));
            }
        }
        check_first_out(&self.down_first_out, n, a, "down_first_out")?;
        if self.down_tail.len() != a || self.down_arc.len() != a {
            return Err(Error::BadSection("down_tail/down_arc"));
        }
        for y in 0..n as u32 {
            let mut prev = None;
            for k in self.down_entries(y) {
                let (z, arc) = (self.down_tail[k], self.down_arc[k]);
                if z >= y || prev.is_some_and(|p| p >= z) {
                    return Err(Error::Invalid(
                        "downward tails not strictly increasing below head",
                    ));
                }
                prev = Some(z);
                if arc as usize >= a
                    || !self.up_arcs(z).contains(&(arc as usize))
                    || self.up_head[arc as usize] != y
                {
                    return Err(Error::Invalid("downward entry does not match its arc"));
                }
            }
        }
        if self.edge_dir.len() != m {
            return Err(Error::BadSection("edge_dir"));
        }
        for (&arc, &d) in self.edge_arc.iter().zip(self.edge_dir.iter()) {
            let ok = match d {
                DIR_UP | DIR_DOWN => (arc as usize) < a,
                DIR_NONE => arc == INVALID,
                _ => false,
            };
            if !ok {
                return Err(Error::Invalid("edge_arc/edge_dir"));
            }
        }
        self.tree.validate(n)
    }

    /// Reads a CCH file, borrowing arrays from `bytes` where possible.
    pub fn from_bytes(bytes: &'a [u8]) -> Result<Self, Error> {
        let c = Container::parse(bytes, MAGIC, VERSION)?;
        let order = c.u32s("order", None)?;
        let n = order.len();
        let up_head = c.u32s("up_head", None)?;
        let a = up_head.len();
        let edge_arc = c.u32s("edge_arc", None)?;
        let m = edge_arc.len();
        let cch = Cch {
            rank: c.u32s("rank", None)?,
            up_first_out: c.u32s("up_first_out", Some(n + 1))?,
            parent: c.u32s("parent", Some(n))?,
            down_first_out: c.u32s("down_first_out", Some(n + 1))?,
            down_tail: c.u32s("down_tail", Some(a))?,
            down_arc: c.u32s("down_arc", Some(a))?,
            edge_dir: Cow::Borrowed(c.u8s("edge_dir", Some(m))?),
            tree: SeparatorTree {
                parent: c.u32s("sep_parent", None)?,
                begin: c.u32s("sep_begin", None)?,
                own_begin: c.u32s("sep_own_begin", None)?,
                end: c.u32s("sep_end", None)?,
            },
            order,
            up_head,
            edge_arc,
        };
        cch.validate()?;
        Ok(cch)
    }

    /// Serialises the topology.
    pub fn to_bytes(&self) -> Vec<u8> {
        let mut w = Writer::new(MAGIC, VERSION);
        w.u32s("order", &self.order)
            .u32s("rank", &self.rank)
            .u32s("up_first_out", &self.up_first_out)
            .u32s("up_head", &self.up_head)
            .u32s("parent", &self.parent)
            .u32s("down_first_out", &self.down_first_out)
            .u32s("down_tail", &self.down_tail)
            .u32s("down_arc", &self.down_arc)
            .u32s("edge_arc", &self.edge_arc)
            .u8s("edge_dir", &self.edge_dir)
            .u32s("sep_parent", &self.tree.parent)
            .u32s("sep_begin", &self.tree.begin)
            .u32s("sep_own_begin", &self.tree.own_begin)
            .u32s("sep_end", &self.tree.end);
        w.finish()
    }

    /// An owned copy, independent of the file bytes.
    pub fn into_owned(self) -> Cch<'static> {
        let o = |c: Cow<'a, [u32]>| Cow::Owned(c.into_owned());
        Cch {
            order: o(self.order),
            rank: o(self.rank),
            up_first_out: o(self.up_first_out),
            up_head: o(self.up_head),
            parent: o(self.parent),
            down_first_out: o(self.down_first_out),
            down_tail: o(self.down_tail),
            down_arc: o(self.down_arc),
            edge_arc: o(self.edge_arc),
            edge_dir: Cow::Owned(self.edge_dir.into_owned()),
            tree: self.tree.into_owned(),
        }
    }

    /// Elimination-tree depth of every rank (roots have depth 0), computed
    /// top-down since parents have higher ranks.
    pub fn etree_depths(&self) -> Vec<u32> {
        let n = self.node_count();
        let mut d = vec![0u32; n];
        for x in (0..n).rev() {
            let p = self.parent[x];
            if p != INVALID {
                d[x] = d[p as usize] + 1;
            }
        }
        d
    }
}
