//! Basic customisation: from a metric on the original edges to weights on
//! the CCH arcs that respect every lower triangle.
//!
//! For an arc `(x, y)` with `x < y` (ranks), `up` is the weight of going
//! `x → y` and `down` the weight of going `y → x`. A lower triangle of
//! `(x, y)` is a node `z < x` with arcs `(z, x)` and `(z, y)`; it offers
//!
//! ```text
//! up(x, y)   ≤ down(z, x) + up(z, y)     x → z → y
//! down(x, y) ≤ down(z, y) + up(z, x)     y → z → x
//! ```
//!
//! Nodes are processed in ascending rank. When `x` is processed, the arcs
//! of every `z < x` are final, so relaxing the arcs `(x, ·)` over all lower
//! triangles makes them final too. The lower triangles of all arcs of `x`
//! are found without any search: for each downward entry `(z, x)` (arc id
//! `a`), the arcs `(z, y)` with `y > x` are exactly the arcs of `z` after
//! `a`, and the arc `(x, y)` is looked up in a per-node scratch array filled
//! with the arcs of `x`. Cost: O(arcs + triangles) per customisation.
//!
//! For unpacking, each arc and direction also records how its weight was
//! obtained: the winning original edge, or the middle node of the winning
//! triangle. Ties keep the first candidate (lowest edge id, then lowest `z`),
//! so results are deterministic.

use crate::topology::{Cch, DIR_DOWN, DIR_UP};
use crate::{Error, INF, INVALID};
use alloc::vec;
use alloc::vec::Vec;

/// Customised weights for one metric over one topology.
///
/// Allocated once per topology ([`Metric::new`]) and refilled by every
/// [`Metric::customize`]; nothing is allocated during customisation.
/// Memory: 24 bytes per arc plus 4 per node.
#[derive(Clone, Debug)]
pub struct Metric {
    /// Weight `x → y` of each arc `(x, y)`, `x < y`.
    pub up: Vec<u32>,
    /// Weight `y → x` of each arc.
    pub down: Vec<u32>,
    /// Original edge realising `up` when `up_mid` is [`INVALID`].
    pub up_edge: Vec<u32>,
    /// Original edge realising `down` when `down_mid` is [`INVALID`].
    pub down_edge: Vec<u32>,
    /// Middle node (rank) of the triangle realising `up`, or [`INVALID`].
    pub up_mid: Vec<u32>,
    /// Middle node (rank) of the triangle realising `down`, or [`INVALID`].
    pub down_mid: Vec<u32>,
    /// Scratch: arc id of `(x, y)` indexed by `y`, all [`INVALID`] between uses.
    node_arc: Vec<u32>,
}

impl Metric {
    /// Allocates the arrays for `cch`. The weights are all [`INF`] until
    /// [`Metric::customize`] runs.
    pub fn new(cch: &Cch) -> Self {
        let a = cch.arc_count();
        Metric {
            up: vec![INF; a],
            down: vec![INF; a],
            up_edge: vec![INVALID; a],
            down_edge: vec![INVALID; a],
            up_mid: vec![INVALID; a],
            down_mid: vec![INVALID; a],
            node_arc: vec![INVALID; cch.node_count()],
        }
    }

    /// Customises for `weights`, one per original edge ([`INF`] = absent).
    ///
    /// Fails if the sizes do not match `cch` or if an upper triangle is not
    /// closed (the topology is not a chordal completion: a corrupt file).
    /// On failure the weights are unspecified but the object stays usable.
    pub fn customize(&mut self, cch: &Cch, weights: &[u32]) -> Result<(), Error> {
        let a = cch.arc_count();
        if weights.len() != cch.edge_count() {
            return Err(Error::Invalid("metric length differs from edge count"));
        }
        if self.up.len() != a || self.node_arc.len() != cch.node_count() {
            return Err(Error::Invalid("metric allocated for another topology"));
        }
        self.up.fill(INF);
        self.down.fill(INF);
        self.up_edge.fill(INVALID);
        self.down_edge.fill(INVALID);
        self.up_mid.fill(INVALID);
        self.down_mid.fill(INVALID);

        // Respect the metric: the best original edge per arc and direction.
        for (e, (&arc, &dir)) in cch.edge_arc.iter().zip(cch.edge_dir.iter()).enumerate() {
            let w = weights[e];
            let arc = arc as usize;
            match dir {
                DIR_UP if w < self.up[arc] => {
                    self.up[arc] = w;
                    self.up_edge[arc] = e as u32;
                }
                DIR_DOWN if w < self.down[arc] => {
                    self.down[arc] = w;
                    self.down_edge[arc] = e as u32;
                }
                _ => {}
            }
        }

        // Relax lower triangles, bottom-up.
        let (up, down, up_mid, down_mid, node_arc) =
            (&mut self.up, &mut self.down, &mut self.up_mid, &mut self.down_mid, &mut self.node_arc);
        let mut result = Ok(());
        'nodes: for x in 0..cch.node_count() as u32 {
            for arc in cch.up_arcs(x) {
                node_arc[cch.up_head[arc] as usize] = arc as u32;
            }
            for k in cch.down_entries(x) {
                let z = cch.down_tail[k];
                let zx = cch.down_arc[k] as usize;
                let z_end = cch.up_first_out[z as usize + 1] as usize;
                // Arcs of z are final (z < x) and not written below.
                let (up_zx, down_zx) = (up[zx], down[zx]);
                for zy in zx + 1..z_end {
                    let xy = node_arc[cch.up_head[zy] as usize];
                    if xy == INVALID {
                        result = Err(Error::Invalid("upper triangle not closed: not a chordal completion"));
                        break 'nodes;
                    }
                    let xy = xy as usize;
                    let w = down_zx.saturating_add(up[zy]);
                    if w < up[xy] {
                        up[xy] = w;
                        up_mid[xy] = z;
                    }
                    let w = down[zy].saturating_add(up_zx);
                    if w < down[xy] {
                        down[xy] = w;
                        down_mid[xy] = z;
                    }
                }
            }
            for arc in cch.up_arcs(x) {
                node_arc[cch.up_head[arc] as usize] = INVALID;
            }
        }
        if result.is_err() {
            node_arc.fill(INVALID);
        }
        result
    }
}
