//! CCH build side (native, uses `std` freely): nested-dissection order by
//! inertial flow, contraction into a [`cch::Cch`] topology, the Dijkstra
//! oracle, random test graphs and statistics; the routing runtime through its
//! export table ([`runtime`]), its oracles ([`oracle`]) and synthetic routing
//! packs ([`synth`]). The runtime half
//! (customisation, query, unpacking, file readers) lives in the `cch`
//! crate and is re-exported here.

pub mod cells;
pub mod contract;
pub mod cutter;
pub mod dijkstra;
pub mod fetchsim;
pub mod flow;
pub mod generate;
pub mod group;
pub mod oracle;
pub mod reduce;
pub mod order;
pub mod parallel;
pub mod rng;
pub mod runtime;
pub mod stats;
pub mod synth;
pub mod undirected;

pub use cch;
pub use contract::contract;
pub use order::{Cutter, NestedDissection, OrderConfig, nested_dissection};
pub use undirected::SymGraph;

use cch::{Cch, Graph};
use std::time::{Duration, Instant};

/// Wall-clock times of a build.
#[derive(Clone, Copy, Debug, Default)]
pub struct BuildTimes {
    /// Symmetrisation of the input graph.
    pub symmetrize: Duration,
    /// Nested-dissection order.
    pub order: Duration,
    /// Contraction.
    pub contract: Duration,
}

/// Orders and contracts `graph`: the whole metric-independent build.
pub fn build(graph: &Graph, cfg: &OrderConfig) -> (Cch<'static>, BuildTimes) {
    let t0 = Instant::now();
    let sym = SymGraph::from_graph(graph);
    let t1 = Instant::now();
    let nd = nested_dissection(&sym, &graph.lon, &graph.lat, cfg);
    let t2 = Instant::now();
    let cch = contract(graph, &sym, &nd);
    let t3 = Instant::now();
    (cch, BuildTimes { symmetrize: t1 - t0, order: t2 - t1, contract: t3 - t2 })
}
