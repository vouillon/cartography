//! Shared checks: CCH against Dijkstra, path validity, tree invariants.
#![allow(dead_code, clippy::too_many_arguments)]

use cch_build::cch::{Cch, Graph, INF, INVALID, Metric, Query};
use cch_build::dijkstra::Dijkstra;
use cch_build::rng::Rng;
use cch_build::{OrderConfig, build};

/// Which pairs to check.
pub enum Pairs {
    All,
    Random(usize, u64),
}

/// Checks that an unpacked path is a path of `g` from `s` to `t` whose
/// weight under `w` is `dist`.
pub fn check_path(
    g: &Graph,
    tails: &[u32],
    w: &[u32],
    s: u32,
    t: u32,
    dist: u32,
    edges: &[u32],
    nodes: &[u32],
) {
    assert_eq!(nodes.len(), edges.len() + 1, "node/edge count {s}->{t}");
    assert_eq!(nodes[0], s, "path start {s}->{t}");
    assert_eq!(*nodes.last().unwrap(), t, "path end {s}->{t}");
    let mut total: u64 = 0;
    for (i, &e) in edges.iter().enumerate() {
        assert!((e as usize) < g.edge_count());
        assert_eq!(
            tails[e as usize], nodes[i],
            "edge {e} tail in path {s}->{t}"
        );
        assert_eq!(
            g.head[e as usize],
            nodes[i + 1],
            "edge {e} head in path {s}->{t}"
        );
        assert_ne!(w[e as usize], INF, "path uses an absent edge");
        total += w[e as usize] as u64;
    }
    assert_eq!(
        total, dist as u64,
        "path weight differs from distance {s}->{t}"
    );
}

/// Every CCH arc goes from a node to one owned by the same separator tree
/// node or an ancestor; hence no arc (and no original edge) joins two
/// sibling subtrees. The elimination-tree parent satisfies it too.
pub fn check_tree_invariants(cch: &Cch) {
    let n = cch.node_count();
    cch.tree.validate(n).unwrap();
    let owner = cch.tree.owner_of_ranks(n);
    assert!(
        owner.iter().all(|&o| o != INVALID),
        "every rank has an owner"
    );
    let is_ancestor_or_self = |anc: u32, mut x: u32| {
        while x != INVALID {
            if x == anc {
                return true;
            }
            x = cch.tree.parent[x as usize];
        }
        false
    };
    for x in 0..n as u32 {
        for a in cch.up_arcs(x) {
            let y = cch.up_head[a];
            assert!(
                is_ancestor_or_self(owner[y as usize], owner[x as usize]),
                "arc {x}->{y} crosses sibling cells"
            );
        }
    }
}

/// Customises `cch` with `w` and compares every requested pair with
/// Dijkstra, including unpacked paths. Returns the number of reachable
/// pairs checked.
pub fn check_metric(g: &Graph, cch: &Cch, metric: &mut Metric, w: &[u32], pairs: &Pairs) -> usize {
    metric.customize(cch, w).unwrap();
    let n = g.node_count() as u32;
    let tails = g.tails();
    let mut dij = Dijkstra::new(n as usize);
    let mut q = Query::new(cch);
    let (mut edges, mut nodes) = (Vec::new(), Vec::new());
    let mut reachable = 0;
    let mut check = |s: u32, t: u32, expected: u32, q: &mut Query| {
        let d = q.distance(cch, metric, s, t);
        assert_eq!(d, expected, "distance {s}->{t}");
        if d != INF {
            reachable += 1;
            q.path(cch, metric, &mut edges, &mut nodes).unwrap();
            check_path(g, &tails, w, s, t, d, &edges, &nodes);
        } else {
            assert!(q.path(cch, metric, &mut edges, &mut nodes).is_err());
        }
    };
    match pairs {
        Pairs::All => {
            for s in 0..n {
                dij.run(g, w, s, None);
                for t in 0..n {
                    check(s, t, dij.distance(t), &mut q);
                }
            }
        }
        Pairs::Random(k, seed) => {
            if n == 0 {
                return 0;
            }
            let mut rng = Rng::new(*seed);
            for _ in 0..*k {
                let (s, t) = (rng.below_u32(n), rng.below_u32(n));
                let expected = dij.run(g, w, s, Some(t));
                check(s, t, expected, &mut q);
            }
        }
    }
    reachable
}

/// Builds the CCH of `g`, checks its invariants and round trip, then checks
/// every metric. Returns the CCH.
pub fn check_graph(
    g: &Graph,
    cfg: &OrderConfig,
    metrics: &[Vec<u32>],
    pairs: &Pairs,
) -> Cch<'static> {
    let (cch, _) = build(g, cfg);
    cch.validate().unwrap();
    check_tree_invariants(&cch);
    let bytes = cch.to_bytes();
    let back = Cch::from_bytes(&bytes).unwrap();
    assert_eq!(back, cch);
    let mut metric = Metric::new(&cch);
    for w in metrics {
        check_metric(g, &cch, &mut metric, w, pairs);
    }
    cch
}
