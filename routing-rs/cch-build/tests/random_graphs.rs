//! CCH distances and unpacked paths against Dijkstra on random graphs.

mod common;

use cch_build::cch::{Graph, INF, Metric};
use cch_build::generate::{EdgeList, random_metric};
use cch_build::rng::Rng;
use cch_build::{OrderConfig, build};
use common::*;

fn cfg(leaf: usize) -> OrderConfig {
    OrderConfig {
        leaf_size: leaf,
        ..Default::default()
    }
}

/// Leaf sizes: 1 and 2 force inertial flow down to tiny parts, 32 is the
/// default, 64 the maximum of the bit-mask fallback.
const LEAVES: [usize; 4] = [1, 2, 32, 64];

fn metrics(rng: &mut Rng, m: usize) -> Vec<Vec<u32>> {
    vec![
        random_metric(rng, m, 100, 0.0, 0.0),
        random_metric(rng, m, 1000, 0.15, 0.05), // zero weights, absent directions
        random_metric(rng, m, 3, 0.3, 0.0),      // many ties
    ]
}

#[test]
fn empty_graph() {
    let g = EdgeList::default().into_graph();
    for leaf in LEAVES {
        let cch = check_graph(&g, &cfg(leaf), &[vec![]], &Pairs::All);
        assert_eq!(cch.node_count(), 0);
        assert!(cch.tree.is_empty());
    }
}

#[test]
fn single_node() {
    let mut g = EdgeList {
        n: 1,
        lon: vec![5],
        lat: vec![7],
        ..Default::default()
    };
    check_graph(&g.clone().into_graph(), &cfg(1), &[vec![]], &Pairs::All);
    g.edges.push((0, 0)); // self-loop
    let g = g.into_graph();
    check_graph(&g, &cfg(1), &[vec![0], vec![4], vec![INF]], &Pairs::All);
}

#[test]
fn two_nodes_one_way_and_parallel() {
    let g = EdgeList {
        n: 2,
        edges: vec![(0, 1), (0, 1), (1, 1)],
        lon: vec![0, 0],
        lat: vec![0, 0],
    }
    .into_graph();
    for leaf in [1, 32] {
        check_graph(
            &g,
            &cfg(leaf),
            &[
                vec![3, 2, 1],
                vec![2, 3, 0],
                vec![INF, 7, 0],
                vec![INF, INF, 0],
            ],
            &Pairs::All,
        );
    }
}

#[test]
fn small_grids_all_pairs() {
    for seed in 0..40u64 {
        let mut rng = Rng::new(seed);
        let (w, h) = (2 + rng.below_u32(7), 2 + rng.below_u32(7));
        let mut el = EdgeList::grid(&mut rng, w, h, 0.8, 0.3);
        el.add_noise(&mut rng, 3, 2);
        let g = el.into_graph();
        let ms = metrics(&mut rng, g.edge_count());
        check_graph(&g, &cfg(LEAVES[seed as usize % 4]), &ms, &Pairs::All);
    }
}

#[test]
fn geometric_all_pairs() {
    for seed in 0..30u64 {
        let mut rng = Rng::new(1000 + seed);
        let n = 5 + rng.below_u32(50);
        let mut el = EdgeList::geometric(&mut rng, n, 3, 0.25);
        el.add_noise(&mut rng, 4, 2);
        let g = el.into_graph();
        let ms = metrics(&mut rng, g.edge_count());
        check_graph(&g, &cfg(LEAVES[seed as usize % 4]), &ms, &Pairs::All);
    }
}

#[test]
fn dense_random_all_pairs() {
    // Non-planar, loops included: large separators and lots of fill.
    for seed in 0..20u64 {
        let mut rng = Rng::new(2000 + seed);
        let n = 3 + rng.below_u32(35);
        let m = rng.below(4 * n as u64 + 1) as usize;
        let g = EdgeList::random(&mut rng, n, m).into_graph();
        let ms = metrics(&mut rng, g.edge_count());
        check_graph(&g, &cfg(LEAVES[seed as usize % 4]), &ms, &Pairs::All);
    }
}

#[test]
fn degenerate_coordinates() {
    // All nodes at one point: projections tie everywhere, ids break ties.
    for seed in 0..10u64 {
        let mut rng = Rng::new(3000 + seed);
        let mut el = EdgeList::geometric(&mut rng, 40, 3, 0.2);
        el.lon.iter_mut().for_each(|x| *x = 42);
        el.lat.iter_mut().for_each(|x| *x = -7);
        let g = el.into_graph();
        let ms = metrics(&mut rng, g.edge_count());
        check_graph(&g, &cfg(1 + seed as usize % 3), &ms, &Pairs::All);
    }
}

#[test]
fn disconnected_components_and_isolated_nodes() {
    for seed in 0..10u64 {
        let mut rng = Rng::new(4000 + seed);
        let parts = vec![
            EdgeList::grid(&mut rng, 5, 4, 0.7, 0.3),
            EdgeList {
                n: 3,
                lon: vec![1, 2, 3],
                lat: vec![1, 2, 3],
                ..Default::default()
            }, // isolated nodes
            EdgeList::geometric(&mut rng, 25, 2, 0.3),
            EdgeList::random(&mut rng, 6, 8),
            EdgeList::grid(&mut rng, 1, 7, 1.0, 1.0), // one-way chain
        ];
        let g = EdgeList::union(parts).into_graph();
        let ms = metrics(&mut rng, g.edge_count());
        check_graph(&g, &cfg(LEAVES[seed as usize % 4]), &ms, &Pairs::All);
    }
}

#[test]
fn larger_graphs_random_pairs() {
    let mut rng = Rng::new(5000);
    let mut el = EdgeList::grid(&mut rng, 70, 50, 0.85, 0.2);
    el.add_noise(&mut rng, 50, 20);
    let g = el.into_graph();
    let ms = metrics(&mut rng, g.edge_count());
    check_graph(&g, &cfg(32), &ms, &Pairs::Random(400, 1));
    check_graph(&g, &cfg(4), &ms[..1], &Pairs::Random(200, 2));

    let mut el = EdgeList::geometric(&mut rng, 1500, 3, 0.2);
    el.add_noise(&mut rng, 30, 10);
    let g = el.into_graph();
    let ms = metrics(&mut rng, g.edge_count());
    check_graph(&g, &cfg(32), &ms, &Pairs::Random(400, 3));
}

#[test]
fn recustomisation_on_same_topology() {
    let mut rng = Rng::new(6000);
    let g: Graph = EdgeList::union(vec![
        EdgeList::grid(&mut rng, 12, 9, 0.85, 0.2),
        EdgeList::geometric(&mut rng, 40, 3, 0.2),
    ])
    .into_graph();
    let m = g.edge_count();
    let (cch, _) = build(&g, &cfg(4));
    let mut metric = Metric::new(&cch);
    let w1 = random_metric(&mut rng, m, 50, 0.1, 0.0);
    // w2: some weights raised, some directions removed, some lowered to 0.
    let w2: Vec<u32> = w1
        .iter()
        .map(|&x| match rng.below(4) {
            0 => x.saturating_mul(10),
            1 => INF,
            2 => 0,
            _ => x,
        })
        .collect();
    let w3 = vec![1; m]; // hop count
    for w in [&w1, &w2, &w3, &w1, &w2] {
        check_metric(&g, &cch, &mut metric, w, &Pairs::All);
    }
    // Customising with a wrong-length metric fails cleanly and leaves the
    // object reusable.
    assert!(metric.customize(&cch, &w1[..m - 1]).is_err());
    check_metric(&g, &cch, &mut metric, &w3, &Pairs::Random(200, 9));
}

#[test]
fn weights_near_overflow() {
    // Path sums saturate at INF; Dijkstra uses u64 and reports the same.
    let mut rng = Rng::new(7000);
    let g = EdgeList::grid(&mut rng, 6, 6, 1.0, 0.0).into_graph();
    let m = g.edge_count();
    let big: Vec<u32> = (0..m).map(|_| u32::MAX / 4 + rng.below_u32(1000)).collect();
    check_graph(&g, &cfg(2), &[big], &Pairs::All);
}

#[test]
fn deterministic_build() {
    let mut rng = Rng::new(8000);
    let g = EdgeList::geometric(&mut rng, 800, 3, 0.2).into_graph();
    let (a, _) = build(&g, &OrderConfig::default());
    let (b, _) = build(&g, &OrderConfig::default());
    assert_eq!(a.to_bytes(), b.to_bytes());
}

#[test]
fn parallel_customisation_equals_sequential() {
    for seed in 0..6u64 {
        let mut rng = Rng::new(9000 + seed);
        let mut el = EdgeList::geometric(&mut rng, 3000, 3, 0.2);
        el.add_noise(&mut rng, 30, 10);
        let g = el.into_graph();
        let (cch, _) = build(&g, &cfg(32));
        for w in metrics(&mut rng, g.edge_count()) {
            let mut a = Metric::new(&cch);
            let mut b = Metric::new(&cch);
            a.customize(&cch, &w).unwrap();
            cch_build::parallel::customize(&cch, &mut b, &w, 4).unwrap();
            assert_eq!(a.w, b.w, "seed {seed}: weights");
            assert_eq!(a.how, b.how, "seed {seed}: ways");
        }
    }
}
