//! File round trips, zero-copy loading, and malformed input.

mod common;

use cch_build::cch::flat::{Container, Writer};
use cch_build::cch::{Cch, Error, Graph, Metric, Query};
use cch_build::generate::{EdgeList, random_metric};
use cch_build::rng::Rng;
use cch_build::{OrderConfig, build};
use std::borrow::Cow;

fn sample() -> (Graph<'static>, Cch<'static>) {
    let mut rng = Rng::new(42);
    let mut el = EdgeList::union(vec![
        EdgeList::grid(&mut rng, 6, 5, 0.85, 0.3),
        EdgeList::geometric(&mut rng, 12, 2, 0.3),
    ]);
    el.add_noise(&mut rng, 3, 2);
    let mut g = el.into_graph();
    let m = g.edge_count();
    g.set_attr("length_dm", random_metric(&mut rng, m, 1000, 0.0, 0.0))
        .unwrap();
    g.set_attr("time_ds", random_metric(&mut rng, m, 100, 0.1, 0.1))
        .unwrap();
    let (cch, _) = build(
        &g,
        &OrderConfig {
            leaf_size: 4,
            ..Default::default()
        },
    );
    (g, cch)
}

/// Copies `bytes` into an 8-aligned buffer at byte offset `shift`.
fn placed(bytes: &[u8], shift: usize) -> (Vec<u64>, usize) {
    let mut words = vec![0u64; (bytes.len() + shift).div_ceil(8) + 1];
    let buf: &mut [u8] = bytemuck_bytes(&mut words);
    buf[shift..shift + bytes.len()].copy_from_slice(bytes);
    (words, shift)
}

fn bytemuck_bytes(w: &mut [u64]) -> &mut [u8] {
    // SAFETY: u8 has alignment 1 and no invalid values; the length covers
    // exactly the words' memory, borrowed mutably for the same lifetime.
    unsafe { std::slice::from_raw_parts_mut(w.as_mut_ptr() as *mut u8, w.len() * 8) }
}

fn view(words: &[u64], shift: usize, len: usize) -> &[u8] {
    // SAFETY: as above, shared.
    let all = unsafe { std::slice::from_raw_parts(words.as_ptr() as *const u8, words.len() * 8) };
    &all[shift..shift + len]
}

#[test]
fn graph_round_trip_zero_copy_and_unaligned() {
    let (g, _) = sample();
    let bytes = g.to_bytes();
    // Aligned: arrays are borrowed from the buffer.
    let (words, _) = placed(&bytes, 0);
    let back = Graph::from_bytes(view(&words, 0, bytes.len())).unwrap();
    assert_eq!(back, g);
    assert!(matches!(back.head, Cow::Borrowed(_)) && matches!(back.lon, Cow::Borrowed(_)));
    assert!(
        back.attrs
            .iter()
            .all(|(_, a)| matches!(a, Cow::Borrowed(_)))
    );
    assert_eq!(back.attr("time_ds"), g.attr("time_ds"));
    // Misaligned by one byte: arrays are copied, contents identical.
    let (words, s) = placed(&bytes, 1);
    let back = Graph::from_bytes(view(&words, s, bytes.len())).unwrap();
    assert_eq!(back, g);
    assert!(matches!(back.head, Cow::Owned(_)));
    // Re-serialisation is byte-identical.
    assert_eq!(back.to_bytes(), bytes);
}

#[test]
fn cch_round_trip_zero_copy_and_unaligned() {
    let (g, cch) = sample();
    let bytes = cch.to_bytes();
    for shift in [0, 1, 2, 3, 4] {
        let (words, s) = placed(&bytes, shift);
        let back = Cch::from_bytes(view(&words, s, bytes.len())).unwrap();
        assert_eq!(back, cch);
        assert_eq!(matches!(back.up_head, Cow::Borrowed(_)), shift % 4 == 0);
        // The loaded topology works.
        let mut metric = Metric::new(&back);
        common::check_metric(
            &g,
            &back,
            &mut metric,
            g.attr("time_ds").unwrap(),
            &common::Pairs::All,
        );
    }
    assert_eq!(Cch::from_bytes(&bytes).unwrap().to_bytes(), bytes);
}

#[test]
fn cch_streamed_write_is_to_bytes() {
    // `cch build` streams the topology (flatio::write_cch): the same bytes.
    let (_, cch) = sample();
    let mut out = Vec::new();
    let len = cch_build::flatio::write_cch(&mut out, &cch).unwrap();
    assert_eq!(len, out.len());
    assert_eq!(out, cch.to_bytes());
    // A group topology too (made by expanding a subgraph's).
    let g = sample().0;
    let names: Vec<&str> = g.attrs.iter().map(|(n, _)| n.as_str()).take(1).collect();
    let (sub, _) = cch_build::group::build_group(&g, &names, &OrderConfig::default()).unwrap();
    let mut out = Vec::new();
    cch_build::flatio::write_cch(&mut out, &sub).unwrap();
    assert_eq!(out, sub.to_bytes());
}

#[test]
fn empty_files_round_trip() {
    let g = EdgeList::default().into_graph();
    let b = g.to_bytes();
    assert_eq!(Graph::from_bytes(&b).unwrap(), g);
    let (cch, _) = build(&g, &OrderConfig::default());
    let b = cch.to_bytes();
    assert_eq!(Cch::from_bytes(&b).unwrap(), cch);
}

#[test]
fn truncation_is_an_error() {
    let (g, cch) = sample();
    for bytes in [g.to_bytes(), cch.to_bytes()] {
        for len in 0..bytes.len() {
            let r1 = Graph::from_bytes(&bytes[..len]).map(|_| ());
            let r2 = Cch::from_bytes(&bytes[..len]).map(|_| ());
            assert!(
                r1.is_err() && r2.is_err(),
                "prefix of length {len} accepted"
            );
        }
        // Trailing garbage is rejected too.
        let mut longer = bytes.clone();
        longer.push(0);
        assert!(Graph::from_bytes(&longer).is_err() && Cch::from_bytes(&longer).is_err());
    }
}

#[test]
fn wrong_magic_version_and_sections() {
    let (g, cch) = sample();
    let gb = g.to_bytes();
    assert_eq!(Cch::from_bytes(&gb), Err(Error::BadMagic));
    let mut v = gb.clone();
    v[8] = 9;
    assert_eq!(Graph::from_bytes(&v), Err(Error::BadVersion(9)));
    // Missing section.
    let mut w = Writer::new(b"OSMGRAPH", 1);
    w.u32s("first_out", &[0, 0])
        .u32s("head", &[])
        .i32s("lon", &[0]);
    assert_eq!(
        Graph::from_bytes(&w.finish()),
        Err(Error::MissingSection("lat"))
    );
    // Wrong type.
    let mut w = Writer::new(b"OSMGRAPH", 1);
    w.u32s("first_out", &[0, 0])
        .u32s("head", &[])
        .u32s("lon", &[0])
        .i32s("lat", &[0]);
    assert_eq!(
        Graph::from_bytes(&w.finish()),
        Err(Error::BadSection("lon"))
    );
    // Head out of range.
    let mut w = Writer::new(b"OSMGRAPH", 1);
    w.u32s("first_out", &[0, 1])
        .u32s("head", &[1])
        .i32s("lon", &[0])
        .i32s("lat", &[0]);
    assert!(Graph::from_bytes(&w.finish()).is_err());
    // Non-monotone offsets.
    let mut w = Writer::new(b"OSMGRAPH", 1);
    w.u32s("first_out", &[0, 2, 1])
        .u32s("head", &[0])
        .i32s("lon", &[0, 0])
        .i32s("lat", &[0, 0]);
    assert!(Graph::from_bytes(&w.finish()).is_err());
    // Unknown sections are ignored.
    let mut w = Writer::new(b"OSMGRAPH", 1);
    w.u32s("first_out", &[0, 0])
        .u32s("head", &[])
        .i32s("lon", &[0])
        .i32s("lat", &[0])
        .u8s("future", &[1, 2, 3]);
    assert!(Graph::from_bytes(&w.finish()).is_ok());
    // A CCH whose order is not a permutation.
    let mut bad = cch.clone();
    let mut order = bad.order.to_vec();
    order[0] = order[1];
    bad.order = Cow::Owned(order);
    assert!(Cch::from_bytes(&bad.to_bytes()).is_err());
    // A cyclic or non-increasing elimination tree is rejected.
    let mut bad = cch.clone();
    let mut parent = bad.parent.to_vec();
    if let Some(x) = parent.iter().position(|&p| p != u32::MAX) {
        parent[x] = x as u32;
    }
    bad.parent = Cow::Owned(parent);
    assert!(Cch::from_bytes(&bad.to_bytes()).is_err());
}

#[test]
fn non_chordal_topology_fails_customisation() {
    // Remove one arc that closes a triangle: structurally valid, not chordal.
    let (g, cch) = sample();
    // Pick a triangle edge (lo, hi) that is not lo's first arc, so that the
    // elimination tree is unchanged and only chordality breaks.
    let (lo, hi) = (0..cch.node_count() as u32)
        .flat_map(|x| {
            let h = &cch.up_head[cch.up_arcs(x)];
            (0..h.len()).flat_map(move |i| (i + 1..h.len()).map(move |j| (h[i], h[j])))
        })
        .find(|&(lo, hi)| cch.parent[lo as usize] != hi)
        .expect("some suitable triangle");
    let victim = cch.find_arc(lo, hi).unwrap() as usize;
    // Rebuild the arrays without `victim`, remapping arc ids.
    let remap = |a: u32| if (a as usize) > victim { a - 1 } else { a };
    let mut up_first_out = cch.up_first_out.to_vec();
    for o in up_first_out.iter_mut().skip(lo as usize + 1) {
        *o -= 1;
    }
    let mut up_head = cch.up_head.to_vec();
    up_head.remove(victim);
    let mut down_first_out = cch.down_first_out.to_vec();
    for o in down_first_out.iter_mut().skip(hi as usize + 1) {
        *o -= 1;
    }
    let k = cch
        .down_arc
        .iter()
        .position(|&a| a as usize == victim)
        .unwrap();
    let mut down_tail = cch.down_tail.to_vec();
    down_tail.remove(k);
    let mut down_arc: Vec<u32> = cch.down_arc.to_vec();
    down_arc.remove(k);
    let down_arc = down_arc.into_iter().map(remap).collect();
    // Original edges on the removed arc are dropped (self-loop marker).
    let mut edge_arc = cch.edge_arc.to_vec();
    let mut edge_dir = cch.edge_dir.to_vec();
    for (a, d) in edge_arc.iter_mut().zip(edge_dir.iter_mut()) {
        if *a as usize == victim {
            *a = u32::MAX;
            *d = 2;
        } else if *a != u32::MAX {
            *a = remap(*a);
        }
    }
    let bad = Cch {
        up_first_out: Cow::Owned(up_first_out),
        up_head: Cow::Owned(up_head),
        down_first_out: Cow::Owned(down_first_out),
        down_tail: Cow::Owned(down_tail),
        down_arc: Cow::Owned(down_arc),
        edge_arc: Cow::Owned(edge_arc),
        edge_dir: Cow::Owned(edge_dir),
        ..cch.clone()
    };
    let bytes = bad.to_bytes();
    // Structurally valid, so it loads; the customisation must refuse it.
    let loaded = Cch::from_bytes(&bytes).expect("structurally valid");
    let mut m = Metric::new(&loaded);
    assert!(m.customize(&loaded, g.attr("length_dm").unwrap()).is_err());
}

/// Random corruption never panics: either loading fails, or the loaded data
/// can be customised (or refused) and queried without panicking.
#[test]
fn random_corruption_never_panics() {
    let (g, cch) = sample();
    let w = g.attr("length_dm").unwrap().to_vec();
    let gb = g.to_bytes();
    let cb = cch.to_bytes();
    let mut rng = Rng::new(7);
    let (mut loaded_g, mut loaded_c) = (0, 0);
    for round in 0..4000 {
        let mut b = if round % 2 == 0 {
            gb.clone()
        } else {
            cb.clone()
        };
        let flips = 1 + rng.below(3) as usize;
        for _ in 0..flips {
            let i = rng.below(b.len() as u64) as usize;
            // Mostly small perturbations of words (keeps many files loadable),
            // sometimes random bytes.
            if rng.chance(0.5) {
                let j = i & !3;
                if j + 4 <= b.len() {
                    let v = u32::from_le_bytes(b[j..j + 4].try_into().unwrap());
                    let nv = v ^ (1 << rng.below(32));
                    b[j..j + 4].copy_from_slice(&nv.to_le_bytes());
                }
            } else {
                b[i] = rng.next_u64() as u8;
            }
        }
        if let Ok(g2) = Graph::from_bytes(&b) {
            loaded_g += 1;
            let _ = cch_build::SymGraph::from_graph(&g2);
        }
        if let Ok(c2) = Cch::from_bytes(&b) {
            loaded_c += 1;
            let mut m = Metric::new(&c2);
            let w2 = if w.len() == c2.edge_count() {
                w.clone()
            } else {
                vec![1; c2.edge_count()]
            };
            if m.customize(&c2, &w2).is_ok() {
                let mut q = Query::new(&c2);
                let n = c2.node_count() as u32;
                let (mut e, mut v) = (Vec::new(), Vec::new());
                for _ in 0..20 {
                    let (s, t) = (rng.below_u32(n + 1), rng.below_u32(n + 1));
                    q.distance(&c2, &m, s, t);
                    let _ = q.path(&c2, &m, &mut e, &mut v);
                }
            }
        }
    }
    eprintln!(
        "corruption: {loaded_g} graph and {loaded_c} cch files still loaded (others rejected)"
    );
    // Sanity: the container parser rejects a bad table entry offset.
    let mut b = gb.clone();
    b[32 + 32] = 1; // first section offset no longer 64-aligned
    assert!(Container::parse(&b, b"OSMGRAPH", 1).is_err());
}

#[test]
fn safety_and_accuracy_regressions() {
    use cch_build::SymGraph;
    use cch_build::cch::copies::Copies;
    use cch_build::cch::pack::Pack;
    use cch_build::cch::snap::nearest_brute;
    use cch_build::cutter::{FlowCutter, LocalGraph};
    use cch_build::dijkstra::Dijkstra;
    use cch_build::partition::{GroupPartition, tree_of_sizes};
    use cch_build::reuse::{self, Limits};
    use cch_build::turns::{self, Restriction};

    // 1. Copies::new rejects duplicate unmoved arc_edge entries instead of panicking.
    let (g, _) = Graph::from_edges(2, &[(0, 1), (0, 1)], vec![0, 10], vec![0, 0]).unwrap();
    assert!(
        Copies::new(
            &g,
            &[0, 0],
            1,
            |_| true,
            Cow::Borrowed(&[]),
            Cow::Borrowed(&[])
        )
        .is_err()
    );

    // 2. Pack::from_bytes rejects empty profiles + length metric without panicking.
    let mut w = Writer::new(b"OSMROUTE", 5);
    w.u32s("first_out", &[0, 0])
        .u32s("head", &[])
        .i32s("lon", &[0])
        .i32s("lat", &[0])
        .u32s("length_dm", &[])
        .u8s("profiles", &[])
        .u32s("groups", &[0])
        .u32s("arc_edge", &[])
        .u64s("shape_first", &[0])
        .i32s("shape_xy", &[])
        .u64s("snap_seg", &[])
        .u32s("snap_edge", &[])
        .u32s("snap_mask", &[]);
    assert!(Pack::from_bytes(&w.finish()).is_err());

    // 3. turns::copies rejects out-of-range restriction edge IDs (u32::MAX) immediately without OOM.
    let (g2, _) = Graph::from_edges(2, &[(0, 1)], vec![0, 10], vec![0, 0]).unwrap();
    let bad_r = Restriction {
        only: false,
        edges: vec![u32::MAX, 0],
    };
    assert!(turns::copies(&g2, &[0], &[10], &[bad_r], 100, 1).is_err());

    // 4. reuse::reuse refuses an unrelated 1-vertex graph instead of accepting kept=0 < 1/2=0.
    let (g1, _) = Graph::from_edges(1, &[], vec![0], vec![0]).unwrap();
    let sg1 = SymGraph::from_graph(&g1);
    let prev = GroupPartition {
        nodes: vec![999_999],
        tree: tree_of_sizes(vec![u32::MAX], &[1]),
        base: vec![1],
        ..Default::default()
    };
    assert!(
        reuse::reuse(
            &sg1,
            &[1],
            &[0],
            &[0],
            &prev,
            &OrderConfig::default(),
            &Limits::default(),
        )
        .is_err()
    );

    // 5. Rng::below(n) handles n > u32::MAX + 1 without u64 overflow.
    let mut rng = Rng::new(123);
    let big = u64::from(u32::MAX) + 100;
    for _ in 0..64 {
        assert!(rng.below(big) < big);
    }

    // 6. Dijkstra::run_multi returns immediately when targets is empty.
    let mut dij = Dijkstra::new(g2.node_count());
    dij.run_multi(&g2, &[10], &[(0, 0)], &[]);
    assert_eq!(dij.settled, 0);

    // 7. FlowCutter::min_node_cut handles duplicate terminals cleanly across repeated runs.
    let lg = LocalGraph {
        first_out: &[0, 1, 3, 5, 6],
        head: &[1, 0, 2, 1, 3, 2],
    };
    let mut fc = FlowCutter::new(&lg);
    let c1 = fc.min_node_cut(&[0, 0], &[3, 3], 0, 0).expect("cut 1");
    let c2 = fc.min_node_cut(&[0, 0], &[3, 3], 0, 0).expect("cut 2");
    assert_eq!(c1.sep.len(), 1);
    assert_eq!(c2.sep.len(), 1);

    // 8. nearest_brute with metric >= 32 returns None without shift overflow.
    let mut rng = Rng::new(7);
    let s = cch_build::synth::pack(&mut rng, 20, 100.0, false);
    let pack = Pack::from_bytes(&s.bytes).unwrap();
    assert!(nearest_brute(&pack, 32, 0.0, 0.0, f64::INFINITY).is_none());

    // 9. turns::copies handles repeating-prefix KMP fallback and loop reentry
    //    (sequence[0] == sequence[last]) accurately against turn_oracle.
    {
        // Two-way path 0-1-2-3-4 plus a triangle loop 0-1-2-0.
        // Edges: e0=(0,1), e1=(1,2), e2=(2,0), e3=(2,3).
        // Arcs (bidir): 2*e for forward, 2*e+1 for reverse.
        let edges = [
            (0, 1),
            (1, 0), // e0: 0, 1
            (1, 2),
            (2, 1), // e1: 2, 3
            (2, 0),
            (0, 2), // e2: 4, 5
            (2, 3),
            (3, 2), // e3: 6, 7
        ];
        let (gt, ids) =
            Graph::from_edges(4, &edges, vec![0, 10, 20, 30], vec![0, 0, 10, 10]).unwrap();
        let mut arc_edge = vec![0u32; edges.len()];
        for (i, &id) in ids.iter().enumerate() {
            arc_edge[id as usize] = i as u32;
        }
        let w = vec![10u32; edges.len()];
        // Loop restriction: e0 -> e1 -> e2 -> e0 (starts and ends on e0), plus
        // repeating-prefix restriction: e0 -> e1 -> e2 -> e0 -> e1 -> e3 (KMP fallback).
        let rs = vec![
            Restriction {
                only: false,
                edges: vec![0, 2, 4, 0],
            },
            Restriction {
                only: false,
                edges: vec![0, 2, 4, 0, 2, 6],
            },
        ];
        let turned = turns::copies(&gt, &arc_edge, &w, &rs, 100, 1).expect("copies");
        let copies = Copies::new(
            &gt,
            &arc_edge,
            4,
            |_| true,
            Cow::Borrowed(&turned.copy_of),
            Cow::Borrowed(&turned.moved),
        )
        .expect("Copies::new");
        // Verify shortest path 0->2->3 (cost 20) and 1->2->3 (cost 20) remain intact.
        let cw: Vec<u32> = copies.base_arc.iter().map(|&a| w[a as usize]).collect();
        let mut dij = Dijkstra::new(copies.graph.node_count());
        dij.run_multi(&copies.graph, &cw, &[(0, 0)], &[3]);
        assert_eq!(dij.distance(3), 20);
        dij.run_multi(&copies.graph, &cw, &[(1, 0)], &[3]);
        assert_eq!(dij.distance(3), 20);
    }
}
