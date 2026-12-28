//! Plain Dijkstra over the original directed graph: the oracle for CCH.
//!
//! Distances are accumulated in `u64` and reported in the CCH convention:
//! a weight of [`INF`] is an absent edge, and a distance that reaches
//! `u32::MAX` is reported as [`INF`] (unreachable).

use cch::{Graph, INF, INVALID};
use std::cmp::Reverse;
use std::collections::BinaryHeap;

/// Reusable Dijkstra state for one graph size.
pub struct Dijkstra {
    dist: Vec<u64>,
    pred: Vec<u32>,
    touched: Vec<u32>,
    heap: BinaryHeap<Reverse<(u64, u32)>>,
    /// Nodes settled by the last run.
    pub settled: usize,
}

const UNSEEN: u64 = u64::MAX;

impl Dijkstra {
    /// Allocates state for graphs of `n` nodes.
    pub fn new(n: usize) -> Self {
        Dijkstra {
            dist: vec![UNSEEN; n],
            pred: vec![INVALID; n],
            touched: Vec::new(),
            heap: BinaryHeap::new(),
            settled: 0,
        }
    }

    /// Runs from `s`, stopping when `target` is settled (if given). Returns
    /// the distance to `target` (or [`INF`] if no target).
    pub fn run(&mut self, g: &Graph, w: &[u32], s: u32, target: Option<u32>) -> u32 {
        for &u in &self.touched {
            self.dist[u as usize] = UNSEEN;
            self.pred[u as usize] = INVALID;
        }
        self.touched.clear();
        self.heap.clear();
        self.settled = 0;
        self.dist[s as usize] = 0;
        self.touched.push(s);
        self.heap.push(Reverse((0, s)));
        while let Some(Reverse((d, u))) = self.heap.pop() {
            if d > self.dist[u as usize] {
                continue;
            }
            self.settled += 1;
            if Some(u) == target {
                return self.distance(u);
            }
            for e in g.out_edges(u) {
                if w[e] == INF {
                    continue;
                }
                let v = g.head[e];
                let nd = d + w[e] as u64;
                let dv = &mut self.dist[v as usize];
                if nd < *dv {
                    if *dv == UNSEEN {
                        self.touched.push(v);
                    }
                    *dv = nd;
                    self.pred[v as usize] = e as u32;
                    self.heap.push(Reverse((nd, v)));
                }
            }
        }
        target.map_or(INF, |t| self.distance(t))
    }

    /// Runs from several sources at once, each with an initial distance
    /// (a virtual source joined to them), until every node of `targets` is
    /// settled. Then [`Dijkstra::raw`] gives the distances. The oracle of
    /// routes between mid-edge positions.
    pub fn run_multi(&mut self, g: &Graph, w: &[u32], sources: &[(u32, u64)], targets: &[u32]) {
        for &u in &self.touched {
            self.dist[u as usize] = UNSEEN;
            self.pred[u as usize] = INVALID;
        }
        self.touched.clear();
        self.heap.clear();
        self.settled = 0;
        for &(s, d) in sources {
            if d < self.dist[s as usize] {
                if self.dist[s as usize] == UNSEEN {
                    self.touched.push(s);
                }
                self.dist[s as usize] = d;
                self.heap.push(Reverse((d, s)));
            }
        }
        if targets.is_empty() {
            return;
        }
        let mut left: Vec<u32> = targets.to_vec();
        left.sort_unstable();
        left.dedup();
        while let Some(Reverse((d, u))) = self.heap.pop() {
            if d > self.dist[u as usize] {
                continue;
            }
            self.settled += 1;
            if let Ok(i) = left.binary_search(&u) {
                left.remove(i);
                if left.is_empty() {
                    return;
                }
            }
            for e in g.out_edges(u) {
                if w[e] == INF {
                    continue;
                }
                let v = g.head[e];
                let nd = d + w[e] as u64;
                let dv = &mut self.dist[v as usize];
                if nd < *dv {
                    if *dv == UNSEEN {
                        self.touched.push(v);
                    }
                    *dv = nd;
                    self.pred[v as usize] = e as u32;
                    self.heap.push(Reverse((nd, v)));
                }
            }
        }
    }

    /// Distance to `v` found by the last run, `None` if unreached.
    pub fn raw(&self, v: u32) -> Option<u64> {
        let d = self.dist[v as usize];
        if d == UNSEEN { None } else { Some(d) }
    }

    /// Distance to `v` found by the last run, in the CCH convention.
    pub fn distance(&self, v: u32) -> u32 {
        let d = self.dist[v as usize];
        if d >= INF as u64 { INF } else { d as u32 }
    }

    /// Edge ids of the shortest path from the last source to `t`.
    pub fn path(&self, g: &Graph, t: u32) -> Option<Vec<u32>> {
        if self.dist[t as usize] == UNSEEN {
            return None;
        }
        let tails = |e: u32| g.first_out.partition_point(|&o| o <= e) as u32 - 1;
        let mut edges = Vec::new();
        let mut v = t;
        while self.pred[v as usize] != INVALID {
            let e = self.pred[v as usize];
            edges.push(e);
            v = tails(e);
        }
        edges.reverse();
        Some(edges)
    }
}
