//! Alternative routes: other ways between the ends of a route, by way of one
//! vertex.
//!
//! Every path between two places passes a vertex which is an ancestor, in the
//! elimination tree, of an exit of the first and of an entry of the second.
//! Each such vertex `v` within the allowed cost gives a candidate: the
//! shortest path to `v`, then the shortest one from it. The search space of a
//! route does not give them: its distances are those of paths going up
//! only, and it stops at the cost of the route. [`Net::labels`] goes up without this
//! stop, then down again along the same vertices: as every upward neighbour of
//! an ancestor is an ancestor, this gives the exact distances. It reads nothing
//! more than the route did.
//!
//! The candidates are taken from the most promising to the least
//! ([`Limits::tries`] at most are unpacked) and kept if
//!
//! - they cost at most [`Limits::stretch`] more than the route;
//! - they share at most [`Limits::shared`] of its cost with the route, and with each
//!   alternative already kept;
//! - what is not shared with the route costs at most [`Limits::detour`] more than the
//!   part of the route it replaces;
//! - they make no detour (the T-test of Abraham, Delling, Goldberg and
//!   Werneck, "Alternative routes in road networks"): from the last vertex at
//!   least `T` before `v`, or the start, to the first at least `T` after, or the
//!   end, the path is a shortest one. As both halves are shortest paths, so is then
//!   every stretch of the path that costs at most `T`, [`Limits::local`] of
//!   the cost of the route.
//!
//! With `local >= stretch`, no path that passes twice at a vertex goes through:
//! the loop costs at most `stretch`, so it lies within the stretch tested.
//!
//! The first three are first checked with what the labels tell to be
//! shared, which unpacks nothing. How often alternatives are found, and what the limits
//! change: `bench/m10-france.md`, "Alternative routes".
//!
//! The same code runs over both routers ([`Net`]), which number the vertices
//! alike: they find the same alternatives.

use crate::route::RouteError;
use crate::{INF, INVALID};
use alloc::vec::Vec;

/// The most alternatives that are looked for.
pub const MAX: usize = 2;

/// What makes a good alternative (see the module): shares of the cost of the route.
#[derive(Clone, Copy, Debug)]
pub struct Limits {
    /// Cost above that of the route.
    pub stretch: f64,
    /// Shared with the route, or another alternative.
    pub shared: f64,
    /// Cost of the part not shared above that of the part it replaces.
    pub detour: f64,
    /// The length `T` of the test for detours.
    pub local: f64,
    /// Candidates unpacked.
    pub tries: usize,
}

/// The limits used.
pub const LIMITS: Limits = Limits {
    stretch: 0.25,
    shared: 0.7,
    detour: 0.5,
    local: 0.25,
    tries: 16,
};

/// What became of the candidates (for the tests and the tools).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Stats {
    /// Vertices within the allowed cost.
    pub vertices: u32,
    /// Left out by the labels alone: too much shared.
    pub alike: u32,
    /// Left out by the labels alone: a detour too long for what it replaces.
    pub long: u32,
    /// The same path as another candidate.
    pub again: u32,
    /// Unpacked.
    pub tried: u32,
    /// Unpacked, then too much shared.
    pub shared: u32,
    /// Unpacked, then a detour too long for what it replaces.
    pub detour: u32,
    /// Unpacked, then with a detour near the vertex.
    pub local: u32,
}

/// An arc of a search space: the part that holds it (cells only), its number,
/// and whether the path goes up it.
#[derive(Clone, Copy, Debug, Default)]
pub struct Arc {
    /// Part (0 in a monolithic pack).
    pub part: u32,
    /// Arc.
    pub arc: u32,
    /// From its lower end to its higher one.
    pub up: bool,
}

/// The distance of an ancestor to or from an end of the route.
#[derive(Clone, Copy, Debug)]
pub struct Label<V> {
    /// Its rank: the labels are in this order.
    pub rank: u32,
    /// The vertex.
    pub v: V,
    /// The distance, [`INF`] if past the limit.
    pub dist: u32,
    /// The next vertex towards the end of the route (index of its label);
    /// [`INVALID`] at the end.
    pub next: u32,
    /// The arc between both; at the end, `arc` is its [`Source::way`].
    pub arc: Arc,
}

/// A vertex where a route can leave the edge of its origin, or reach that of its
/// destination.
#[derive(Clone, Copy, Debug)]
pub struct Source<V> {
    /// The vertex.
    pub v: V,
    /// Cost from or to the end of the route.
    pub cost: u32,
    /// Which end of the edge: 0 its target for the origin and its source for the
    /// destination, 1 the other one.
    pub way: u32,
}

/// What the search needs of a router.
pub(crate) trait Net {
    /// A vertex of the graph of the metric.
    type V: Copy + PartialEq;
    /// An edge of an unpacked path.
    type E: Copy;
    /// [`RouteError`], or a need for data.
    type Error: From<RouteError>;

    /// The distances from the origin (`end` 0) or to the destination (1) of
    /// their ancestors, by rank; exact up to `limit`.
    fn labels(
        &mut self,
        end: usize,
        sources: &[Source<Self::V>],
        limit: u32,
        out: &mut Vec<Label<Self::V>>,
    ) -> Result<(), Self::Error>;
    /// Unpacks arcs that follow one another into `out`; returns how many edges the
    /// first `middle` arcs make.
    fn expand(
        &mut self,
        arcs: &[Arc],
        middle: usize,
        out: &mut Vec<Self::E>,
    ) -> Result<usize, Self::Error>;
    /// Appends any unloaded chunks/pages needed to unpack `arcs` into the
    /// router's pending need list without clearing existing needs (used to
    /// batch lazy-fetch rounds across upcoming alternative candidates).
    fn prefetch_expand(&mut self, _arcs: &[Arc]) {}
    /// The road an edge of a path is, whatever its direction, and its cost.
    fn road(&self, e: Self::E) -> (u32, u32);
    /// The vertex where an edge of a path arrives.
    fn head(&self, e: Self::E) -> Self::V;
    /// The least cost from one of some places to one of others.
    fn distance(
        &mut self,
        from: &[Source<Self::V>],
        to: &[Source<Self::V>],
    ) -> Result<u32, Self::Error>;
}

/// The path of a route between its first and its last edge.
pub(crate) struct Path<E> {
    /// Cost of the whole route.
    pub cost: u32,
    /// By which end of the first edge it leaves and by which end of the last one it arrives:
    /// [`Source::way`].
    pub ways: [u32; 2],
    /// Its edges.
    pub edges: Vec<E>,
}

/// The search, with its buffers.
pub(crate) struct Search<V, E> {
    /// The exits of the origin and the entries of the destination.
    pub sources: [Vec<Source<V>>; 2],
    labels: [Vec<Label<V>>; 2],
    /// Per label, the kept routes (bit 0: the route) whose path to it is its own.
    marks: [Vec<u8>; 2],
    candidates: Vec<Candidate>,
    /// Those tried: cost and shared parts at both ends.
    done: Vec<(u32, [u32; 2])>,
    arcs: Vec<Arc>,
    edges: Vec<E>,
    /// The roads of the kept routes, ascending.
    roads: [Vec<u32>; MAX + 1],
    /// The route, set by the router before the search, then the alternatives; what is
    /// past `count` only keeps its buffer.
    pub kept: [Path<E>; MAX + 1],
    /// How many alternatives were found.
    pub count: usize,
    /// Costs of the parts shared with the route.
    pub shared: Vec<u32>,
    /// About the last search.
    pub stats: Stats,
    /// Resume cursor inside `candidates` when `try_one` pauses on `Need`.
    next_candidate: usize,
    /// Number of lazy-fetch waves triggered during this search (for adaptive batching).
    fetch_waves: u32,
    most_shared: u32,
    local: u32,
}

impl<E> Default for Path<E> {
    fn default() -> Self {
        Path {
            cost: 0,
            ways: [0; 2],
            edges: Vec::new(),
        }
    }
}

#[derive(Clone, Copy)]
struct Candidate {
    score: u64,
    cost: u32,
    /// Its labels.
    at: [u32; 2],
}

impl<V, E> Default for Search<V, E> {
    fn default() -> Self {
        Search {
            sources: Default::default(),
            labels: Default::default(),
            marks: Default::default(),
            candidates: Vec::new(),
            done: Vec::new(),
            arcs: Vec::new(),
            edges: Vec::new(),
            roads: Default::default(),
            kept: Default::default(),
            count: 0,
            shared: Vec::new(),
            stats: Stats::default(),
            next_candidate: 0,
            fetch_waves: 0,
            most_shared: 0,
            local: 0,
        }
    }
}

/// The index of the label of rank `x`, which is there.
pub(crate) fn at_rank<V>(labels: &[Label<V>], x: u32) -> usize {
    labels.partition_point(|l| l.rank < x)
}

/// Puts in their places the labels from the `known`th on, the others being in order. They
/// are few: the two ends of an edge have nearly the same ancestors.
pub(crate) fn merge<V>(labels: &mut [Label<V>], known: usize) {
    for i in known.max(1)..labels.len() {
        let at = at_rank(&labels[..i], labels[i].rank);
        labels[at..=i].rotate_right(1);
    }
}

/// Marks the path from label `i` to the end of the route.
fn mark<V>(labels: &[Label<V>], marks: &mut [u8], mut i: u32, bit: usize) {
    while i != INVALID {
        marks[i as usize] |= 1 << bit;
        i = labels[i as usize].next;
    }
}

/// The distance of the first vertex marked on the path from label `i` to the end of
/// the route: the shared part. 0 if there is none.
fn joined<V>(labels: &[Label<V>], marks: &[u8], mut i: u32, bit: usize) -> u32 {
    while i != INVALID {
        if marks[i as usize] & (1 << bit) != 0 {
            return labels[i as usize].dist;
        }
        i = labels[i as usize].next;
    }
    0
}

impl<V: Copy + PartialEq, E: Copy> Search<V, E> {
    /// Forgets the alternatives found.
    pub fn clear(&mut self) {
        self.count = 0;
        self.shared.clear();
        self.stats = Stats::default();
        self.next_candidate = 0;
        self.fetch_waves = 0;
        self.most_shared = 0;
        self.local = 0;
    }

    /// The alternatives found.
    pub fn found(&self) -> &[Path<E>] {
        &self.kept[1..=self.count]
    }

    /// Finds at most `max` alternatives to the route `kept[0]`, from the sources given.
    pub fn run<N: Net<V = V, E = E>>(
        &mut self,
        net: &mut N,
        max: usize,
        limits: &Limits,
    ) -> Result<(), N::Error> {
        self.prepare(net, max, limits)?;
        self.resume(net, max, limits)
    }

    /// Runs the label sweeps and builds the sorted candidate list for [`Search::resume`].
    pub fn prepare<N: Net<V = V, E = E>>(
        &mut self,
        net: &mut N,
        max: usize,
        limits: &Limits,
    ) -> Result<(), N::Error> {
        self.clear();
        let max = max.min(MAX);
        if max == 0 {
            self.candidates.clear();
            return Ok(());
        }
        let best = self.kept[0].cost;
        let share = |x: f64| (f64::from(best) * x) as u32;
        let limit = best.saturating_add(share(limits.stretch)).min(INF - 1);
        let (most_shared, local) = (share(limits.shared), share(limits.local).max(1));
        self.most_shared = most_shared;
        self.local = local;
        let long = |cost: u32, shared: u32, other: u32| {
            let rest = |c: u32| f64::from(c.saturating_sub(shared));
            rest(cost) > rest(other) * (1.0 + limits.detour)
        };
        for end in 0..2 {
            let labels = &mut self.labels[end];
            labels.clear();
            net.labels(end, &self.sources[end], limit, labels)?;
            self.marks[end].clear();
            self.marks[end].resize(labels.len(), 0);
        }
        // The vertices of both, and the first of least cost.
        self.candidates.clear();
        let (mut i, mut j) = (0, 0);
        let mut first = (INF, [0; 2]);
        while let (Some(a), Some(b)) = (self.labels[0].get(i), self.labels[1].get(j)) {
            if a.rank == b.rank {
                let cost = a.dist.saturating_add(b.dist);
                if cost <= limit {
                    let at = [i as u32, j as u32];
                    if cost < first.0 {
                        first = (cost, at);
                    }
                    self.candidates.push(Candidate { score: 0, cost, at });
                }
            }
            (i, j) = (
                i + usize::from(a.rank <= b.rank),
                j + usize::from(b.rank <= a.rank),
            );
        }
        self.stats.vertices = self.candidates.len() as u32;
        if self.candidates.is_empty() {
            return Ok(());
        }
        for end in 0..2 {
            mark(&self.labels[end], &mut self.marks[end], first.1[end], 0);
        }
        self.keep_roads(net, 0);
        // What the labels tell to be too close to the route goes at once.
        let (labels, marks, stats) = (&self.labels, &self.marks, &mut self.stats);
        self.candidates.retain_mut(|c| {
            let [a, b] = [0, 1].map(|e| joined(&labels[e], &marks[e], c.at[e], 0));
            let shared = a.saturating_add(b);
            c.score = 2 * u64::from(c.cost) + u64::from(shared);
            if shared > most_shared {
                stats.alike += 1;
            } else if long(c.cost, shared, best) {
                stats.long += 1;
            } else {
                return true;
            }
            false
        });
        // Those of one path have the same score: by rank then.
        self.candidates.sort_unstable_by_key(|c| (c.score, c.at[0]));
        self.done.clear();
        self.next_candidate = 0;
        Ok(())
    }

    /// Resumes candidate unpacking/testing from `next_candidate` (used across
    /// lazy-fetch rounds without repeating label sweeps or earlier candidates).
    pub fn resume<N: Net<V = V, E = E>>(
        &mut self,
        net: &mut N,
        max: usize,
        limits: &Limits,
    ) -> Result<(), N::Error> {
        let max = max.min(MAX);
        if max == 0 || self.candidates.is_empty() {
            return Ok(());
        }
        let most_shared = self.most_shared;
        let local = self.local;
        let long = |cost: u32, shared: u32, other: u32| {
            let rest = |c: u32| f64::from(c.saturating_sub(shared));
            rest(cost) > rest(other) * (1.0 + limits.detour)
        };
        while self.next_candidate < self.candidates.len() {
            if self.count == max || self.stats.tried as usize == limits.tries {
                break;
            }
            let c = self.candidates[self.next_candidate];
            // Against the alternatives found since.
            let near = (1..=self.count).any(|bit| {
                let of = |e: usize| joined(&self.labels[e], &self.marks[e], c.at[e], bit);
                let shared = of(0).saturating_add(of(1));
                shared > most_shared
            });
            if near {
                self.stats.alike += 1;
                self.next_candidate += 1;
                continue;
            }
            let ends = [0, 1].map(|e| joined(&self.labels[e], &self.marks[e], c.at[e], 0));
            if self.done.contains(&(c.cost, ends)) {
                self.stats.again += 1;
                self.next_candidate += 1;
                continue;
            }
            if let Err(err) = self.try_one(net, c, most_shared, local, &long) {
                // Before returning `Need` for a network round-trip, opportunistically
                // append missing chunks/pages of the next few distinct candidates
                // (growing batch size 1 -> 3 -> 6 across waves) so multi-round
                // searches coalesce into 2-3 waves instead of 7-10.
                let extra_budget = match self.fetch_waves {
                    0 => usize::from(max > self.count + 1),
                    1 => 3,
                    _ => 6,
                };
                let rem_tries = limits
                    .tries
                    .saturating_sub(self.stats.tried as usize + 1)
                    .min(extra_budget);
                self.fetch_waves = self.fetch_waves.saturating_add(1);
                if rem_tries > 0 {
                    let mut peeked = 0usize;
                    let mut prev_cost = c.cost;
                    let mut prev_ends = ends;
                    let mut idx = self.next_candidate + 1;
                    while idx < self.candidates.len() && peeked < rem_tries {
                        let cand = self.candidates[idx];
                        idx += 1;
                        let near = (1..=self.count).any(|bit| {
                            let of =
                                |e: usize| joined(&self.labels[e], &self.marks[e], cand.at[e], bit);
                            of(0).saturating_add(of(1)) > most_shared
                        });
                        if near {
                            continue;
                        }
                        let c_ends =
                            [0, 1].map(|e| joined(&self.labels[e], &self.marks[e], cand.at[e], 0));
                        if (cand.cost, c_ends) == (prev_cost, prev_ends)
                            || self.done.contains(&(cand.cost, c_ends))
                        {
                            continue;
                        }
                        prev_cost = cand.cost;
                        prev_ends = c_ends;
                        self.arcs.clear();
                        for end in 0..2 {
                            let labels = &self.labels[end];
                            let mut l = labels[cand.at[end] as usize];
                            while l.next != INVALID {
                                self.arcs.push(l.arc);
                                l = labels[l.next as usize];
                            }
                            if end == 0 {
                                self.arcs.reverse();
                            }
                        }
                        net.prefetch_expand(&self.arcs);
                        peeked += 1;
                    }
                }
                return Err(err);
            }
            self.done.push((c.cost, ends));
            self.stats.tried += 1;
            self.next_candidate += 1;
        }
        Ok(())
    }

    /// Unpacks a candidate, and keeps it if it is a good one.
    fn try_one<N: Net<V = V, E = E>>(
        &mut self,
        net: &mut N,
        c: Candidate,
        most_shared: u32,
        local: u32,
        long: &impl Fn(u32, u32, u32) -> bool,
    ) -> Result<(), N::Error> {
        // From the origin to the vertex, then on.
        self.arcs.clear();
        let mut middle = 0;
        let ends = [0, 1].map(|end| {
            let labels = &self.labels[end];
            let mut l = labels[c.at[end] as usize];
            while l.next != INVALID {
                self.arcs.push(l.arc);
                l = labels[l.next as usize];
            }
            if end == 0 {
                self.arcs.reverse();
                middle = self.arcs.len();
            }
            Source {
                v: l.v,
                cost: l.dist,
                way: l.arc.arc,
            }
        });
        self.edges.clear();
        let middle = net.expand(&self.arcs, middle, &mut self.edges)?;
        // What it shares with the routes kept.
        let mut with_main = 0;
        for bit in 0..=self.count {
            let other = &self.kept[bit];
            let roads = &self.roads[bit];
            let at_ends = (0..2).filter(|&e| other.ways[e] == ends[e].way);
            let along = self.edges.iter().map(|&e| net.road(e));
            let along = along.filter(|r| roads.binary_search(&r.0).is_ok());
            let shared = at_ends.map(|e| u64::from(ends[e].cost)).sum::<u64>()
                + along.map(|r| u64::from(r.1)).sum::<u64>();
            if shared > u64::from(most_shared) {
                self.stats.shared += 1;
                return Ok(());
            }
            if bit == 0 {
                with_main = shared as u32;
                if long(c.cost, with_main, other.cost) {
                    self.stats.detour += 1;
                    return Ok(());
                }
            }
        }
        // The stretch around the vertex, and what it costs.
        let mut around = 0u32;
        let mut first = middle;
        while first > 0 && around < local {
            first -= 1;
            around = around.saturating_add(net.road(self.edges[first]).1);
        }
        let from = if around >= local {
            let v = match first {
                0 => ends[0].v,
                i => net.head(self.edges[i - 1]),
            };
            &[Source { v, cost: 0, way: 0 }][..]
        } else {
            around = around.saturating_add(ends[0].cost);
            &self.sources[0]
        };
        let (mut after, mut last) = (0u32, middle);
        while last < self.edges.len() && after < local {
            after = after.saturating_add(net.road(self.edges[last]).1);
            last += 1;
        }
        let to = if after >= local {
            let v = net.head(self.edges[last - 1]);
            &[Source { v, cost: 0, way: 0 }][..]
        } else {
            after = after.saturating_add(ends[1].cost);
            &self.sources[1]
        };
        if net.distance(from, to)? < around.saturating_add(after) {
            self.stats.local += 1;
            return Ok(());
        }
        self.count += 1;
        let kept = &mut self.kept[self.count];
        (kept.cost, kept.ways) = (c.cost, ends.map(|e| e.way));
        kept.edges.clone_from(&self.edges);
        self.shared.push(with_main);
        let bit = self.count;
        for (end, marks) in self.marks.iter_mut().enumerate() {
            mark(&self.labels[end], marks, c.at[end], bit);
        }
        self.keep_roads(net, bit);
        Ok(())
    }

    fn keep_roads<N: Net<V = V, E = E>>(&mut self, net: &N, bit: usize) {
        let edges = &self.kept[bit].edges;
        let roads = &mut self.roads[bit];
        roads.clear();
        roads.extend(edges.iter().map(|&e| net.road(e).0));
        roads.sort_unstable();
    }
}
