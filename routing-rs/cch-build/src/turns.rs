//! Turn restrictions: the copies of vertices that make a topology obey them
//! ([`cch::copies`]).
//!
//! A restriction is a sequence of directed edges `a, b.., c` that share their
//! vertices: `a, c` around a node, or with the ways `b..` between. With
//! `only`, the vehicle that follows `a, b..` must take `c`: every other exit
//! there is forbidden, but for those that another `only` after the same edges
//! allows ("only right" and "only straight on").
//!
//! # Evading U-turns
//!
//! Forbidding a turn is not enough: a car would drive past the junction, turn
//! round in the road and come back to make the allowed turn (a fifth of the
//! routes of Luxembourg went through a restricted turn, half of which only
//! changed into such a detour). A real car turns round where it can, at a dead
//! end, or not at all. To forbid every other U-turn would need a copy of
//! every vertex per road, so only those that evade a restriction are
//! forbidden: from the first edge of each forbidden sequence, the shortest
//! path that ends with its last edge is searched, and as long as it makes a
//! U-turn that is not at a dead end, that U-turn is forbidden and the search
//! done again. The search gives up at [`EVASION_LIMIT`].
//!
//! # Copies
//!
//! The forbidden sequences, U-turns included, make an automaton: a state is
//! the longest end of the path that begins one of them. Each state is a copy
//! of the vertex where it ends, with the arcs that complete no forbidden
//! sequence; states with the same arcs to the same states are one. A state
//! without an arc may turn back, unless a restriction says no. A vertex that
//! nothing reaches any more gives its number to one of its copies, unless it
//! has an arc that no copy has (from a start in the middle of a way that a
//! restriction goes through, nothing was forbidden yet).
//!
//! The result does not depend on the number of threads, and that of a junction
//! only on the roads and restrictions around.

use cch::copies::Copies;
use cch::{Graph, INF};
use std::borrow::Cow;

/// Bit 31 is reserved for `How` edge tags in CCH customization.
const EDGE: u32 = 1u32 << 31;
use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet, BinaryHeap, HashMap, HashSet};
use std::hash::{BuildHasher, Hasher};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

/// Fast non-cryptographic multiplicative hasher for integer / tuple keys in
/// inner Dijkstra and automaton loops (3-5x faster than SipHash).
#[derive(Clone, Default)]
struct FxBuildHasher;

#[derive(Default)]
struct FxHasher(u64);

impl Hasher for FxHasher {
    #[inline]
    fn finish(&self) -> u64 {
        self.0
    }
    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.0 = (self.0.rotate_left(5) ^ u64::from(b)).wrapping_mul(0x517c_c1b7_2722_0a95);
        }
    }
    #[inline]
    fn write_u32(&mut self, i: u32) {
        self.0 = (self.0.rotate_left(5) ^ u64::from(i)).wrapping_mul(0x517c_c1b7_2722_0a95);
    }
    #[inline]
    fn write_u64(&mut self, i: u64) {
        self.0 = (self.0.rotate_left(5) ^ i).wrapping_mul(0x517c_c1b7_2722_0a95);
    }
    #[inline]
    fn write_usize(&mut self, i: usize) {
        self.write_u64(i as u64);
    }
}

impl BuildHasher for FxBuildHasher {
    type Hasher = FxHasher;
    #[inline]
    fn build_hasher(&self) -> FxHasher {
        FxHasher(0)
    }
}

type FxHashMap<K, V> = HashMap<K, V, FxBuildHasher>;
type FxHashSet<K> = HashSet<K, FxBuildHasher>;

#[inline]
fn bit_get(bits: &[u64], i: usize) -> bool {
    (bits[i >> 6] >> (i & 63)) & 1 != 0
}

#[inline]
fn bit_set(bits: &mut [u64], i: usize) {
    bits[i >> 6] |= 1u64 << (i & 63);
}

/// How long a detour may be, in the unit of the weights (deciseconds: 5
/// minutes), for its U-turns to be forbidden. A longer one is no longer an
/// evasion of the restriction but another way to go, and none was found to
/// matter: with this limit, the routes of Luxembourg and Paris (10,000 pairs,
/// 6,000 of them next to a restriction) cost exactly what they do when
/// every U-turn but those at dead ends is forbidden. Without a limit, the
/// search from a turn that nothing evades would cover the whole region.
pub const EVASION_LIMIT: u32 = 3000;

/// A turn restriction.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Restriction {
    /// The last edge is the only one allowed after the others, rather than
    /// the one forbidden.
    pub only: bool,
    /// The directed edges, `2 e + r`: at least two, each open to the vehicle and
    /// starting where the one before ends.
    pub edges: Vec<u32>,
}

/// Reads restrictions as `osmq routing-pack` writes them, for `cch build` and in
/// the section `restrictions` of the pack: for each, `only` (0 or 1), the
/// number of edges, the edges.
pub fn read_restrictions(words: &[u32]) -> Result<Vec<Restriction>, String> {
    let mut words = words.iter().copied();
    let mut all = Vec::new();
    while let Some(only) = words.next() {
        let n = words.next().unwrap_or(0) as usize;
        let edges: Vec<u32> = words.by_ref().take(n).collect();
        if only > 1 || n < 2 || edges.len() < n {
            return Err("malformed restrictions".into());
        }
        let only = only == 1;
        all.push(Restriction { only, edges });
    }
    Ok(all)
}

/// The words [`read_restrictions`] reads.
pub fn write_restrictions(restrictions: &[Restriction]) -> Vec<u32> {
    let words = restrictions.iter().flat_map(|r| {
        let head = [u32::from(r.only), r.edges.len() as u32];
        head.into_iter().chain(r.edges.iter().copied())
    });
    words.collect()
}

/// The graph of a vehicle: the arcs of the road graph open to it.
struct Net<'a> {
    g: &'a Graph<'a>,
    arc_edge: &'a [u32],
    w: &'a [u32],
}

impl Net<'_> {
    fn open(&self, a: u32) -> bool {
        self.w[a as usize] != INF
    }
    fn head(&self, a: u32) -> u32 {
        self.g.head[a as usize]
    }
    fn tail(&self, a: u32) -> u32 {
        self.g.first_out.partition_point(|&f| f <= a) as u32 - 1
    }
    fn out(&self, v: u32) -> impl Iterator<Item = u32> {
        self.g
            .out_edges(v)
            .map(|a| a as u32)
            .filter(|&a| self.open(a))
    }
    /// Whether `b` is `a` the other way.
    fn back(&self, a: u32, b: u32) -> bool {
        self.arc_edge[a as usize] ^ 1 == self.arc_edge[b as usize]
    }
}

/// The forbidden sequences, in arcs of the road graph; true: by a relation,
/// false: an evading U-turn.
type Forbidden = BTreeMap<Vec<u32>, bool>;

fn forbidden(net: &Net, restrictions: &[Restriction]) -> Result<Forbidden, String> {
    if restrictions.is_empty() {
        return Ok(Forbidden::new());
    }
    let Some(max_arc_d) = net.arc_edge.iter().copied().max() else {
        return Err("a restriction with a closed edge".into());
    };
    let mut max_d = 0u32;
    for r in restrictions {
        for &d in &r.edges {
            if d > max_arc_d {
                return Err("a restriction with a closed edge".into());
            }
            max_d = max_d.max(d);
        }
    }
    let max_d = max_d as usize;
    let mut wanted = vec![0u64; (max_d / 64) + 1];
    for r in restrictions {
        for &d in &r.edges {
            bit_set(&mut wanted, d as usize);
        }
    }
    let mut arc: FxHashMap<u32, u32> = FxHashMap::default();
    for (a, &d) in net.arc_edge.iter().enumerate() {
        let du = d as usize;
        if du <= max_d && bit_get(&wanted, du) && net.open(a as u32) {
            arc.insert(d, a as u32);
        }
    }
    drop(wanted);
    let mut out = Forbidden::new();
    // The exits allowed after the same edges.
    let mut only: BTreeMap<Vec<u32>, Vec<u32>> = BTreeMap::new();
    for r in restrictions {
        let path: Option<Vec<u32>> = r.edges.iter().map(|d| arc.get(d).copied()).collect();
        let path = path.ok_or("a restriction with a closed edge")?;
        if path.len() < 2 || path.windows(2).any(|p| net.head(p[0]) != net.tail(p[1])) {
            return Err("a restriction whose edges do not follow".into());
        }
        if !r.only {
            out.insert(path, true);
            continue;
        }
        let (&exit, before) = path.split_last().expect("two edges");
        only.entry(before.to_vec()).or_default().push(exit);
    }
    for (before, exits) in only {
        for other in net.out(net.tail(exits[0])).filter(|x| !exits.contains(x)) {
            let mut p = before.clone();
            p.push(other);
            out.insert(p, true);
        }
    }
    Ok(out)
}

/// The U-turns to forbid (the arc before each), see the module.
fn evading_u_turns(net: &Net, sequences: &Forbidden, limit: u32, threads: usize) -> BTreeSet<u32> {
    if sequences.is_empty() {
        return BTreeSet::new();
    }
    let m = net.g.edge_count();
    let mut has_turn = vec![0u64; m.div_ceil(64)];
    let mut turns: FxHashSet<u64> = FxHashSet::default();
    let pack_turn = |a: u32, b: u32| ((a as u64) << 32) | (b as u64);
    for p in sequences.keys() {
        if p.len() == 2 {
            bit_set(&mut has_turn, p[0] as usize);
            turns.insert(pack_turn(p[0], p[1]));
        }
    }
    let allowed =
        |a: u32, b: u32| !bit_get(&has_turn, a as usize) || !turns.contains(&pack_turn(a, b));
    // There is no way on from `a` but back.
    let dead_end = |a: u32| {
        net.out(net.head(a))
            .all(|b| net.back(a, b) || !allowed(a, b))
    };
    let sequences: Vec<&[u32]> = sequences.keys().map(|p| &p[..]).collect();
    let next = AtomicUsize::new(0);
    let all = Mutex::new(BTreeSet::new());
    let search = || {
        use std::collections::hash_map::Entry;
        // Fast-path scratch for 2-edge restrictions (~99% of OSM restrictions):
        // state is simply the current arc `u32`, heap packs `(dist << 32) | arc`.
        let mut seen2: FxHashMap<u32, (u32, u32)> = FxHashMap::default();
        let mut heap2: BinaryHeap<Reverse<u64>> = BinaryHeap::new();
        // General scratch for multi-edge restrictions: packed `(arc, done, moved)` in `u64`.
        let pack_state = |arc: u32, done: u32, moved: bool| -> u64 {
            ((arc as u64) << 17) | ((done as u64) << 1) | u64::from(moved)
        };
        let mut seen: FxHashMap<u64, (u32, u64)> = FxHashMap::default();
        let mut heap: BinaryHeap<Reverse<(u32, u64)>> = BinaryHeap::new();
        let mut mine: Vec<u32> = Vec::new();
        let mut local_all: BTreeSet<u32> = BTreeSet::new();
        let mut kmp: Vec<usize> = Vec::new();
        const BATCH: usize = 16;
        loop {
            let start_i = next.fetch_add(BATCH, Ordering::Relaxed);
            if start_i >= sequences.len() {
                break;
            }
            let end_i = (start_i + BATCH).min(sequences.len());
            for &sequence in &sequences[start_i..end_i] {
                mine.clear();
                if sequence.len() == 2 && sequence[0] != sequence[1] {
                    let (a0, last) = (sequence[0], sequence[1]);
                    loop {
                        if seen2.capacity() > 2048 {
                            seen2 = FxHashMap::default();
                        } else {
                            seen2.clear();
                        }
                        heap2.clear();
                        seen2.insert(a0, (0, a0));
                        heap2.push(Reverse(a0 as u64));
                        let mut found = false;
                        'dijkstra: while let Some(Reverse(entry)) = heap2.pop() {
                            let x = (entry >> 32) as u32;
                            let a = entry as u32;
                            if seen2[&a].0 < x {
                                continue;
                            }
                            let a_has_turn = bit_get(&has_turn, a as usize);
                            let a_mine = mine.contains(&a);
                            let back_edge = net.arc_edge[a as usize] ^ 1;
                            for b in net.out(net.head(a)) {
                                if (a == a0 && b == last)
                                    || (a_has_turn && turns.contains(&pack_turn(a, b)))
                                    || (a_mine && net.arc_edge[b as usize] == back_edge)
                                {
                                    continue;
                                }
                                if b == last {
                                    // `last` has 0 cost (`y == x`, minimum in heap) and
                                    // strict `<` prevents any equal-distance overwrite.
                                    seen2.insert(last, (x, a));
                                    found = true;
                                    break 'dijkstra;
                                }
                                let y = x.saturating_add(net.w[b as usize]);
                                if y > limit {
                                    continue;
                                }
                                match seen2.entry(b) {
                                    Entry::Occupied(mut e) => {
                                        if y < e.get().0 {
                                            *e.get_mut() = (y, a);
                                            heap2.push(Reverse(((y as u64) << 32) | (b as u64)));
                                        }
                                    }
                                    Entry::Vacant(e) => {
                                        e.insert((y, a));
                                        heap2.push(Reverse(((y as u64) << 32) | (b as u64)));
                                    }
                                }
                            }
                        }
                        if !found {
                            break;
                        }
                        let before = mine.len();
                        let mut at = last;
                        while at != a0 {
                            let from = seen2[&at].1;
                            if net.back(from, at) && !dead_end(from) && !mine.contains(&from) {
                                mine.push(from);
                            }
                            at = from;
                        }
                        if mine.len() == before {
                            break;
                        }
                    }
                } else {
                    let (last, start) = (
                        sequence[sequence.len() - 1],
                        pack_state(sequence[0], 1, false),
                    );
                    // Exact KMP prefix table for `sequence` (handles repeating via-way prefixes).
                    kmp.clear();
                    kmp.resize(sequence.len(), 0);
                    let mut k = 0usize;
                    for i in 1..sequence.len() {
                        while k > 0 && sequence[k] != sequence[i] {
                            k = kmp[k - 1];
                        }
                        if sequence[k] == sequence[i] {
                            k += 1;
                        }
                        kmp[i] = k;
                    }
                    // Until the shortest detour has no U-turn to forbid.
                    loop {
                        seen.clear();
                        heap.clear();
                        seen.insert(start, (0, start));
                        heap.push(Reverse((0u32, start)));
                        let mut end = None;
                        while let Some(Reverse((x, state))) = heap.pop() {
                            if seen[&state].0 < x {
                                continue;
                            }
                            let a = (state >> 17) as u32;
                            let done = ((state >> 1) & 0xffff) as usize;
                            let moved = (state & 1) != 0;
                            if a == last && moved {
                                end = Some(state);
                                break;
                            }
                            for b in net.out(net.head(a)) {
                                let mut next_done = done;
                                while next_done > 0 && sequence[next_done] != b {
                                    next_done = kmp[next_done - 1];
                                }
                                if sequence[next_done] == b {
                                    next_done += 1;
                                }
                                let ends = next_done == sequence.len();
                                if !allowed(a, b) || ends || (net.back(a, b) && mine.contains(&a)) {
                                    continue;
                                }
                                // What the detour costs until the last edge.
                                let cost = if b == last { 0 } else { net.w[b as usize] };
                                let y = x.saturating_add(cost);
                                if y > limit {
                                    continue;
                                }
                                let to = pack_state(b, next_done as u32, true);
                                match seen.entry(to) {
                                    Entry::Occupied(mut e) => {
                                        if y < e.get().0 {
                                            *e.get_mut() = (y, state);
                                            heap.push(Reverse((y, to)));
                                        }
                                    }
                                    Entry::Vacant(e) => {
                                        e.insert((y, state));
                                        heap.push(Reverse((y, to)));
                                    }
                                }
                            }
                        }
                        let Some(mut at) = end else { break };
                        let before = mine.len();
                        while at != start {
                            let from = seen[&at].1;
                            let fa = (from >> 17) as u32;
                            let aa = (at >> 17) as u32;
                            if net.back(fa, aa) && !dead_end(fa) && !mine.contains(&fa) {
                                mine.push(fa);
                            }
                            at = from;
                        }
                        if mine.len() == before {
                            break;
                        }
                    }
                }
                local_all.extend(mine.iter().copied());
            }
        }
        if !local_all.is_empty() {
            all.lock().unwrap().extend(local_all);
        }
    };
    let threads = crate::resolve_threads(threads);
    if threads <= 1 {
        search();
    } else {
        std::thread::scope(|s| {
            for _ in 0..threads {
                s.spawn(search);
            }
        });
    }
    all.into_inner().unwrap()
}

/// What [`copies`] made, for the logs.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Stats {
    /// Sequences the restrictions forbid.
    pub forbidden: usize,
    /// U-turns forbidden because they evade them.
    pub u_turns: usize,
    /// Copies of vertices.
    pub copies: usize,
    /// Arcs next to them, instead of `replaced` ones.
    pub arcs: usize,
    /// See `arcs`.
    pub replaced: usize,
}

/// The copies of vertices of a graph and their arcs.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Turned {
    /// [`Copies::copy_of`].
    pub copy_of: Vec<u32>,
    /// [`Copies::moved`].
    pub moved: Vec<u32>,
    /// What there is.
    pub stats: Stats,
    /// The U-turns forbidden besides the restrictions: the directed edge before.
    pub u_turns: Vec<u32>,
}

impl Turned {
    /// The graph with the copies.
    pub fn graph(&self, g: &Graph, arc_edge: &[u32], w: &[u32]) -> Result<Copies<'_>, cch::Error> {
        let edges = arc_edge.iter().max().map_or(0, |&d| d as usize / 2 + 1);
        let (of, moved) = (Cow::Borrowed(&*self.copy_of), Cow::Borrowed(&*self.moved));
        Copies::new(g, arc_edge, edges, |a| w[a] != INF, of, moved)
    }
}

/// The edges the vehicle could be sent to and no longer can: open, between
/// vertices joined to all others both ways, but no longer so with the copies
/// (every way in or out is forbidden, often by a mistake in the data). The
/// pack does not snap to them ([`cch::pack::Pack::edge_mask`]).
pub fn closed_off(g: &Graph, arc_edge: &[u32], w: &[u32], copies: &Copies) -> usize {
    use cch::pack::largest_scc;
    let edges = arc_edge.iter().max().map_or(0, |&d| d as usize / 2 + 1);
    let mut joined = vec![0u64; edges.div_ceil(64)];
    {
        let main = largest_scc(&copies.graph.first_out, &copies.graph.head, |_| true);
        for u in 0..copies.graph.node_count() as u32 {
            if !main[u as usize] {
                continue;
            }
            for a in copies.graph.out_edges(u) {
                if main[copies.graph.head[a] as usize] {
                    bit_set(
                        &mut joined,
                        (arc_edge[copies.base_arc[a] as usize] / 2) as usize,
                    );
                }
            }
        }
    }
    let main = largest_scc(&g.first_out, &g.head, |a| w[a] != INF);
    let mut closed = vec![0u64; edges.div_ceil(64)];
    let mut count = 0usize;
    for u in (0..g.node_count() as u32).filter(|&u| main[u as usize]) {
        for a in g.out_edges(u) {
            let e = (arc_edge[a] / 2) as usize;
            if w[a] != INF
                && main[g.head[a] as usize]
                && !bit_get(&joined, e)
                && !bit_get(&closed, e)
            {
                bit_set(&mut closed, e);
                count += 1;
            }
        }
    }
    count
}

/// A node of the automaton: a vertex (`< n`) or a state (`>= n`).
type Node = u32;

/// The copies of the vertices of `g` that make the arcs open under the weights
/// `w` obey `restrictions`; `arc_edge` is the `2 e + r` of each arc, `limit`
/// that of the detours whose U-turns are forbidden ([`EVASION_LIMIT`]).
pub fn copies(
    g: &Graph,
    arc_edge: &[u32],
    w: &[u32],
    restrictions: &[Restriction],
    limit: u32,
    threads: usize,
) -> Result<Turned, String> {
    if restrictions.is_empty() {
        return Ok(Turned::default());
    }
    let threads = crate::resolve_threads(threads);
    let net = Net { g, arc_edge, w };
    let n = g.node_count();
    let mut sequences = forbidden(&net, restrictions)?;
    let count = sequences.len();
    let u_turns = evading_u_turns(&net, &sequences, limit, threads);
    for &a in &u_turns {
        let back = net.out(net.head(a)).find(|&b| net.back(a, b));
        let back = back.expect("a U-turn found by the search");
        sequences.entry(vec![a, back]).or_insert(false);
    }

    // The states: the beginnings of the sequences, in lexicographic order.
    let mut states: Vec<&[u32]> = Vec::new();
    let mut state_of: FxHashMap<&[u32], Node> = FxHashMap::default();
    for s in sequences.keys() {
        for len in 1..s.len() {
            if !state_of.contains_key(&s[..len]) {
                let id = n + states.len();
                if id >= EDGE as usize {
                    return Err("turn restrictions: too many automaton states".into());
                }
                states.push(&s[..len]);
                state_of.insert(&s[..len], id as Node);
            }
        }
    }
    let n_u32 = n as u32;
    // The node reached by an arc after a path.
    let reached = |path: &[u32]| -> Node {
        let ends = (0..path.len()).find_map(|i| state_of.get(&path[i..]).copied());
        ends.unwrap_or_else(|| net.head(path[path.len() - 1]))
    };
    let last = |s: Node| *states[(s - n_u32) as usize].last().expect("not empty");
    let vertex = |x: Node| if x < n_u32 { x } else { net.head(last(x)) };

    // The nodes at the vertices with a state: these vertices then the states.
    let mut is_touched = vec![0u64; n.div_ceil(64)];
    let mut touched: Vec<u32> = Vec::new();
    for i in 0..states.len() {
        let v = vertex(n_u32 + i as u32);
        if !bit_get(&is_touched, v as usize) {
            bit_set(&mut is_touched, v as usize);
            touched.push(v);
        }
    }
    touched.sort_unstable();
    let nt = touched.len();
    let total_nodes = nt + states.len();
    let mut nodes: Vec<Node> = Vec::with_capacity(total_nodes);
    nodes.extend_from_slice(&touched);
    nodes.extend((0..states.len()).map(|i| n_u32 + i as u32));

    let mut v_to_idx: FxHashMap<u32, usize> =
        FxHashMap::with_capacity_and_hasher(nt, FxBuildHasher);
    for (i, &v) in touched.iter().enumerate() {
        v_to_idx.insert(v, i);
    }
    let place_of = |x: Node| -> Option<usize> {
        if x >= n_u32 {
            Some(nt + (x - n_u32) as usize)
        } else if bit_get(&is_touched, x as usize) {
            v_to_idx.get(&x).copied()
        } else {
            None
        }
    };

    // Flat CSR `out_first` / `out_arcs` (eliminates tens of millions of heap Vecs).
    let mut out_first: Vec<u32> = Vec::with_capacity(total_nodes + 1);
    let mut out_arcs: Vec<(u32, Node)> = Vec::new();
    let mut path_buf: Vec<u32> = Vec::new();
    out_first.push(0);
    for &x in &nodes {
        let (v, before) = (
            vertex(x),
            if x < n_u32 {
                &[][..]
            } else {
                states[(x - n_u32) as usize]
            },
        );
        path_buf.clear();
        path_buf.extend_from_slice(before);
        path_buf.push(0);
        let end = before.len();
        let start_len = out_arcs.len();
        for b in net.out(v) {
            path_buf[end] = b;
            let bad = (0..end).any(|j| sequences.get(&path_buf[j..]).is_some());
            if !bad {
                out_arcs.push((b, reached(&path_buf)));
            }
        }
        if out_arcs.len() == start_len && x >= n_u32 {
            if let Some(b) = net.out(v).find(|&b| net.back(last(x), b)) {
                path_buf[end] = b;
                let bad = (0..end).any(|j| sequences.get(&path_buf[j..]).is_some_and(|&r| r));
                if !bad {
                    out_arcs.push((b, reached(&path_buf)));
                }
            }
        }
        out_first.push(out_arcs.len() as u32);
    }
    drop(path_buf);

    // Group node indices by vertex (in ascending node order) so minimization
    // compares only states sharing a vertex — zero global HashMap, parallelizable.
    let mut v_counts = vec![0u32; nt];
    for &x in &nodes {
        v_counts[v_to_idx[&vertex(x)]] += 1;
    }
    let mut v_nodes_first = vec![0u32; nt + 1];
    for vi in 0..nt {
        v_nodes_first[vi + 1] = v_nodes_first[vi] + v_counts[vi];
    }
    let mut v_nodes = vec![0u32; total_nodes];
    let mut v_cur = v_nodes_first[..nt].to_vec();
    for (i, &x) in nodes.iter().enumerate() {
        let vi = v_to_idx[&vertex(x)];
        v_nodes[v_cur[vi] as usize] = i as u32;
        v_cur[vi] += 1;
    }
    drop((v_counts, v_cur));

    // Merge the nodes of a vertex with the same arcs to the same nodes, into the first.
    let mut same: Vec<Node> = nodes.clone();
    let merged = |same: &[Node], x: Node| place_of(x).map_or(x, |i| same[i]);
    let round_atomic: Vec<std::sync::atomic::AtomicU32> = (0..total_nodes)
        .map(|_| std::sync::atomic::AtomicU32::new(0))
        .collect();
    loop {
        let next_v = AtomicUsize::new(0);
        let changed = std::sync::atomic::AtomicBool::new(false);
        let run_worker = || {
            let mut cur: Vec<(u32, Node)> = Vec::new();
            let mut reps: Vec<(Node, usize, usize)> = Vec::new();
            let mut rep_arcs: Vec<(u32, Node)> = Vec::new();
            loop {
                let lo_v = next_v.fetch_add(256, Ordering::Relaxed);
                if lo_v >= nt {
                    break;
                }
                let hi_v = (lo_v + 256).min(nt);
                for vi in lo_v..hi_v {
                    let g_lo = v_nodes_first[vi] as usize;
                    let g_hi = v_nodes_first[vi + 1] as usize;
                    reps.clear();
                    rep_arcs.clear();
                    for &idx_u32 in &v_nodes[g_lo..g_hi] {
                        let i = idx_u32 as usize;
                        let x = nodes[i];
                        let a_lo = out_first[i] as usize;
                        let a_hi = out_first[i + 1] as usize;
                        cur.clear();
                        cur.extend(
                            out_arcs[a_lo..a_hi]
                                .iter()
                                .map(|&(a, y)| (a, merged(&same, y))),
                        );
                        let rep = reps
                            .iter()
                            .find(|&&(_, rlo, rhi)| rep_arcs[rlo..rhi] == cur[..])
                            .map(|&(rx, _, _)| rx);
                        let chosen = match rep {
                            Some(rx) => rx,
                            None => {
                                let rlo = rep_arcs.len();
                                rep_arcs.extend_from_slice(&cur);
                                reps.push((x, rlo, rep_arcs.len()));
                                x
                            }
                        };
                        if chosen != same[i] {
                            changed.store(true, Ordering::Relaxed);
                        }
                        round_atomic[i].store(chosen, Ordering::Relaxed);
                    }
                }
            }
        };
        if threads <= 1 || nt < 1024 {
            run_worker();
        } else {
            std::thread::scope(|s| {
                for _ in 0..threads {
                    s.spawn(run_worker);
                }
            });
        }
        if !changed.load(Ordering::Relaxed) {
            break;
        }
        for i in 0..total_nodes {
            same[i] = round_atomic[i].load(Ordering::Relaxed);
        }
    }
    drop(round_atomic);
    for (_, y) in &mut out_arcs {
        *y = merged(&same, *y);
    }
    let mut alive: Vec<bool> = nodes.iter().zip(&same).map(|(x, y)| x == y).collect();

    // The arcs from the other vertices to these (parallel scan with O(1) bitset test).
    let entering: Vec<(u32, u32, Node)> = if threads <= 1 || n < 65_536 {
        let mut ent = Vec::new();
        for u in 0..n_u32 {
            if bit_get(&is_touched, u as usize) {
                continue;
            }
            for a in net.out(u) {
                if bit_get(&is_touched, net.head(a) as usize) {
                    ent.push((u, a, merged(&same, reached(&[a]))));
                }
            }
        }
        ent
    } else {
        let chunk = n.div_ceil(threads * 4).max(4096);
        let ranges: Vec<(usize, usize)> = (0..n)
            .step_by(chunk)
            .map(|lo| (lo, (lo + chunk).min(n)))
            .collect();
        let next_c = AtomicUsize::new(0);
        let parts: Vec<Mutex<Vec<(u32, u32, Node)>>> =
            (0..ranges.len()).map(|_| Mutex::new(Vec::new())).collect();
        std::thread::scope(|s| {
            for _ in 0..threads {
                s.spawn(|| {
                    while let Some((ci, &(lo, hi))) = {
                        let ci = next_c.fetch_add(1, Ordering::Relaxed);
                        ranges.get(ci).map(|r| (ci, r))
                    } {
                        let mut local = Vec::new();
                        for u in lo as u32..hi as u32 {
                            if bit_get(&is_touched, u as usize) {
                                continue;
                            }
                            for a in net.out(u) {
                                if bit_get(&is_touched, net.head(a) as usize) {
                                    local.push((u, a, merged(&same, reached(&[a]))));
                                }
                            }
                        }
                        *parts[ci].lock().unwrap() = local;
                    }
                });
            }
        });
        let total_ent: usize = parts.iter().map(|p| p.lock().unwrap().len()).sum();
        let mut ent = Vec::with_capacity(total_ent);
        for p in parts {
            ent.extend(p.into_inner().unwrap());
        }
        ent
    };

    // Done with sequence/state maps: drop them early to free memory before pruning.
    drop((state_of, states, same));
    drop(sequences);

    // How many arcs reach each node in `nodes` (dense Vec instead of HashMap).
    let mut arriving = vec![0u32; total_nodes];
    for &(_, _, y) in &entering {
        if let Some(yi) = place_of(y) {
            arriving[yi] += 1;
        }
    }
    for i in 0..total_nodes {
        if !alive[i] {
            continue;
        }
        let a_lo = out_first[i] as usize;
        let a_hi = out_first[i + 1] as usize;
        for &(_, y) in &out_arcs[a_lo..a_hi] {
            if let Some(yi) = place_of(y) {
                arriving[yi] += 1;
            }
        }
    }
    let remove = |arriving: &mut [u32], i: usize| {
        let a_lo = out_first[i] as usize;
        let a_hi = out_first[i + 1] as usize;
        for &(_, y) in &out_arcs[a_lo..a_hi] {
            if let Some(yi) = place_of(y) {
                arriving[yi] -= 1;
            }
        }
    };
    // The copies that nothing reaches go.
    loop {
        let mut changed = false;
        for i in nt..total_nodes {
            if alive[i] && arriving[i] == 0 {
                remove(&mut arriving, i);
                alive[i] = false;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    // So do the vertices that nothing reaches, if they have at least one alive copy
    // and every outgoing `(arc, target)` is already offered by another alive node of
    // that same vertex (no global `offered` HashMap needed because an arc only leaves
    // nodes of its own tail vertex).
    loop {
        let mut changed = false;
        for vi in 0..nt {
            if !alive[vi] || arriving[vi] != 0 {
                continue;
            }
            let g_lo = v_nodes_first[vi] as usize;
            let g_hi = v_nodes_first[vi + 1] as usize;
            // `v_nodes[g_lo]` is `vi` itself; `v_nodes[g_lo + 1..g_hi]` are its copies.
            let copies_slice = &v_nodes[g_lo + 1..g_hi];
            if !copies_slice.iter().any(|&ci| alive[ci as usize]) {
                continue;
            }
            let a_lo = out_first[vi] as usize;
            let a_hi = out_first[vi + 1] as usize;
            let all_covered = out_arcs[a_lo..a_hi].iter().all(|pair| {
                copies_slice.iter().any(|&ci| {
                    let c = ci as usize;
                    alive[c]
                        && out_arcs[out_first[c] as usize..out_first[c + 1] as usize].contains(pair)
                })
            });
            if !all_covered {
                continue;
            }
            remove(&mut arriving, vi);
            alive[vi] = false;
            changed = true;
        }
        if !changed {
            break;
        }
    }
    drop(arriving);

    // Numbers: dense array over `0..total_nodes`; a copy takes that of a vertex left out.
    let mut node_num = vec![0u32; total_nodes];
    let mut copy_of: Vec<u32> = Vec::new();
    let mut copies_buf: Vec<usize> = Vec::new();
    for vi in 0..nt {
        let v = touched[vi];
        let mut free = !alive[vi];
        if !free {
            node_num[vi] = v;
        }
        copies_buf.clear();
        let g_lo = v_nodes_first[vi] as usize;
        let g_hi = v_nodes_first[vi + 1] as usize;
        for &ci in &v_nodes[g_lo + 1..g_hi] {
            let c = ci as usize;
            if alive[c] {
                copies_buf.push(c);
            }
        }
        copies_buf.sort_by_key(|&j| (Reverse(out_first[j + 1] - out_first[j]), j));
        for &j in &copies_buf {
            if std::mem::take(&mut free) {
                node_num[j] = v;
            } else {
                let id = n + copy_of.len();
                if id >= EDGE as usize {
                    return Err("turn restrictions: too many vertex copies".into());
                }
                node_num[j] = id as u32;
                copy_of.push(v);
            }
        }
    }
    let number = |x: Node| place_of(x).map_or(x, |i| node_num[i]);
    // The arcs, by directed edge; those left as they are are not listed.
    let mut moved: Vec<[u32; 3]> = Vec::new();
    for &(u, a, y) in &entering {
        moved.push([arc_edge[a as usize], u, number(y)]);
    }
    for i in 0..total_nodes {
        if !alive[i] {
            continue;
        }
        let u = node_num[i];
        let a_lo = out_first[i] as usize;
        let a_hi = out_first[i + 1] as usize;
        for &(a, y) in &out_arcs[a_lo..a_hi] {
            moved.push([arc_edge[a as usize], u, number(y)]);
        }
    }
    moved.sort_unstable();
    moved.dedup();
    let mut replaced = 0;
    let mut listed: Vec<u32> = Vec::new();
    for arcs in moved.chunk_by(|x, y| x[0] == y[0]) {
        let plain = |&[d, u, v]: &[u32; 3]| {
            let same = |a: usize| arc_edge[a] == d && g.head[a] == v;
            (u as usize) < n && g.out_edges(u).any(same)
        };
        if arcs.len() == 1 && plain(&arcs[0]) {
            continue;
        }
        replaced += 1;
        listed.extend(arcs.iter().flatten());
    }
    let stats = Stats {
        forbidden: count,
        u_turns: u_turns.len(),
        copies: copy_of.len(),
        arcs: listed.len() / 3,
        replaced,
    };
    Ok(Turned {
        copy_of,
        moved: listed,
        stats,
        u_turns: u_turns.iter().map(|&a| arc_edge[a as usize]).collect(),
    })
}
