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
use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet, BinaryHeap, HashMap, HashSet};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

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
    let wanted: HashSet<u32> = restrictions
        .iter()
        .flat_map(|r| &r.edges)
        .copied()
        .collect();
    let mut arc = HashMap::new();
    for (a, d) in net.arc_edge.iter().enumerate() {
        if wanted.contains(d) && net.open(a as u32) {
            arc.insert(*d, a as u32);
        }
    }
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
    let turns: HashSet<(u32, u32)> = sequences
        .keys()
        .filter(|p| p.len() == 2)
        .map(|p| (p[0], p[1]))
        .collect();
    let allowed = |a: u32, b: u32| !turns.contains(&(a, b));
    // There is no way on from `a` but back.
    let dead_end = |a: u32| {
        net.out(net.head(a))
            .all(|b| net.back(a, b) || !allowed(a, b))
    };
    let sequences: Vec<&[u32]> = sequences.keys().map(|p| &p[..]).collect();
    let next = AtomicUsize::new(0);
    let all = Mutex::new(BTreeSet::new());
    let search = || {
        // A state of the search: an arc, and how much of the sequence was just
        // followed. Its cost and the state before.
        type State = (u32, u32);
        let mut seen: HashMap<State, (u32, State)> = HashMap::new();
        let mut heap = BinaryHeap::new();
        while let Some(sequence) = sequences.get(next.fetch_add(1, Ordering::Relaxed)) {
            let (last, start) = (sequence[sequence.len() - 1], (sequence[0], 1));
            let mut mine: BTreeSet<u32> = BTreeSet::new();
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
                    if x > limit {
                        break;
                    }
                    let (a, done) = state;
                    if a == last && state != start {
                        end = Some(state);
                        break;
                    }
                    for b in net.out(net.head(a)) {
                        let ends = done as usize == sequence.len() - 1 && b == last;
                        if !allowed(a, b) || ends || (net.back(a, b) && mine.contains(&a)) {
                            continue;
                        }
                        let to = if done > 0 && b == sequence[done as usize] {
                            (b, done + 1)
                        } else {
                            (b, u32::from(b == sequence[0]))
                        };
                        // What the detour costs until the last edge.
                        let cost = if b == last { 0 } else { net.w[b as usize] };
                        let y = x.saturating_add(cost);
                        if seen.get(&to).is_none_or(|s| y < s.0) {
                            seen.insert(to, (y, state));
                            heap.push(Reverse((y, to)));
                        }
                    }
                }
                let Some(mut at) = end else { break };
                let before = mine.len();
                while at != start {
                    let from = seen[&at].1;
                    if net.back(from.0, at.0) && !dead_end(from.0) {
                        mine.insert(from.0);
                    }
                    at = from;
                }
                if mine.len() == before {
                    break;
                }
            }
            all.lock().unwrap().extend(mine);
        }
    };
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
    let mut joined: HashSet<u32> = HashSet::new();
    let main = largest_scc(&copies.graph.first_out, &copies.graph.head, |_| true);
    for u in 0..copies.graph.node_count() as u32 {
        for a in copies.graph.out_edges(u) {
            if main[u as usize] && main[copies.graph.head[a] as usize] {
                joined.insert(arc_edge[copies.base_arc[a] as usize] / 2);
            }
        }
    }
    let main = largest_scc(&g.first_out, &g.head, |a| w[a] != INF);
    let mut closed: HashSet<u32> = HashSet::new();
    for u in (0..g.node_count() as u32).filter(|&u| main[u as usize]) {
        for a in g.out_edges(u) {
            let e = arc_edge[a] / 2;
            if w[a] != INF && main[g.head[a] as usize] && !joined.contains(&e) {
                closed.insert(e);
            }
        }
    }
    closed.len()
}

/// A node of the automaton: a vertex or a state.
type Node = usize;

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
    let mut state_of: HashMap<&[u32], Node> = HashMap::new();
    for s in sequences.keys() {
        for len in 1..s.len() {
            state_of.entry(&s[..len]).or_insert_with(|| {
                states.push(&s[..len]);
                n + states.len() - 1
            });
        }
    }
    // The node reached by an arc after a path.
    let reached = |path: &[u32]| -> Node {
        let ends = (0..path.len()).find_map(|i| state_of.get(&path[i..]).copied());
        ends.unwrap_or_else(|| net.head(path[path.len() - 1]) as Node)
    };
    let last = |s: Node| *states[s - n].last().expect("not empty");
    let vertex = |x: Node| if x < n { x as u32 } else { net.head(last(x)) };
    // The arcs that leave a node, and the nodes they reach.
    let leaving = |x: Node| -> Vec<(u32, Node)> {
        let (v, before) = (vertex(x), if x < n { &[][..] } else { states[x - n] });
        let mut path = before.to_vec();
        path.push(0);
        let end = before.len();
        let mut go = |b: u32, back: bool| {
            path[end] = b;
            let bad = |by_relation: bool| {
                (0..end).any(|j| {
                    sequences
                        .get(&path[j..])
                        .is_some_and(|&r| r || !by_relation)
                })
            };
            (!bad(back)).then(|| (b, reached(&path)))
        };
        let mut out: Vec<(u32, Node)> = net.out(v).filter_map(|b| go(b, false)).collect();
        if out.is_empty() && x >= n {
            let back = net.out(v).find(|&b| net.back(last(x), b));
            out.extend(back.and_then(|b| go(b, true)));
        }
        out
    };

    // The nodes at the vertices with a state: these vertices then the states.
    let touched: Vec<u32> = (0..states.len()).map(|i| vertex(n + i)).collect();
    let touched: Vec<u32> = BTreeSet::from_iter(touched).into_iter().collect();
    let nodes: Vec<Node> = touched.iter().map(|&v| v as Node).collect();
    let nodes: Vec<Node> = nodes.into_iter().chain(n..n + states.len()).collect();
    let mut out: Vec<Vec<(u32, Node)>> = nodes.iter().map(|&x| leaving(x)).collect();
    let place: HashMap<Node, usize> = nodes.iter().enumerate().map(|(i, &x)| (x, i)).collect();
    // Merge the nodes of a vertex with the same arcs to the same nodes, into the
    // first.
    let mut same: Vec<Node> = nodes.clone();
    let merged = |same: &[Node], x: Node| place.get(&x).map_or(x, |&i| same[i]);
    loop {
        // From those of the last round only: nodes merged once then stay so.
        let mut first: HashMap<(u32, Vec<(u32, Node)>), Node> = HashMap::new();
        let round = nodes.iter().zip(&out).map(|(&x, o)| {
            let to = o.iter().map(|&(a, y)| (a, merged(&same, y))).collect();
            *first.entry((vertex(x), to)).or_insert(x)
        });
        let round: Vec<Node> = round.collect();
        if round == same {
            break;
        }
        same = round;
    }
    for o in &mut out {
        for (_, y) in o {
            *y = merged(&same, *y);
        }
    }
    let mut alive: Vec<bool> = nodes.iter().zip(&same).map(|(x, y)| x == y).collect();
    // The arcs from the other vertices to these.
    let is_touched = |v: u32| touched.binary_search(&v).is_ok();
    let mut entering: Vec<(u32, u32, Node)> = Vec::new();
    for u in (0..n as u32).filter(|&u| !is_touched(u)) {
        for a in net.out(u).filter(|&a| is_touched(net.head(a))) {
            entering.push((u, a, merged(&same, reached(&[a]))));
        }
    }
    // How many arcs reach each node.
    let mut arriving: HashMap<Node, usize> = HashMap::new();
    let leaving = out.iter().zip(&alive).filter(|x| *x.1);
    let leaving = leaving.flat_map(|(o, _)| o.iter().map(|x| x.1));
    for y in entering.iter().map(|x| x.2).chain(leaving) {
        *arriving.entry(y).or_default() += 1;
    }
    let unreached =
        |arriving: &HashMap<Node, usize>, x: Node| arriving.get(&x).is_none_or(|&k| k == 0);
    let remove = |arriving: &mut HashMap<Node, usize>, i: usize| {
        for (_, y) in &out[i] {
            *arriving.get_mut(y).expect("counted") -= 1;
        }
    };
    // The copies that nothing reaches go.
    loop {
        let mut changed = false;
        for i in touched.len()..nodes.len() {
            if alive[i] && unreached(&arriving, nodes[i]) {
                remove(&mut arriving, i);
                alive[i] = false;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    // The copies left of each vertex: the one with the most arcs first.
    let mut copies_of: BTreeMap<u32, Vec<usize>> = BTreeMap::new();
    for i in (touched.len()..nodes.len()).filter(|&i| alive[i]) {
        copies_of.entry(vertex(nodes[i])).or_default().push(i);
    }
    // So do the vertices that nothing reaches, if their arcs exist elsewhere.
    let mut offered: HashMap<(u32, Node), usize> = HashMap::new();
    for (o, _) in out.iter().zip(&alive).filter(|x| *x.1) {
        for x in o {
            *offered.entry(*x).or_default() += 1;
        }
    }
    loop {
        let mut changed = false;
        for (i, v) in touched.iter().enumerate() {
            if !alive[i] || !unreached(&arriving, nodes[i]) || !copies_of.contains_key(v) {
                continue;
            }
            if out[i].iter().any(|x| offered[x] < 2) {
                continue;
            }
            for x in &out[i] {
                *offered.get_mut(x).expect("counted") -= 1;
            }
            remove(&mut arriving, i);
            alive[i] = false;
            changed = true;
        }
        if !changed {
            break;
        }
    }
    // Numbers: a copy takes that of a vertex left out.
    let mut number: HashMap<Node, u32> = HashMap::new();
    let mut copy_of: Vec<u32> = Vec::new();
    for (i, &v) in touched.iter().enumerate() {
        let mut free = !alive[i];
        if !free {
            number.insert(nodes[i], v);
        }
        let mut copies = copies_of.remove(&v).unwrap_or_default();
        copies.sort_by_key(|&j| (Reverse(out[j].len()), j));
        for j in copies {
            if std::mem::take(&mut free) {
                number.insert(nodes[j], v);
            } else {
                number.insert(nodes[j], (n + copy_of.len()) as u32);
                copy_of.push(v);
            }
        }
    }
    let number = |x: Node| number.get(&x).copied().unwrap_or(x as u32);
    // The arcs, by directed edge; those left as they are are not listed.
    let mut moved: Vec<[u32; 3]> = Vec::new();
    for &(u, a, y) in &entering {
        moved.push([arc_edge[a as usize], u, number(y)]);
    }
    for (i, o) in out.iter().enumerate().filter(|x| alive[x.0]) {
        for &(a, y) in o {
            moved.push([arc_edge[a as usize], number(nodes[i]), number(y)]);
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
