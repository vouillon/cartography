//! The partition file: what the next routing build needs to cut its graph as
//! this one did ([`crate::reuse`]). Per profile group: the separator tree,
//! the order of the vertices (so each one's tree node and position), the size
//! of each separator when it was last computed, and the cut into cells.
//! Vertices are named by their OSM node ids: vertex numbers change at every
//! build.
//!
//! A flat container ([`cch::flat`], magic `OSMRPART`) followed by the first
//! 16 bytes of its SHA-256:
//!
//! ```text
//! names          u8   per group, three lines: its profiles (comma separated),
//!                     the options of the order, the options of the cut
//!                     (empty: no cells)
//! sizes          u32  [ids, groups], then per group [vertices, tree nodes, cells]
//! ids            u8   the OSM node ids of all groups, ascending: LEB128 gaps
//! order:G        u8   BP32: per rank, the index of its vertex in ids
//! tree_parent:G  u8   BP32: per tree node, its index less its parent's
//!                     (0 for the root)
//! tree_own:G     u8   BP32: vertices the tree node owns
//! tree_base:G    u8   BP32: size of its separator when last computed
//! cells:G        u8   BP32: per cell, the ranks skipped before it, its ranks
//! ```
//!
//! The rank ranges of the tree follow from `tree_parent` and `tree_own`
//! (ranks are in post-order), so a file cannot hold inconsistent ones.
//! Nothing of this is published: the file stays with the builds.

use cch::flat::{Container, Writer};
use cch::sha256::sha256_128;
use cch::{INVALID, SeparatorTree, bp32};
use std::borrow::Cow;

/// Magic of the file.
pub const MAGIC: &[u8; 8] = b"OSMRPART";
/// Its version.
pub const VERSION: u32 = 1;

/// The partition of one profile group.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct GroupPartition {
    /// The profiles of the group, comma separated: its key in the file.
    pub profiles: String,
    /// The options of the order ([`order_options`]).
    pub order_options: String,
    /// Rank → OSM node id.
    pub nodes: Vec<u64>,
    /// The separator tree, in rank space.
    pub tree: SeparatorTree<'static>,
    /// Per tree node, the size of its separator when it was last computed
    /// ([`crate::reuse::separator_sizes`]).
    pub base: Vec<u32>,
    /// The options of the cut into cells ([`crate::cells::CutOptions::key`]);
    /// empty without cells.
    pub cut_options: String,
    /// The cells: rank ranges, ascending and disjoint, each made of whole
    /// consecutive sibling subtrees (or the whole tree).
    pub cells: Vec<(u32, u32)>,
}

/// The partition of a build: one entry per profile group.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Partition {
    /// The groups.
    pub groups: Vec<GroupPartition>,
}

/// A separator tree from the parent and own size of each node (parents
/// first; the children of a node in index order; at most `u32::MAX` ranks).
pub fn tree_of_sizes(parent: Vec<u32>, own: &[u32]) -> SeparatorTree<'static> {
    let k = parent.len();
    let mut size = own.to_vec();
    for i in (1..k).rev() {
        size[parent[i] as usize] += size[i];
    }
    let mut begin = vec![0u32; k];
    // Where the next child of a node begins.
    let mut next = vec![0u32; k];
    for i in 0..k {
        if i > 0 {
            let p = parent[i] as usize;
            begin[i] = next[p];
            next[p] += size[i];
        }
        next[i] = begin[i];
    }
    let end: Vec<u32> = begin.iter().zip(&size).map(|(b, s)| b + s).collect();
    let own_begin = end.iter().zip(own).map(|(e, o)| e - o).collect();
    SeparatorTree {
        parent: Cow::Owned(parent),
        begin: Cow::Owned(begin),
        own_begin: Cow::Owned(own_begin),
        end: Cow::Owned(end),
    }
}

fn varint(mut v: u64, out: &mut Vec<u8>) {
    while v > 127 {
        out.push(v as u8 | 128);
        v >>= 7;
    }
    out.push(v as u8);
}

fn bp(values: &[u32]) -> Vec<u8> {
    let mut out = Vec::new();
    bp32::encode(values, &mut out);
    out
}

impl Partition {
    /// The partition of the group of `profiles` (in any order), else of a group
    /// of some of them: a profile more may leave the roads as they are.
    pub fn group(&self, profiles: &str) -> Option<&GroupPartition> {
        let set = |s: &str| {
            let mut v: Vec<String> = s.split(',').map(str::to_string).collect();
            v.sort();
            v
        };
        let wanted = set(profiles);
        let same = self.groups.iter().find(|g| set(&g.profiles) == wanted);
        same.or_else(|| {
            let some = |g: &&GroupPartition| set(&g.profiles).iter().all(|p| wanted.contains(p));
            self.groups.iter().find(some)
        })
    }

    /// The file.
    pub fn to_bytes(&self) -> Vec<u8> {
        let mut ids: Vec<u64> = self.groups.iter().flat_map(|g| &g.nodes).copied().collect();
        ids.sort_unstable();
        ids.dedup();
        let mut names = String::new();
        let mut sizes = vec![ids.len() as u32, self.groups.len() as u32];
        for g in &self.groups {
            for s in [&g.profiles, &g.order_options, &g.cut_options] {
                assert!(!s.contains('\n'), "a partition name on two lines");
                names.push_str(s);
                names.push('\n');
            }
            sizes.extend([
                g.nodes.len() as u32,
                g.tree.len() as u32,
                g.cells.len() as u32,
            ]);
        }
        let mut gaps = Vec::with_capacity(2 * ids.len());
        let mut prev = 0;
        for &id in &ids {
            varint(id - prev, &mut gaps);
            prev = id;
        }
        let mut w = Writer::new(MAGIC, VERSION);
        w.u8s("names", names.as_bytes())
            .u32s("sizes", &sizes)
            .u8s("ids", &gaps);
        drop(gaps);
        let n_threads = std::thread::available_parallelism()
            .map(usize::from)
            .unwrap_or(1);
        for (i, g) in self.groups.iter().enumerate() {
            let order: Vec<u32> = if n_threads > 1 && g.nodes.len() >= 65_536 {
                let mut out = vec![0u32; g.nodes.len()];
                let chunk = g.nodes.len().div_ceil(n_threads);
                let ids_ref = &ids;
                std::thread::scope(|sc| {
                    for (dst, src) in out.chunks_mut(chunk).zip(g.nodes.chunks(chunk)) {
                        sc.spawn(move || {
                            for (o, id) in dst.iter_mut().zip(src) {
                                *o = ids_ref.binary_search(id).unwrap() as u32;
                            }
                        });
                    }
                });
                out
            } else {
                g.nodes
                    .iter()
                    .map(|id| ids.binary_search(id).unwrap() as u32)
                    .collect()
            };
            let t = &g.tree;
            let up: Vec<u32> = (0..t.len())
                .map(|i| if i == 0 { 0 } else { i as u32 - t.parent[i] })
                .collect();
            let own: Vec<u32> = (0..t.len()).map(|i| t.end[i] - t.own_begin[i]).collect();
            let mut at = 0;
            let mut cells = Vec::with_capacity(2 * g.cells.len());
            for &(b, e) in &g.cells {
                cells.extend([b - at, e - b]);
                at = e;
            }
            w.u8s(&format!("order:{i}"), &bp(&order))
                .u8s(&format!("tree_parent:{i}"), &bp(&up))
                .u8s(&format!("tree_own:{i}"), &bp(&own))
                .u8s(&format!("tree_base:{i}"), &bp(&g.base))
                .u8s(&format!("cells:{i}"), &bp(&cells));
        }
        drop(ids);
        let mut out = w.finish();
        let hash = sha256_128(&out);
        out.extend_from_slice(&hash);
        out
    }

    /// Reads a file, checking everything [`crate::reuse`] and the cut rely on.
    pub fn from_bytes(bytes: &[u8]) -> Result<Partition, String> {
        if bytes.len() < 28 || &bytes[..8] != MAGIC {
            return Err("not a partition file (bad magic)".into());
        }
        let version = u32::from_le_bytes(bytes[8..12].try_into().unwrap());
        if version != VERSION {
            return Err(format!(
                "partition file of version {version}, this program reads version {VERSION}"
            ));
        }
        let (body, hash) = bytes.split_at(bytes.len() - 16);
        if sha256_128(body) != hash {
            return Err("corrupt partition file (checksum)".into());
        }
        Self::parse(body).map_err(|e| format!("invalid partition file: {e}"))
    }

    fn parse(body: &[u8]) -> Result<Partition, String> {
        let c = Container::parse(body, MAGIC, VERSION).map_err(|e| e.to_string())?;
        let sec = |name: &str| {
            c.get(name)
                .filter(|s| s.dtype == cch::flat::DType::U8)
                .map(|s| s.bytes)
                .ok_or_else(|| format!("no section {name}"))
        };
        let sizes = c.u32s("sizes", None).map_err(|e| e.to_string())?;
        if sizes.len() < 2 || sizes.len() != 2 + 3 * sizes[1] as usize {
            return Err("sizes".into());
        }
        let ids = {
            let mut bytes = sec("ids")?.iter();
            let mut ids = Vec::with_capacity((sizes[0] as usize).min(bytes.len()));
            let mut prev = 0u64;
            while bytes.len() > 0 {
                let (mut v, mut shift) = (0u64, 0);
                loop {
                    let &b = bytes.next().ok_or("ids")?;
                    if shift > 63 || (shift == 63 && b > 1) {
                        return Err("ids".into());
                    }
                    v |= ((b & 127) as u64) << shift;
                    shift += 7;
                    if b < 128 {
                        break;
                    }
                }
                if v == 0 && !ids.is_empty() {
                    return Err("ids not ascending".into());
                }
                prev = prev.checked_add(v).ok_or("ids")?;
                ids.push(prev);
            }
            if ids.len() != sizes[0] as usize {
                return Err("ids".into());
            }
            ids
        };
        let names = std::str::from_utf8(sec("names")?).map_err(|_| "names")?;
        let names: Vec<&str> = names.split_terminator('\n').collect();
        if names.len() != 3 * sizes[1] as usize {
            return Err("names".into());
        }
        let mut groups: Vec<GroupPartition> = Vec::new();
        for (i, name) in names.chunks(3).enumerate() {
            let [n, k, nc] = [0, 1, 2].map(|j| sizes[2 + 3 * i + j] as usize);
            let ints = |name: &str, count: usize| {
                let name = format!("{name}:{i}");
                bp32::decode(sec(&name)?, count).map_err(|_| format!("section {name}"))
            };
            let order = ints("order", n)?;
            let mut seen = vec![false; ids.len()];
            let mut nodes = Vec::with_capacity(n);
            for &x in &order {
                let s = seen.get_mut(x as usize).ok_or("order: no such vertex")?;
                if std::mem::replace(s, true) {
                    return Err("order: a vertex twice".into());
                }
                nodes.push(ids[x as usize]);
            }
            // In pre-order: a parent is the node before or one above it.
            let mut parent = ints("tree_parent", k)?;
            let mut path: Vec<u32> = Vec::new();
            for (j, p) in parent.iter_mut().enumerate() {
                let up = (j as u32).checked_sub(*p).ok_or("tree_parent")?;
                while path.last().is_some_and(|&x| x > up) {
                    path.pop();
                }
                if (j == 0) != (*p == 0) || (j > 0 && path.last() != Some(&up)) {
                    return Err("tree_parent".into());
                }
                path.push(j as u32);
                *p = if j == 0 { INVALID } else { up };
            }
            let own = ints("tree_own", k)?;
            if own.iter().map(|&x| x as u64).sum::<u64>() != n as u64 {
                return Err("tree_own".into());
            }
            let tree = tree_of_sizes(parent, &own);
            tree.validate(n).map_err(|e| e.to_string())?;
            let ranges = ints("cells", nc.checked_mul(2).ok_or("cells")?)?;
            let mut cells = Vec::with_capacity(nc);
            let mut at = 0u32;
            for r in ranges.chunks(2) {
                let b = at.checked_add(r[0]).ok_or("cells")?;
                at = b.checked_add(r[1]).ok_or("cells")?;
                if r[1] == 0 || at as usize > n {
                    return Err("cells".into());
                }
                cells.push((b, at));
            }
            if !whole_subtrees(&tree, &cells) {
                return Err("a cell is not made of whole subtrees".into());
            }
            let g = GroupPartition {
                profiles: name[0].into(),
                order_options: name[1].into(),
                nodes,
                tree,
                base: ints("tree_base", k)?,
                cut_options: name[2].into(),
                cells,
            };
            groups.push(g);
        }
        Ok(Partition { groups })
    }
}

/// Whether each range is made of whole subtrees that are siblings.
fn whole_subtrees(tree: &SeparatorTree, cells: &[(u32, u32)]) -> bool {
    let of = tree_cells(tree, cells);
    // The ranks and the parent of the topmost subtrees of each cell.
    let mut covered = vec![0u32; cells.len()];
    let mut parent = vec![None; cells.len()];
    for i in 0..tree.len() {
        let c = of[i] as usize;
        if of[i] == INVALID || (i > 0 && of[tree.parent[i] as usize] == of[i]) {
            continue;
        }
        covered[c] += tree.end[i] - tree.begin[i];
        if *parent[c].get_or_insert(tree.parent[i]) != tree.parent[i] {
            return false;
        }
    }
    cells.iter().zip(covered).all(|(&(b, e), n)| e - b == n)
}

/// Per tree node, the cell holding its whole subtree ([`INVALID`]: none).
pub fn tree_cells(tree: &SeparatorTree, cells: &[(u32, u32)]) -> Vec<u32> {
    (0..tree.len())
        .map(|i| {
            let (b, e) = (tree.begin[i], tree.end[i]);
            let c = cells.partition_point(|c| c.1 <= b);
            if b < e && c < cells.len() && cells[c].0 <= b && e <= cells[c].1 {
                c as u32
            } else {
                INVALID
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rng::Rng;

    fn sample() -> Partition {
        // Root 3 ranks over [0, 9): two leaves, then a node of its own with
        // two leaves.
        let tree = tree_of_sizes(vec![INVALID, 0, 0, 0, 3, 3], &[3, 2, 1, 1, 4, 1]);
        let car = GroupPartition {
            profiles: "car".into(),
            order_options: "leaf 32".into(),
            nodes: vec![
                7,
                1,
                u64::MAX,
                300,
                1 << 40,
                12_000_000_000,
                5,
                9,
                10,
                11,
                12,
                2,
            ],
            tree,
            base: vec![3, 2, 1, 0, 4, 1],
            cut_options: "bytes 5".into(),
            cells: vec![(0, 3), (3, 7), (7, 8)],
        };
        let empty = GroupPartition {
            profiles: "bicycle,foot".into(),
            ..GroupPartition::default()
        };
        Partition {
            groups: vec![car, empty],
        }
    }

    /// The file of `body` with a right checksum.
    fn sealed(body: &[u8]) -> Vec<u8> {
        [body, &sha256_128(body)].concat()
    }

    #[test]
    fn tree_ranges() {
        let t = &sample().groups[0].tree;
        assert_eq!(t.validate(12), Ok(()));
        assert_eq!(*t.begin, [0, 0, 2, 3, 3, 7]);
        assert_eq!(*t.end, [12, 2, 3, 9, 7, 8]);
    }

    #[test]
    fn round_trip() {
        for p in [sample(), Partition::default()] {
            assert_eq!(Partition::from_bytes(&p.to_bytes()), Ok(p));
        }
        let p = sample();
        assert_eq!(p.group("foot,bicycle"), Some(&p.groups[1]));
        assert_eq!(p.group("foot"), None);
        assert_eq!(p.group("bicycle,foot,safe"), Some(&p.groups[1]));
    }

    #[test]
    fn every_damage_is_refused() {
        let bytes = sample().to_bytes();
        for i in 0..bytes.len() {
            assert!(Partition::from_bytes(&bytes[..i]).is_err(), "cut at {i}");
            let mut b = bytes.clone();
            b[i] ^= 1 << (i % 8);
            assert!(Partition::from_bytes(&b).is_err(), "bit of byte {i}");
        }
        let mut longer = bytes.clone();
        longer.push(0);
        assert!(Partition::from_bytes(&longer).is_err());
        let mut other = bytes;
        other[8] = 2;
        let e = Partition::from_bytes(&other).unwrap_err();
        assert!(e.contains("version 2"), "{e}");
    }

    /// Even with a right checksum, what is read is consistent or refused.
    #[test]
    fn damage_under_a_right_checksum() {
        let bytes = sample().to_bytes();
        let body = &bytes[..bytes.len() - 16];
        let mut rng = Rng::new(5);
        let mut refused = 0;
        for i in 0..20_000 {
            let mut b = body.to_vec();
            for _ in 0..1 + i % 3 {
                let at = rng.below(b.len() as u64) as usize;
                b[at] = rng.below(256) as u8;
            }
            match Partition::from_bytes(&sealed(&b)) {
                Err(_) => refused += 1,
                Ok(p) => {
                    for g in &p.groups {
                        assert_eq!(g.tree.validate(g.nodes.len()), Ok(()));
                        assert_eq!(g.base.len(), g.tree.len());
                        let mut ids = g.nodes.clone();
                        ids.sort_unstable();
                        ids.dedup();
                        assert_eq!(ids.len(), g.nodes.len());
                    }
                }
            }
        }
        assert!(refused > 2_000, "{refused}");
    }

    #[test]
    fn cells_that_cut_a_subtree_are_refused() {
        for cells in [vec![(0, 1)], vec![(2, 7)], vec![(3, 8), (8, 9)]] {
            let mut p = sample();
            p.groups[0].cells = cells;
            let e = Partition::from_bytes(&p.to_bytes()).unwrap_err();
            assert!(e.contains("whole subtrees"), "{e}");
        }
    }
}
