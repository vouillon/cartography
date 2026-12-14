//! Directed graph in CSR form, with coordinates and per-edge attributes.
//!
//! Nodes are `0..n`, edges `0..m`. The out-edges of node `u` are the edge
//! ids `first_out[u]..first_out[u + 1]`, edge `e` goes to `head[e]`. Edge ids
//! are therefore grouped by tail. Parallel edges and self-loops are allowed.
//!
//! Every edge attribute is a `u32` array of length `m`, indexed by edge id
//! (a metric is one of them: a weight per directed edge, [`crate::INF`]
//! meaning "not traversable").
//!
//! # File format
//!
//! A [`crate::flat`] container with magic `OSMGRAPH`, version 1, and sections:
//!
//! | name          | type | count | content                                   |
//! | :------------ | :--- | :---- | :---------------------------------------- |
//! | `first_out`   | u32  | n + 1 | CSR offsets, `first_out[0] = 0`, `first_out[n] = m`, non-decreasing |
//! | `head`        | u32  | m     | head node of each edge, `< n`             |
//! | `lon`         | i32  | n     | longitude, 1e-7 degrees                   |
//! | `lat`         | i32  | n     | latitude, 1e-7 degrees                    |
//! | `edge:<name>` | u32  | m     | zero or more edge attributes, e.g. `edge:length_dm` |
//!
//! Unknown sections are ignored.

use crate::flat::{Container, Writer};
use crate::{Error, check_first_out};
use alloc::borrow::Cow;
use alloc::string::String;
use alloc::vec::Vec;

/// File magic.
pub const MAGIC: &[u8; 8] = b"OSMGRAPH";
/// File format version.
pub const VERSION: u32 = 1;
/// Prefix of edge attribute section names.
pub const ATTR_PREFIX: &str = "edge:";

/// A directed graph. Arrays are borrowed from file bytes when possible.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Graph<'a> {
    /// CSR offsets, length n + 1.
    pub first_out: Cow<'a, [u32]>,
    /// Edge heads, length m.
    pub head: Cow<'a, [u32]>,
    /// Longitudes in 1e-7 degrees, length n.
    pub lon: Cow<'a, [i32]>,
    /// Latitudes in 1e-7 degrees, length n.
    pub lat: Cow<'a, [i32]>,
    /// Named edge attributes, each of length m.
    pub attrs: Vec<(String, Cow<'a, [u32]>)>,
}

impl Graph<'static> {
    /// Builds an owned graph from its arrays, checking them.
    pub fn new(
        first_out: Vec<u32>,
        head: Vec<u32>,
        lon: Vec<i32>,
        lat: Vec<i32>,
    ) -> Result<Self, Error> {
        let g = Graph {
            first_out: Cow::Owned(first_out),
            head: Cow::Owned(head),
            lon: Cow::Owned(lon),
            lat: Cow::Owned(lat),
            attrs: Vec::new(),
        };
        g.validate()?;
        Ok(g)
    }

    /// Builds an owned graph from an edge list `(tail, head)`; edge ids
    /// follow the order of a stable sort by tail. Returns the graph and,
    /// for each input edge, its edge id.
    pub fn from_edges(
        n: usize,
        edges: &[(u32, u32)],
        lon: Vec<i32>,
        lat: Vec<i32>,
    ) -> Result<(Self, Vec<u32>), Error> {
        let mut first_out = alloc::vec![0u32; n + 1];
        for &(u, v) in edges {
            if u as usize >= n || v as usize >= n {
                return Err(Error::Invalid("edge endpoint out of range"));
            }
            first_out[u as usize + 1] += 1;
        }
        for i in 0..n {
            first_out[i + 1] += first_out[i];
        }
        let mut next: Vec<u32> = first_out[..n].to_vec();
        let mut head = alloc::vec![0u32; edges.len()];
        let mut id = Vec::with_capacity(edges.len());
        for &(u, v) in edges {
            let e = next[u as usize];
            next[u as usize] += 1;
            head[e as usize] = v;
            id.push(e);
        }
        Ok((Graph::new(first_out, head, lon, lat)?, id))
    }
}

impl<'a> Graph<'a> {
    /// Number of nodes.
    pub fn node_count(&self) -> usize {
        self.first_out.len().saturating_sub(1)
    }

    /// Number of edges.
    pub fn edge_count(&self) -> usize {
        self.head.len()
    }

    /// Edge ids leaving `u`.
    pub fn out_edges(&self, u: u32) -> core::ops::Range<usize> {
        self.first_out[u as usize] as usize..self.first_out[u as usize + 1] as usize
    }

    /// Tail of every edge (the CSR stores only heads).
    pub fn tails(&self) -> Vec<u32> {
        let mut t = Vec::with_capacity(self.edge_count());
        for u in 0..self.node_count() {
            t.extend(core::iter::repeat_n(
                u as u32,
                self.out_edges(u as u32).len(),
            ));
        }
        t
    }

    /// Edge attribute by name (without the `edge:` prefix).
    pub fn attr(&self, name: &str) -> Option<&[u32]> {
        self.attrs
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, a)| &**a)
    }

    /// Adds or replaces an edge attribute.
    pub fn set_attr(&mut self, name: &str, values: Vec<u32>) -> Result<(), Error> {
        if values.len() != self.edge_count() {
            return Err(Error::Invalid("attribute length differs from edge count"));
        }
        if name.is_empty()
            || name.len() + ATTR_PREFIX.len() > crate::flat::NAME_LEN
            || !name.is_ascii()
            || name.contains('\0')
        {
            return Err(Error::Invalid("attribute name"));
        }
        match self.attrs.iter_mut().find(|(n, _)| n == name) {
            Some(slot) => slot.1 = Cow::Owned(values),
            None => self.attrs.push((String::from(name), Cow::Owned(values))),
        }
        Ok(())
    }

    /// Checks the CSR invariants and array lengths.
    pub fn validate(&self) -> Result<(), Error> {
        if self.first_out.is_empty() {
            return Err(Error::BadSection("first_out"));
        }
        let n = self.node_count();
        let m = self.edge_count();
        if n >= u32::MAX as usize || m >= u32::MAX as usize {
            return Err(Error::Invalid("graph too large for u32 ids"));
        }
        check_first_out(&self.first_out, n, m, "first_out")?;
        if self.head.iter().any(|&h| h as usize >= n) {
            return Err(Error::Invalid("head out of range"));
        }
        if self.lon.len() != n {
            return Err(Error::BadSection("lon"));
        }
        if self.lat.len() != n {
            return Err(Error::BadSection("lat"));
        }
        if self.attrs.iter().any(|(_, a)| a.len() != m) {
            return Err(Error::BadSection("edge attribute"));
        }
        Ok(())
    }

    /// Reads a graph file, borrowing arrays from `bytes` where possible.
    pub fn from_bytes(bytes: &'a [u8]) -> Result<Self, Error> {
        let c = Container::parse(bytes, MAGIC, VERSION)?;
        let first_out = c.u32s("first_out", None)?;
        if first_out.is_empty() {
            return Err(Error::BadSection("first_out"));
        }
        let n = first_out.len() - 1;
        let head = c.u32s("head", None)?;
        let lon = c.i32s("lon", Some(n))?;
        let lat = c.i32s("lat", Some(n))?;
        let mut attrs = Vec::new();
        for s in c.sections() {
            if let Some(name) = s.name.strip_prefix(ATTR_PREFIX) {
                if s.dtype != crate::flat::DType::U32 || s.count != head.len() || name.is_empty() {
                    return Err(Error::BadSection("edge attribute"));
                }
                attrs.push((String::from(name), crate::flat::u32_view(s.bytes)));
            }
        }
        let g = Graph {
            first_out,
            head,
            lon,
            lat,
            attrs,
        };
        g.validate()?;
        Ok(g)
    }

    /// Serialises the graph.
    pub fn to_bytes(&self) -> Vec<u8> {
        let mut w = Writer::new(MAGIC, VERSION);
        w.u32s("first_out", &self.first_out)
            .u32s("head", &self.head)
            .i32s("lon", &self.lon)
            .i32s("lat", &self.lat);
        for (name, a) in &self.attrs {
            let mut full = String::from(ATTR_PREFIX);
            full.push_str(name);
            w.u32s(&full, a);
        }
        w.finish()
    }

    /// An owned copy, independent of the file bytes.
    pub fn into_owned(self) -> Graph<'static> {
        Graph {
            first_out: Cow::Owned(self.first_out.into_owned()),
            head: Cow::Owned(self.head.into_owned()),
            lon: Cow::Owned(self.lon.into_owned()),
            lat: Cow::Owned(self.lat.into_owned()),
            attrs: self
                .attrs
                .into_iter()
                .map(|(n, a)| (n, Cow::Owned(a.into_owned())))
                .collect(),
        }
    }
}
