//! The section container of the map files (`osm/render/format/container.mli`,
//! the same layout as `routing-rs/cch/src/flat.rs` with more element types),
//! read in place: only what the decoder needs (the header, the section table,
//! finding a section by name and type). No copy, no allocation.
//!
//! ```text
//! offset  size  field
//!      0     8  magic            format-specific, e.g. "OSMCHUNK"
//!      8     4  version          u32, format-specific
//!     12     4  section_count    u32
//!     16     8  file_len         u64, total length in bytes (detects truncation)
//!     24     8  reserved         zero
//!     32  48*k  section table, one entry per section:
//!               +0  name     [u8; 24]  ASCII, NUL-padded, unique in the file
//!               +24 dtype    u32       1 = u8, 2 = u16, 4 = u32, 5 = i32,
//!                                      6 = f32, 7 = f64
//!               +28 reserved u32       zero
//!               +32 offset   u64       byte offset of the payload, multiple of 64
//!               +40 count    u64       number of elements (not bytes)
//!   ...         payloads, zero padding between them
//! ```
//!
//! [`Container::parse`] checks what the OCaml reader (`Container.read`)
//! checks, with the same outcome: the magic and version, `file_len` equal to
//! the slice's length, the table within the file, and for every entry a known
//! element type, a payload offset multiple of 64 and a payload within the
//! file. Sizes are computed in `u64` with overflow checks, so no table entry
//! can make a later access go out of the slice.

use crate::Error;

/// Header length in bytes.
pub const HEADER_LEN: usize = 32;
/// Section table entry length in bytes.
pub const ENTRY_LEN: usize = 48;
/// Maximum section name length in bytes.
pub const NAME_LEN: usize = 24;
/// Payload alignment in bytes.
pub const ALIGN: u64 = 64;

/// Element type of a section.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DType {
    /// `u8`
    U8,
    /// `u16`, little-endian
    U16,
    /// `u32`, little-endian
    U32,
    /// `i32`, little-endian
    I32,
    /// `f32`, little-endian
    F32,
    /// `f64`, little-endian
    F64,
}

impl DType {
    /// The type of a code of the section table, if known.
    pub fn of_code(code: u32) -> Option<DType> {
        match code {
            1 => Some(DType::U8),
            2 => Some(DType::U16),
            4 => Some(DType::U32),
            5 => Some(DType::I32),
            6 => Some(DType::F32),
            7 => Some(DType::F64),
            _ => None,
        }
    }

    /// Element size in bytes.
    pub fn size(self) -> usize {
        match self {
            DType::U8 => 1,
            DType::U16 => 2,
            DType::U32 | DType::I32 | DType::F32 => 4,
            DType::F64 => 8,
        }
    }
}

/// A section of a container: its element type and its payload (exactly
/// `count * size` bytes, in the container's slice).
#[derive(Clone, Copy, Debug)]
pub struct Section<'a> {
    /// Element type.
    pub dtype: DType,
    /// Number of elements.
    pub count: usize,
    /// The payload.
    pub bytes: &'a [u8],
}

/// A checked container over a byte slice.
#[derive(Clone, Copy, Debug)]
pub struct Container<'a> {
    bytes: &'a [u8],
    sections: usize,
}

fn u32_at(b: &[u8], at: usize) -> u32 {
    let mut a = [0u8; 4];
    a.copy_from_slice(&b[at..at + 4]);
    u32::from_le_bytes(a)
}

fn u64_at(b: &[u8], at: usize) -> u64 {
    let mut a = [0u8; 8];
    a.copy_from_slice(&b[at..at + 8]);
    u64::from_le_bytes(a)
}

/// The name of a table entry: its bytes up to the first NUL.
fn entry_name(entry: &[u8]) -> &[u8] {
    let raw = &entry[..NAME_LEN];
    match raw.iter().position(|&c| c == 0) {
        Some(n) => &raw[..n],
        None => raw,
    }
}

impl<'a> Container<'a> {
    /// Checks the header and the whole section table of `bytes` (the whole
    /// file: `file_len` must be its length). [`Error::Container`] otherwise.
    pub fn parse(bytes: &'a [u8], magic: &[u8; 8], version: u32) -> Result<Container<'a>, Error> {
        if bytes.len() < HEADER_LEN || &bytes[..8] != magic || u32_at(bytes, 8) != version {
            return Err(Error::Container);
        }
        let len = bytes.len() as u64;
        if u64_at(bytes, 16) != len {
            return Err(Error::Container);
        }
        let n = u32_at(bytes, 12) as u64;
        if HEADER_LEN as u64 + n * ENTRY_LEN as u64 > len {
            return Err(Error::Container);
        }
        let n = n as usize;
        for k in 0..n {
            let e = &bytes[HEADER_LEN + k * ENTRY_LEN..][..ENTRY_LEN];
            let dtype = DType::of_code(u32_at(e, 24)).ok_or(Error::Container)?;
            let offset = u64_at(e, 32);
            let count = u64_at(e, 40);
            if offset % ALIGN != 0 {
                return Err(Error::Container);
            }
            let end = count
                .checked_mul(dtype.size() as u64)
                .and_then(|b| b.checked_add(offset))
                .ok_or(Error::Container)?;
            if end > len {
                return Err(Error::Container);
            }
        }
        Ok(Container { bytes, sections: n })
    }

    /// The whole file.
    pub fn bytes(&self) -> &'a [u8] {
        self.bytes
    }

    /// The first section named `name`, if any.
    pub fn find(&self, name: &[u8]) -> Option<Section<'a>> {
        (0..self.sections).find_map(|k| {
            let e = &self.bytes[HEADER_LEN + k * ENTRY_LEN..][..ENTRY_LEN];
            if entry_name(e) != name {
                return None;
            }
            // Checked by `parse`: a known type, a payload within the file.
            let dtype = DType::of_code(u32_at(e, 24))?;
            let offset = u64_at(e, 32) as usize;
            let count = u64_at(e, 40) as usize;
            let bytes = self.bytes.get(offset..offset + count * dtype.size())?;
            Some(Section {
                dtype,
                count,
                bytes,
            })
        })
    }

    /// Section `name`, which must exist and hold elements of type `dtype`.
    /// [`Error::Container`] otherwise.
    pub fn section(&self, name: &[u8], dtype: DType) -> Result<Section<'a>, Error> {
        match self.find(name) {
            Some(s) if s.dtype == dtype => Ok(s),
            _ => Err(Error::Container),
        }
    }
}
