//! Flat section container, shared by the graph and CCH file formats.
//!
//! A file is a header, a section table, and the section payloads. All
//! integers are little-endian. Every payload starts at a multiple of 64
//! bytes from the start of the file, so a page-aligned mmap (or any buffer
//! aligned to 64) gives aligned arrays that can be used in place.
//!
//! ```text
//! offset  size  field
//!      0     8  magic            format-specific, e.g. "OSMGRAPH"
//!      8     4  version          u32, format-specific
//!     12     4  section_count    u32
//!     16     8  file_len         u64, total length in bytes (detects truncation)
//!     24     8  reserved         zero
//!     32  48*k  section table, one entry per section:
//!               +0  name     [u8; 24]  ASCII, NUL-padded, unique in the file
//!               +24 dtype    u32       1 = u8, 4 = u32, 5 = i32, 6 = f32, 7 = f64, 8 = u64
//!               +28 reserved u32       zero
//!               +32 offset   u64       byte offset of the payload, multiple of 64
//!               +40 count    u64       number of elements (not bytes)
//!   ...         payloads, zero padding between them
//! ```
//!
//! Readers ignore sections they do not know, so formats can grow by adding
//! sections. Producers in other languages (the OCaml columnar pipeline) only
//! need to write this header, the table, and raw little-endian arrays.

use crate::Error;
use alloc::borrow::Cow;
use alloc::string::String;
use alloc::vec::Vec;

/// Payload alignment in bytes.
pub const ALIGN: usize = 64;
/// Header length in bytes.
pub const HEADER_LEN: usize = 32;
/// Section table entry length in bytes.
pub const ENTRY_LEN: usize = 48;
/// Maximum section name length in bytes.
pub const NAME_LEN: usize = 24;

/// Element type of a section.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DType {
    /// `u8`
    U8,
    /// `u32`, little-endian
    U32,
    /// `i32`, little-endian
    I32,
    /// `f32`, little-endian
    F32,
    /// `f64`, little-endian
    F64,
    /// `u64`, little-endian
    U64,
}

impl DType {
    /// Code stored in the section table.
    pub fn code(self) -> u32 {
        match self {
            DType::U8 => 1,
            DType::U32 => 4,
            DType::I32 => 5,
            DType::F32 => 6,
            DType::F64 => 7,
            DType::U64 => 8,
        }
    }
    fn from_code(c: u32) -> Option<DType> {
        match c {
            1 => Some(DType::U8),
            4 => Some(DType::U32),
            5 => Some(DType::I32),
            6 => Some(DType::F32),
            7 => Some(DType::F64),
            8 => Some(DType::U64),
            _ => None,
        }
    }
    /// Element size in bytes.
    pub fn size(self) -> usize {
        match self {
            DType::U8 => 1,
            DType::U32 | DType::I32 | DType::F32 => 4,
            DType::F64 | DType::U64 => 8,
        }
    }
}

/// One section of a parsed container.
#[derive(Clone, Copy, Debug)]
pub struct Section<'a> {
    /// Section name.
    pub name: &'a str,
    /// Element type.
    pub dtype: DType,
    /// Number of elements.
    pub count: usize,
    /// Raw payload, `count * dtype.size()` bytes.
    pub bytes: &'a [u8],
}

/// A parsed container: the section table, borrowing the file bytes.
#[derive(Debug)]
pub struct Container<'a> {
    sections: Vec<Section<'a>>,
}

fn le_u32(b: &[u8], at: usize) -> u32 {
    u32::from_le_bytes([b[at], b[at + 1], b[at + 2], b[at + 3]])
}

fn le_u64(b: &[u8], at: usize) -> u64 {
    let mut a = [0u8; 8];
    a.copy_from_slice(&b[at..at + 8]);
    u64::from_le_bytes(a)
}

impl<'a> Container<'a> {
    /// Parses and checks the header and section table. Payload bounds are
    /// checked here; payload contents are the caller's business.
    pub fn parse(bytes: &'a [u8], magic: &[u8; 8], version: u32) -> Result<Self, Error> {
        if bytes.len() < HEADER_LEN {
            return Err(if bytes.len() >= 8 && &bytes[..8] != magic {
                Error::BadMagic
            } else {
                Error::Truncated
            });
        }
        if &bytes[..8] != magic {
            return Err(Error::BadMagic);
        }
        let v = le_u32(bytes, 8);
        if v != version {
            return Err(Error::BadVersion(v));
        }
        let count = le_u32(bytes, 12) as u64;
        let file_len = le_u64(bytes, 16);
        let len = bytes.len() as u64;
        if file_len > len {
            return Err(Error::Truncated);
        }
        if file_len < len {
            return Err(Error::BadContainer("trailing bytes after file_len"));
        }
        let table_end = (HEADER_LEN as u64)
            .checked_add(
                count
                    .checked_mul(ENTRY_LEN as u64)
                    .ok_or(Error::Truncated)?,
            )
            .ok_or(Error::Truncated)?;
        if table_end > len {
            return Err(Error::Truncated);
        }
        let mut sections: Vec<Section<'a>> = Vec::with_capacity(count as usize);
        for i in 0..count as usize {
            let e = HEADER_LEN + i * ENTRY_LEN;
            let raw_name = &bytes[e..e + NAME_LEN];
            let name_len = raw_name.iter().position(|&c| c == 0).unwrap_or(NAME_LEN);
            if name_len == 0 || raw_name[name_len..].iter().any(|&c| c != 0) {
                return Err(Error::BadContainer("section name"));
            }
            let name = core::str::from_utf8(&raw_name[..name_len])
                .map_err(|_| Error::BadContainer("section name"))?;
            if !name.is_ascii() {
                return Err(Error::BadContainer("section name"));
            }
            let dtype = DType::from_code(le_u32(bytes, e + 24))
                .ok_or(Error::BadContainer("section dtype"))?;
            let offset = le_u64(bytes, e + 32);
            let n = le_u64(bytes, e + 40);
            if !offset.is_multiple_of(ALIGN as u64) || offset < table_end {
                return Err(Error::BadContainer("section offset"));
            }
            let size = n.checked_mul(dtype.size() as u64).ok_or(Error::Truncated)?;
            let end = offset.checked_add(size).ok_or(Error::Truncated)?;
            if end > len {
                return Err(Error::Truncated);
            }
            if sections.iter().any(|s| s.name == name) {
                return Err(Error::BadContainer("duplicate section name"));
            }
            // Bounds were checked in u64 against bytes.len(), so these fit usize.
            sections.push(Section {
                name,
                dtype,
                count: n as usize,
                bytes: &bytes[offset as usize..end as usize],
            });
        }
        Ok(Container { sections })
    }

    /// All sections, in table order.
    pub fn sections(&self) -> &[Section<'a>] {
        &self.sections
    }

    /// Section by name.
    pub fn get(&self, name: &str) -> Option<&Section<'a>> {
        self.sections.iter().find(|s| s.name == name)
    }

    fn typed(
        &self,
        name: &'static str,
        dtype: DType,
        len: Option<usize>,
    ) -> Result<&'a [u8], Error> {
        let s = self.get(name).ok_or(Error::MissingSection(name))?;
        if s.dtype != dtype || len.is_some_and(|l| l != s.count) {
            return Err(Error::BadSection(name));
        }
        Ok(s.bytes)
    }

    /// Required `u32` section, optionally of an exact length.
    pub fn u32s(&self, name: &'static str, len: Option<usize>) -> Result<Cow<'a, [u32]>, Error> {
        self.typed(name, DType::U32, len).map(u32_view)
    }

    /// Required `i32` section, optionally of an exact length.
    pub fn i32s(&self, name: &'static str, len: Option<usize>) -> Result<Cow<'a, [i32]>, Error> {
        self.typed(name, DType::I32, len).map(i32_view)
    }

    /// Required `u8` section, optionally of an exact length.
    pub fn u8s(&self, name: &'static str, len: Option<usize>) -> Result<&'a [u8], Error> {
        self.typed(name, DType::U8, len)
    }

    /// Required `f32` section, optionally of an exact length.
    pub fn f32s(&self, name: &'static str, len: Option<usize>) -> Result<Cow<'a, [f32]>, Error> {
        self.typed(name, DType::F32, len).map(f32_view)
    }

    /// Required `f64` section, optionally of an exact length.
    pub fn f64s(&self, name: &'static str, len: Option<usize>) -> Result<Cow<'a, [f64]>, Error> {
        self.typed(name, DType::F64, len).map(f64_view)
    }

    /// Required `u64` section, optionally of an exact length.
    pub fn u64s(&self, name: &'static str, len: Option<usize>) -> Result<Cow<'a, [u64]>, Error> {
        self.typed(name, DType::U64, len).map(u64_view)
    }
}

/// Views little-endian bytes as `u32`s: borrowed when the bytes are 4-aligned
/// and the target is little-endian, copied otherwise.
pub fn u32_view(bytes: &[u8]) -> Cow<'_, [u32]> {
    debug_assert!(bytes.len().is_multiple_of(4));
    #[cfg(target_endian = "little")]
    {
        // SAFETY: `u32` has no invalid bit patterns and no padding, so any
        // 4 aligned bytes are a valid `u32`; `align_to` only puts correctly
        // aligned, in-bounds elements in the middle slice, and the result
        // borrows `bytes` with the same lifetime. The values are the
        // little-endian encoding because the target is little-endian.
        let (pre, mid, post) = unsafe { bytes.align_to::<u32>() };
        if pre.is_empty() && post.is_empty() {
            return Cow::Borrowed(mid);
        }
    }
    Cow::Owned(
        bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|c| u32::from_le_bytes(*c))
            .collect(),
    )
}

/// Same as [`u32_view`] for `i32`.
pub fn i32_view(bytes: &[u8]) -> Cow<'_, [i32]> {
    debug_assert!(bytes.len().is_multiple_of(4));
    #[cfg(target_endian = "little")]
    {
        // SAFETY: as in `u32_view`; `i32` has no invalid bit patterns either.
        let (pre, mid, post) = unsafe { bytes.align_to::<i32>() };
        if pre.is_empty() && post.is_empty() {
            return Cow::Borrowed(mid);
        }
    }
    Cow::Owned(
        bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|c| i32::from_le_bytes(*c))
            .collect(),
    )
}

/// Same as [`u32_view`] for `f32` (any bit pattern is a valid `f32`).
pub fn f32_view(bytes: &[u8]) -> Cow<'_, [f32]> {
    debug_assert!(bytes.len().is_multiple_of(4));
    #[cfg(target_endian = "little")]
    {
        // SAFETY: as in `u32_view`; every bit pattern is a valid `f32`.
        let (pre, mid, post) = unsafe { bytes.align_to::<f32>() };
        if pre.is_empty() && post.is_empty() {
            return Cow::Borrowed(mid);
        }
    }
    Cow::Owned(
        bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|c| f32::from_le_bytes(*c))
            .collect(),
    )
}

/// Same as [`u32_view`] for `f64` (borrowed when 8-aligned).
pub fn f64_view(bytes: &[u8]) -> Cow<'_, [f64]> {
    debug_assert!(bytes.len().is_multiple_of(8));
    #[cfg(target_endian = "little")]
    {
        // SAFETY: as in `u32_view`; every bit pattern is a valid `f64`.
        let (pre, mid, post) = unsafe { bytes.align_to::<f64>() };
        if pre.is_empty() && post.is_empty() {
            return Cow::Borrowed(mid);
        }
    }
    Cow::Owned(
        bytes
            .as_chunks::<8>()
            .0
            .iter()
            .map(|c| f64::from_le_bytes(*c))
            .collect(),
    )
}

/// Same as [`u32_view`] for `u64` (borrowed when 8-aligned).
pub fn u64_view(bytes: &[u8]) -> Cow<'_, [u64]> {
    debug_assert!(bytes.len().is_multiple_of(8));
    #[cfg(target_endian = "little")]
    {
        // SAFETY: as in `u32_view`; every bit pattern is a valid `u64`.
        let (pre, mid, post) = unsafe { bytes.align_to::<u64>() };
        if pre.is_empty() && post.is_empty() {
            return Cow::Borrowed(mid);
        }
    }
    Cow::Owned(
        bytes
            .as_chunks::<8>()
            .0
            .iter()
            .map(|c| u64::from_le_bytes(*c))
            .collect(),
    )
}

/// Builds a container in memory.
pub struct Writer {
    magic: [u8; 8],
    version: u32,
    sections: Vec<(String, DType, usize, Vec<u8>)>,
}

impl Writer {
    /// New, empty container.
    pub fn new(magic: &[u8; 8], version: u32) -> Self {
        Writer {
            magic: *magic,
            version,
            sections: Vec::new(),
        }
    }

    fn add(&mut self, name: &str, dtype: DType, count: usize, bytes: Vec<u8>) {
        assert!(
            !name.is_empty() && name.len() <= NAME_LEN && name.is_ascii() && !name.contains('\0'),
            "bad section name {name:?}"
        );
        assert!(
            self.sections.iter().all(|s| s.0 != name),
            "duplicate section {name:?}"
        );
        self.sections
            .push((String::from(name), dtype, count, bytes));
    }

    /// Adds a `u32` section.
    pub fn u32s(&mut self, name: &str, data: &[u32]) -> &mut Self {
        self.add(
            name,
            DType::U32,
            data.len(),
            data.iter().flat_map(|x| x.to_le_bytes()).collect(),
        );
        self
    }

    /// Adds an `i32` section.
    pub fn i32s(&mut self, name: &str, data: &[i32]) -> &mut Self {
        self.add(
            name,
            DType::I32,
            data.len(),
            data.iter().flat_map(|x| x.to_le_bytes()).collect(),
        );
        self
    }

    /// Adds an `f32` section.
    pub fn f32s(&mut self, name: &str, data: &[f32]) -> &mut Self {
        self.add(
            name,
            DType::F32,
            data.len(),
            data.iter().flat_map(|x| x.to_le_bytes()).collect(),
        );
        self
    }

    /// Adds an `f64` section.
    pub fn f64s(&mut self, name: &str, data: &[f64]) -> &mut Self {
        self.add(
            name,
            DType::F64,
            data.len(),
            data.iter().flat_map(|x| x.to_le_bytes()).collect(),
        );
        self
    }

    /// Adds a `u64` section.
    pub fn u64s(&mut self, name: &str, data: &[u64]) -> &mut Self {
        self.add(
            name,
            DType::U64,
            data.len(),
            data.iter().flat_map(|x| x.to_le_bytes()).collect(),
        );
        self
    }

    /// Adds a `u8` section.
    pub fn u8s(&mut self, name: &str, data: &[u8]) -> &mut Self {
        self.add(name, DType::U8, data.len(), data.to_vec());
        self
    }

    /// Adds a pre-encoded section verbatim (for copying sections between containers).
    pub fn raw(&mut self, name: &str, dtype: DType, count: usize, bytes: &[u8]) -> &mut Self {
        assert_eq!(bytes.len(), count * dtype.size(), "raw section length");
        self.add(name, dtype, count, bytes.to_vec());
        self
    }

    /// Serialises the container.
    pub fn finish(&self) -> Vec<u8> {
        let align = |x: usize| x.div_ceil(ALIGN) * ALIGN;
        let table_end = HEADER_LEN + ENTRY_LEN * self.sections.len();
        let mut offsets = Vec::with_capacity(self.sections.len());
        let mut pos = align(table_end);
        for s in &self.sections {
            offsets.push(pos);
            pos = align(pos + s.3.len());
        }
        // The last payload need not be padded.
        let file_len = match self.sections.last() {
            Some(s) => offsets[offsets.len() - 1] + s.3.len(),
            None => table_end,
        };
        let mut out = Vec::with_capacity(file_len);
        out.extend_from_slice(&self.magic);
        out.extend_from_slice(&self.version.to_le_bytes());
        out.extend_from_slice(&(self.sections.len() as u32).to_le_bytes());
        out.extend_from_slice(&(file_len as u64).to_le_bytes());
        out.extend_from_slice(&[0u8; 8]);
        for (s, &off) in self.sections.iter().zip(&offsets) {
            let mut name = [0u8; NAME_LEN];
            name[..s.0.len()].copy_from_slice(s.0.as_bytes());
            out.extend_from_slice(&name);
            out.extend_from_slice(&s.1.code().to_le_bytes());
            out.extend_from_slice(&[0u8; 4]);
            out.extend_from_slice(&(off as u64).to_le_bytes());
            out.extend_from_slice(&(s.2 as u64).to_le_bytes());
        }
        for (s, &off) in self.sections.iter().zip(&offsets) {
            out.resize(off, 0);
            out.extend_from_slice(&s.3);
        }
        debug_assert_eq!(out.len(), file_len);
        out
    }
}
