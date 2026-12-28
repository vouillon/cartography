//! Streaming writer of the flat container ([`cch::flat`]): the same bytes as
//! [`cch::flat::Writer`], written section by section from borrowed slices.
//! The `Writer` copies every payload into its own buffer and then the whole
//! file into another; for the topology of a country that is twice a file of
//! about two gigabytes, the largest allocation of a build.

use cch::Cch;
use cch::flat::{ALIGN, DType, ENTRY_LEN, HEADER_LEN, NAME_LEN};
use std::io::{self, Write};

/// A section's payload, borrowed.
pub enum Payload<'a> {
    /// `u8`
    U8(&'a [u8]),
    /// `u32`
    U32(&'a [u32]),
}

impl Payload<'_> {
    fn dtype(&self) -> DType {
        match self {
            Payload::U8(_) => DType::U8,
            Payload::U32(_) => DType::U32,
        }
    }
    fn count(&self) -> usize {
        match self {
            Payload::U8(a) => a.len(),
            Payload::U32(a) => a.len(),
        }
    }
    fn byte_len(&self) -> usize {
        match self {
            Payload::U8(a) => a.len(),
            Payload::U32(a) => 4 * a.len(),
        }
    }
    fn write(&self, w: &mut impl Write) -> io::Result<()> {
        match self {
            Payload::U8(a) => w.write_all(a),
            Payload::U32(a) => {
                // Little-endian through a block buffer.
                let mut buf = Vec::with_capacity(1 << 16);
                for chunk in a.chunks(1 << 14) {
                    buf.clear();
                    for x in chunk {
                        buf.extend_from_slice(&x.to_le_bytes());
                    }
                    w.write_all(&buf)?;
                }
                Ok(())
            }
        }
    }
}

/// Writes a container; returns its length in bytes.
pub fn write(
    w: &mut impl Write,
    magic: &[u8; 8],
    version: u32,
    sections: &[(&str, Payload)],
) -> io::Result<usize> {
    let align = |x: usize| x.div_ceil(ALIGN) * ALIGN;
    let table_end = HEADER_LEN + ENTRY_LEN * sections.len();
    let mut offsets = Vec::with_capacity(sections.len());
    let mut end = table_end;
    for (i, (name, p)) in sections.iter().enumerate() {
        assert!(
            !name.is_empty() && name.len() <= NAME_LEN && name.is_ascii() && !name.contains('\0'),
            "bad section name {name:?}"
        );
        assert!(
            !sections[..i].iter().any(|(prev, _)| prev == name),
            "duplicate section name {name:?}"
        );
        let off = align(end);
        offsets.push(off);
        end = off + p.byte_len();
    }
    let file_len = end;
    let mut h = Vec::with_capacity(table_end);
    h.extend_from_slice(magic);
    h.extend_from_slice(&version.to_le_bytes());
    h.extend_from_slice(&(sections.len() as u32).to_le_bytes());
    h.extend_from_slice(&(file_len as u64).to_le_bytes());
    h.extend_from_slice(&[0u8; 8]);
    for ((name, p), &off) in sections.iter().zip(&offsets) {
        let mut n = [0u8; NAME_LEN];
        n[..name.len()].copy_from_slice(name.as_bytes());
        h.extend_from_slice(&n);
        h.extend_from_slice(&p.dtype().code().to_le_bytes());
        h.extend_from_slice(&[0u8; 4]);
        h.extend_from_slice(&(off as u64).to_le_bytes());
        h.extend_from_slice(&(p.count() as u64).to_le_bytes());
    }
    w.write_all(&h)?;
    let mut pos = table_end;
    for ((_, p), &off) in sections.iter().zip(&offsets) {
        w.write_all(&vec![0u8; off - pos])?;
        p.write(w)?;
        pos = off + p.byte_len();
    }
    Ok(file_len)
}

/// Writes a topology: the bytes of [`Cch::to_bytes`].
pub fn write_cch(w: &mut impl Write, c: &Cch) -> io::Result<usize> {
    use Payload::{U8, U32};
    write(
        w,
        cch::topology::MAGIC,
        cch::topology::VERSION,
        &[
            ("order", U32(&c.order)),
            ("rank", U32(&c.rank)),
            ("up_first_out", U32(&c.up_first_out)),
            ("up_head", U32(&c.up_head)),
            ("parent", U32(&c.parent)),
            ("down_first_out", U32(&c.down_first_out)),
            ("down_tail", U32(&c.down_tail)),
            ("down_arc", U32(&c.down_arc)),
            ("edge_arc", U32(&c.edge_arc)),
            ("edge_dir", U8(&c.edge_dir)),
            ("sep_parent", U32(&c.tree.parent)),
            ("sep_begin", U32(&c.tree.begin)),
            ("sep_own_begin", U32(&c.tree.own_begin)),
            ("sep_end", U32(&c.tree.end)),
        ],
    )
}
