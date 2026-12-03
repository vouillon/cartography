//! The decoder against the OCaml one (`Tri_codec.decode`), on whole maps:
//! for every reference dump `<name>.ref.bin` in `$TRICODEC_REFERENCE_DIR`
//! (written by `test/render/dump_decoded.exe web/data/<name>.map OUT`),
//! decodes every listed chunk of `<name>.chunks` (in `$TRICODEC_DATA_DIR`,
//! default `../web/data`) and compares the indices exactly, and checks that
//! the manifest's other chunks have no coded triangles. Skipped (not
//! failed) when no dump is found.

mod common;

use common::*;
use tricodec::container::{Container, DType};
use tricodec::{Chunk, Error};

/// `(offset, length)` of every chunk of a manifest.
fn manifest_chunks(map: &[u8]) -> Vec<(usize, usize)> {
    let c = Container::parse(map, b"OSMMAP\0\0", 1).expect("manifest");
    let s = c.section(b"chunks", DType::F64).expect("chunks section");
    let f = |i: usize| f64::from_le_bytes(s.bytes[8 * i..8 * i + 8].try_into().unwrap());
    (0..s.count / 8).map(|k| (f(8 * k) as usize, f(8 * k + 1) as usize)).collect()
}

#[test]
fn against_ocaml() {
    let dumps = dumps();
    if dumps.is_empty() {
        println!("SKIP differential: no <name>.ref.bin in $TRICODEC_REFERENCE_DIR");
        return;
    }
    for (name, path) in dumps {
        let data_path = data_dir().join(format!("{name}.chunks"));
        let Ok(data) = std::fs::read(&data_path) else {
            println!("SKIP {name}: no data file {}", data_path.display());
            continue;
        };
        let dump = std::fs::read(&path).unwrap();
        let u32_at = |i: usize| u32::from_le_bytes(dump[4 * i..4 * i + 4].try_into().unwrap());
        let (mut chunks, mut indices, mut wide) = (0usize, 0usize, 0usize);
        let mut listed = std::collections::HashSet::new();
        let mut i = 0;
        while 4 * i < dump.len() {
            let (k, off, len, n) = (u32_at(i), u32_at(i + 1) as usize, u32_at(i + 2) as usize, u32_at(i + 3) as usize);
            let reference = &dump[4 * (i + 4)..4 * (i + 4 + n)];
            i += 4 + n;
            let bytes = &data[off..off + len];
            let mine = decode_u32s(bytes).unwrap_or_else(|e| panic!("{name}: chunk {k}: {e:?}"));
            assert_eq!(mine.len(), n, "{name}: chunk {k}: index count");
            let same = mine.iter().zip(reference.chunks_exact(4)).all(|(&a, b)| a.to_le_bytes() == b);
            assert!(same, "{name}: chunk {k}: indices differ from the OCaml decoder's");
            if Chunk::parse(bytes).unwrap().wide() {
                wide += 1;
            }
            listed.insert(k as usize);
            chunks += 1;
            indices += n;
        }
        assert!(chunks > 0, "{name}: no chunk in the dump");
        // The manifest's other chunks: no coded triangles.
        let mut others = 0;
        if let Ok(map) = std::fs::read(data_dir().join(format!("{name}.map"))) {
            for (k, (off, len)) in manifest_chunks(&map).into_iter().enumerate() {
                if !listed.contains(&k) {
                    assert_eq!(decode_u32s(&data[off..off + len]).err(), Some(Error::NoCoded), "{name}: chunk {k}");
                    others += 1;
                }
            }
        }
        println!(
            "{name}: {chunks} chunks ({wide} with u32 indices), {indices} indices ({} triangles): \
             all equal to the OCaml decoder's; {others} other chunks without coded triangles",
            indices / 3
        );
    }
}
