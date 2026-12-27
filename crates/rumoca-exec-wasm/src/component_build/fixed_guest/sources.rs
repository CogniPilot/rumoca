//! The issuer retains the same immutable, ordered inputs for materialization,
//! cache identity and interface validation. Inflate once, on first use.

use std::sync::LazyLock;

include!(concat!(env!("OUT_DIR"), "/fixed_guest_sources.rs"));

pub(super) type Source = (&'static str, &'static [u8]);

static CONTENTS: LazyLock<Result<Box<[u8]>, String>> = LazyLock::new(|| {
    let packed = include_bytes!(concat!(env!("OUT_DIR"), "/fixed_guest_sources.zlib"));
    unpack(packed, SOURCE_LEN)
});

static INVENTORY: LazyLock<Result<Vec<Source>, String>> = LazyLock::new(|| {
    let bytes = CONTENTS.as_deref().map_err(Clone::clone)?;
    split_files(bytes, SOURCE_FILES)
});

pub(super) fn inventory() -> Result<&'static [Source], String> {
    INVENTORY.as_deref().map_err(Clone::clone)
}

fn unpack(packed: &[u8], len: usize) -> Result<Box<[u8]>, String> {
    let mut bytes = vec![0; len].into_boxed_slice();
    let written = miniz_oxide::inflate::decompress_slice_iter_to_slice(
        &mut bytes,
        std::iter::once(packed),
        true,
        false,
    )
    .map_err(|status| format!("invalid fixed guest source stream: {status:?}"))?;
    if written != len {
        return Err(format!(
            "fixed guest source has {written} bytes, expected {len}"
        ));
    }
    Ok(bytes)
}

fn split_files(
    mut bytes: &'static [u8],
    files: &[(&'static str, usize)],
) -> Result<Vec<Source>, String> {
    let mut inventory = Vec::with_capacity(files.len());
    for &(path, len) in files {
        let (data, rest) = bytes
            .split_at_checked(len)
            .ok_or_else(|| format!("truncated fixed guest source {path}"))?;
        inventory.push((path, data));
        bytes = rest;
    }
    if !bytes.is_empty() {
        return Err("unaccounted bytes in fixed guest sources".into());
    }
    Ok(inventory)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    #[test]
    fn captured_sources_retain_canonical_paths_and_bytes() {
        let files = inventory().unwrap();
        assert!(
            files
                .windows(2)
                .all(|pair| Path::new(pair[0].0) < Path::new(pair[1].0))
        );
        for (path, expected) in [
            (
                "Cargo.lock",
                include_bytes!("../../../../../Cargo.lock").as_slice(),
            ),
            (
                "crates/rumoca-exec-wasm/src/component_build/fixed_guest/sources.rs",
                include_bytes!("sources.rs").as_slice(),
            ),
        ] {
            let index = files
                .binary_search_by(|(name, _)| Path::new(name).cmp(Path::new(path)))
                .unwrap();
            assert_eq!(files[index].1, expected);
        }
    }

    #[test]
    fn invalid_source_sizes_and_damaged_streams_are_rejected() {
        let packed = miniz_oxide::deflate::compress_to_vec_zlib(b"abc", 1);
        assert_eq!(&*unpack(&packed, 3).unwrap(), b"abc");
        assert!(unpack(&packed, 4).is_err());
        assert!(unpack(&packed, 2).is_err());
        assert!(unpack(&packed[..packed.len() - 1], 3).is_err());
        assert!(split_files(b"abc", &[("first", 2)]).is_err());
        assert!(split_files(b"abc", &[("first", 4)]).is_err());
    }
}
