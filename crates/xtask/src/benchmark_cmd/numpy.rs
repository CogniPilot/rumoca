// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read the exact C-order NumPy fields in pinned benchmark archives.
use anyhow::{Context, Result, ensure};
#[cfg(test)]
use std::io::Write;
use std::{fs, io::Read};
use zip::ZipArchive;
#[cfg(test)]
use zip::{ZipWriter, write::SimpleFileOptions};

#[derive(Clone, Copy)]
pub(super) enum Format {
    Bool,
    F32,
    I32,
    WideI32,
    U64,
    F64,
    I64,
}

impl Format {
    fn numpy(self) -> (&'static str, usize) {
        match self {
            Self::Bool => ("|b1", 1),
            Self::F32 => ("<f4", 4),
            Self::I32 | Self::WideI32 => ("<i4", 4),
            Self::U64 => ("<u8", 8),
            Self::F64 => ("<f8", 8),
            Self::I64 => ("<i8", 8),
        }
    }
}

pub(super) fn read_field(
    zip: &mut ZipArchive<fs::File>,
    name: &str,
    format: Format,
    shape: &[usize],
) -> Result<Vec<u8>> {
    let mut entry = zip
        .by_name(&format!("{name}.npy"))
        .with_context(|| format!("missing field {name}"))?;
    let (descr, width) = format.numpy();
    let mut prefix = [0; 10];
    entry.read_exact(&mut prefix)?;
    ensure!(
        &prefix[..8] == b"\x93NUMPY\x01\x00",
        "unexpected NumPy format for {name}"
    );
    let header_size = usize::from(u16::from_le_bytes([prefix[8], prefix[9]]));
    let mut header = vec![0; header_size];
    entry.read_exact(&mut header)?;
    let tuple = shape
        .iter()
        .map(usize::to_string)
        .collect::<Vec<_>>()
        .join(", ");
    let comma = if shape.len() == 1 { "," } else { "" };
    let expected =
        format!("{{'descr': '{descr}', 'fortran_order': False, 'shape': ({tuple}{comma}), }}");
    ensure!(
        std::str::from_utf8(&header)?.trim() == expected,
        "unexpected shape or storage for {name}"
    );
    let mut payload = vec![0; shape.iter().product::<usize>() * width];
    entry.read_exact(&mut payload)?;
    ensure!(entry.read(&mut [0])? == 0, "extra data in {name}");
    if matches!(format, Format::WideI32) {
        payload = payload
            .as_chunks::<4>()
            .0
            .iter()
            .flat_map(|&word| i64::from(i32::from_le_bytes(word)).to_le_bytes())
            .collect();
    }
    Ok(payload)
}

#[cfg(test)]
pub(super) fn put(
    writer: &mut ZipWriter<fs::File>,
    key: &str,
    storage: &str,
    shape: &str,
    bytes: &[u8],
) -> Result<()> {
    writer.start_file(format!("{key}.npy"), SimpleFileOptions::default())?;
    let header =
        format!("{{'descr': '{storage}', 'fortran_order': False, 'shape': ({shape}), }}\n");
    writer.write_all(b"\x93NUMPY\x01\x00")?;
    writer.write_all(&u16::try_from(header.len())?.to_le_bytes())?;
    writer.write_all(header.as_bytes())?;
    writer.write_all(bytes)?;
    Ok(())
}
