// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Match the reference trainer's initial checkpoint against a captured
//! learner window. The capture packs the encoder before the decoder.
use super::{check, fields, hash, parameters};
use crate::benchmark_cmd::numpy::{Format, read_field};
use anyhow::{Result, ensure};
use std::{fs, path::Path};
use zip::ZipArchive;

const NETWORKS: [(&str, &[usize]); 2] = [
    ("enc", &[8, 2048, 1024, 512, 256, 32]),
    ("dec", &[962, 2048, 1024, 512, 256, 29]),
];

pub(super) fn count() -> u64 {
    NETWORKS.iter().map(|(_, widths)| parameters(widths)).sum()
}

pub(in crate::benchmark_cmd::nabla) fn verify(
    capture: &Path,
    reference: &Path,
    worlds: u32,
    seed: u32,
    gpu: &str,
) -> Result<()> {
    ensure!(
        check(capture, worlds)? == (64, seed, true, true),
        "expected a 64-decision policy update window with the reference seed"
    );
    let stamp = fields(
        &fs::read_to_string(capture.join("provenance.tsv"))?,
        "key\tvalue",
    )?;
    ensure!(
        stamp.get("gpu.name").map(String::as_str) == Some(gpu),
        "different GPU models for captured window and reference trainer"
    );
    let path = capture.join("actor_weights.bin");
    let mut archive = ZipArchive::new(fs::File::open(reference.join("ckpt/actor_000000.npz"))?)?;
    compare(&mut archive, &fs::read(&path)?, &NETWORKS)?;
    println!(
        "Matched {} initial actor parameters bitwise, SHA-256 {}",
        count(),
        hash(&path)?
    );
    Ok(())
}

fn compare(
    archive: &mut ZipArchive<fs::File>,
    mut packed: &[u8],
    networks: &[(&str, &[usize])],
) -> Result<()> {
    let mut tensors = 0;
    for &(network, widths) in networks {
        for (layer, pair) in widths.windows(2).enumerate() {
            for (index, shape) in [pair, &pair[1..]].into_iter().enumerate() {
                let name = format!("actor/['{network}'][{layer}][{index}]");
                let value = read_field(archive, &name, Format::F32, shape)?;
                ensure!(
                    packed.starts_with(&value),
                    "initial actor differs at {name}"
                );
                packed = &packed[value.len()..];
                tensors += 1;
            }
        }
    }
    let members = archive
        .file_names()
        .filter(|n| n.starts_with("actor/"))
        .count();
    ensure!(
        packed.is_empty() && members == tensors,
        "unexpected actor parameters"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::benchmark_cmd::numpy::put;
    use zip::ZipWriter;

    #[test]
    fn match_in_network_order_and_reject_wrong_values_shapes_and_extra_weights() -> Result<()> {
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        for (network, start) in [("dec", 3u32), ("enc", 1u32)] {
            let prefix = format!("actor/['{network}'][0]");
            put(
                &mut writer,
                &format!("{prefix}[0]"),
                "<f4",
                "1, 1",
                &start.to_le_bytes(),
            )?;
            put(
                &mut writer,
                &format!("{prefix}[1]"),
                "<f4",
                "1,",
                &(start + 1).to_le_bytes(),
            )?;
        }
        let mut archive = ZipArchive::new(writer.finish()?)?;
        let layers: [(&str, &[usize]); 2] = [("enc", &[1, 1]), ("dec", &[1, 1])];
        let mut packed: Vec<_> = (1u32..=4).flat_map(u32::to_le_bytes).collect();
        compare(&mut archive, &packed, &layers)?;
        assert!(compare(&mut archive, &packed[..8], &layers[..1]).is_err());
        assert!(compare(&mut archive, &packed, &[("enc", &[2, 1])]).is_err());
        packed[15] ^= 1;
        assert!(compare(&mut archive, &packed, &layers).is_err());
        Ok(())
    }
}
