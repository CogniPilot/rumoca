// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate the convex parameter ABI before staging the cubin for replay.

use super::{Parameters, code};
use anyhow::{Context, Result, bail, ensure};
use std::{fs, path::Path};

const FRAMED: &str = "SonicConvexPairContactsFramed";
const LEGACY: &str = "SonicConvexPairContacts";
fn check_layout(kernel: &str, layout: &Parameters, replay: bool) -> Result<()> {
    // Both versions take 21 device pointers and four u32s. The framed
    // entry additionally takes the address of its caller-owned scratch.
    let (count, bytes) = match kernel {
        FRAMED => (26, 192),
        LEGACY if replay => (25, 184),
        LEGACY => bail!("legacy {LEGACY} is only allowed for explicit replay"),
        _ => bail!("unrecognized convex narrowphase ABI {kernel}"),
    };
    ensure!(
        layout.descriptors.len() == count && layout.bank_bytes == bytes,
        "unexpected {kernel} CUDA parameter layout"
    );
    let mut offset = 0;
    for (index, descriptor) in layout.descriptors.iter().enumerate() {
        ensure!(
            u16::from_le_bytes([descriptor[6], descriptor[7]]) == offset,
            "unexpected {kernel} parameter offset at ordinal {index}"
        );
        offset += if (21..25).contains(&index) { 4 } else { 8 };
    }
    Ok(())
}

pub(in super::super) fn check(path: &Path, replay: bool) -> Result<()> {
    let image = fs::read(path).with_context(|| format!("read {}", path.display()))?;
    let entry = code(&image, None).with_context(|| format!("inspect {}", path.display()))?;
    check_layout(entry.kernel, &entry.parameters, replay)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn legacy_layout_requires_explicit_replay_and_framed_requires_extra_pointer() {
        let mut layout = Parameters {
            bank_offset: 0x160,
            bank_bytes: 184,
            descriptors: (0..21u16)
                .map(|i| 8 * i)
                .chain([168, 172, 176, 180])
                .map(|offset| {
                    let mut descriptor = [0; 12];
                    descriptor[6..8].copy_from_slice(&offset.to_le_bytes());
                    descriptor
                })
                .collect(),
        };
        assert!(check_layout(LEGACY, &layout, true).is_ok());
        assert!(check_layout(LEGACY, &layout, false).is_err());
        assert!(check_layout(FRAMED, &layout, true).is_err());
        assert!(check_layout("other", &layout, true).is_err());
        layout.bank_bytes = 192;
        layout.descriptors.push([0; 12]);
        assert!(check_layout(FRAMED, &layout, false).is_err());
        layout.descriptors[25][6] = 184;
        assert!(check_layout(FRAMED, &layout, false).is_ok());
        assert!(check_layout(FRAMED, &layout, true).is_ok());
    }
}
