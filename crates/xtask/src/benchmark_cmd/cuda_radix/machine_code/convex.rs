// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bound the compiled per-thread stack separately from the owner's global workspace.

use super::{Parameters, attribute, code};
use anyhow::{Context, Result, bail, ensure};
use object::read::elf::ElfFile64;
use object::{LittleEndian, Object, ObjectSection, ObjectSymbol, SymbolKind};
use std::{fs, path::Path};

const FRAMED: &str = "SonicConvexPairContactsFramed";
const LEGACY: &str = "SonicConvexPairContacts";
const STACK_LIMIT: u32 = 4096;
const EIATTR_FRAME_SIZE: u8 = 0x11;
const EIATTR_MIN_STACK_SIZE: u8 = 0x12;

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

fn stack_sizes(mut info: &[u8], symbol: u32) -> Result<(u32, u32)> {
    let mut frame = None;
    let mut minimum = None;
    while !info.is_empty() {
        let (record, rest) = attribute(info)?;
        info = rest;
        let field = match record.kind {
            EIATTR_FRAME_SIZE => &mut frame,
            EIATTR_MIN_STACK_SIZE => &mut minimum,
            _ => continue,
        };
        ensure!(
            record.format == 4 && record.data.len() == 8,
            "invalid CUDA stack attribute {:#x}",
            record.kind
        );
        let (index, bytes) = record.data.split_at(4);
        if u32::from_le_bytes(index.try_into()?) == symbol {
            ensure!(
                field
                    .replace(u32::from_le_bytes(bytes.try_into()?))
                    .is_none(),
                "duplicate CUDA stack attribute {:#x}",
                record.kind
            );
        }
    }
    Ok((
        frame.context("missing EIATTR_FRAME_SIZE for CUDA entry")?,
        minimum.context("missing EIATTR_MIN_STACK_SIZE for CUDA entry")?,
    ))
}

fn check_stack(info: &[u8], symbol: u32) -> Result<()> {
    let (frame, minimum) = stack_sizes(info, symbol)?;
    ensure!(
        frame <= STACK_LIMIT && minimum <= STACK_LIMIT,
        "{FRAMED} frame {frame} B and minimum stack {minimum} B exceed {STACK_LIMIT} B/thread budget"
    );
    println!("{FRAMED} frame {frame} B, minimum stack {minimum} B, limit {STACK_LIMIT} B/thread");
    Ok(())
}

fn inspect(bytes: &[u8], replay: bool) -> Result<()> {
    let entry = code(bytes, None)?;
    check_layout(entry.kernel, &entry.parameters, replay)?;
    let cubin = ElfFile64::<LittleEndian>::parse(bytes)?;
    let mut symbols = cubin
        .symbols()
        .filter(|s| s.name().ok() == Some(entry.kernel));
    let symbol = symbols.next().context("missing convex entry symbol")?;
    ensure!(
        symbols.next().is_none()
            && symbol.is_global()
            && symbol.is_definition()
            && symbol.kind() == SymbolKind::Text,
        "invalid convex entry symbol"
    );
    if entry.kernel == LEGACY {
        eprintln!(
            "Replaying legacy {LEGACY} without the framed kernel's {STACK_LIMIT} B/thread limit"
        );
        return Ok(());
    }
    let metadata = cubin
        .section_by_name(".nv.info")
        .context("missing .nv.info")?;
    check_stack(metadata.data()?, symbol.index().0.try_into()?)
}

pub(in super::super) fn check(path: &Path, replay: bool) -> Result<()> {
    inspect(&fs::read(path)?, replay).with_context(|| format!("inspect {}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(kind: u8, index: u32, value: u32) -> Vec<u8> {
        let mut bytes = vec![4, kind, 8, 0];
        bytes.extend(index.to_le_bytes());
        bytes.extend(value.to_le_bytes());
        bytes
    }

    #[test]
    fn guard_applies_both_limits_to_the_named_symbol_only() {
        let info = [
            record(0x2f, 33, 128),
            record(EIATTR_FRAME_SIZE, 28, 68080),
            record(EIATTR_FRAME_SIZE, 33, 2256),
            record(EIATTR_MIN_STACK_SIZE, 33, STACK_LIMIT),
        ]
        .concat();
        assert_eq!(stack_sizes(&info, 33).unwrap(), (2256, STACK_LIMIT));
        assert!(check_stack(&info, 33).is_ok());
        assert!(check_stack(&info, 28).is_err());
        for (frame, minimum) in [(4097, 0), (0, 4097)] {
            let over = [
                record(EIATTR_FRAME_SIZE, 33, frame),
                record(EIATTR_MIN_STACK_SIZE, 33, minimum),
            ]
            .concat();
            assert!(check_stack(&over, 33).is_err());
        }
    }

    #[test]
    fn guard_rejects_incomplete_duplicate_and_malformed_metadata() {
        let frame = record(EIATTR_FRAME_SIZE, 33, 0);
        let minimum = record(EIATTR_MIN_STACK_SIZE, 33, 0);
        let valid = [frame.as_slice(), minimum.as_slice()].concat();
        for malformed in [
            frame.as_slice(),
            minimum.as_slice(),
            &valid[..valid.len() - 1],
            &[3, EIATTR_FRAME_SIZE, 0, 0],
            &[4, EIATTR_FRAME_SIZE, 4, 0, 33, 0, 0, 0],
        ] {
            assert!(check_stack(malformed, 33).is_err());
        }
        for extra in [&frame, &minimum] {
            assert!(check_stack(&[valid.as_slice(), extra].concat(), 33).is_err());
        }
    }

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
