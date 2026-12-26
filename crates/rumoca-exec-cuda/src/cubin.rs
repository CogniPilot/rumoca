// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate linked CUDA entry stacks before the driver allocates local memory.

use crate::CudaError;
use object::elf::{EM_CUDA, ET_EXEC, SHF_EXECINSTR};
use object::read::elf::{ElfFile64, FileHeader, SectionHeader};
use object::{
    LittleEndian, Object, ObjectSection, ObjectSymbol, SectionFlags, SymbolFlags, SymbolKind,
};
use std::collections::{BTreeMap, BTreeSet};

const STO_CUDA_ENTRY: u8 = 0x10;
const EIATTR_FRAME_SIZE: u8 = 0x11;
const EIATTR_MIN_STACK_SIZE: u8 = 0x12;
const EIATTR_REGCOUNT: u8 = 0x2f;

#[derive(Debug)]
pub(super) struct StackUsage {
    pub(super) entries: usize,
    pub(super) max_bytes: u32,
    pub(super) largest: String,
}

fn invalid(message: impl ToString) -> CudaError {
    CudaError::InvalidInput {
        operation: "check CUDA cubin stack",
        message: message.to_string(),
    }
}

#[derive(Default)]
struct Function<'a> {
    // Local helpers can have frame records but are not launchable entries.
    entry: Option<&'a str>,
    detached_helper: Option<&'a str>,
    frame: Option<u32>,
    minimum: Option<u32>,
    registers: Option<u32>,
}

type Functions<'a> = BTreeMap<usize, Function<'a>>;

fn entry_name<'a>(
    section: &str,
    symbol: &'a str,
    global: bool,
    weak: bool,
    other: u8,
) -> Result<Option<&'a str>, CudaError> {
    // nvcc also emits weak device helpers inside a kernel section. ELF
    // considers them global, but only kernels carry the CUDA entry flag.
    if !global && other & STO_CUDA_ENTRY != 0 {
        return Err(invalid(format!("local CUDA entry symbol {symbol}")));
    }
    if !global || (weak && other & STO_CUDA_ENTRY == 0) {
        return Ok(None);
    }
    if symbol != section {
        return Err(invalid(format!(
            "unexpected symbol {symbol} in .text.{section}"
        )));
    }
    Ok(Some(symbol))
}

fn functions<'a>(file: &ElfFile64<'a, LittleEndian>) -> Result<Functions<'a>, CudaError> {
    let mut sections = BTreeMap::new();
    let mut names = BTreeSet::new();
    for section in file.sections() {
        if !matches!(section.flags(), SectionFlags::Elf { sh_flags } if sh_flags & u64::from(SHF_EXECINSTR) != 0)
        {
            continue;
        }
        let name = section
            .name()
            .map_err(invalid)?
            .strip_prefix(".text.")
            .filter(|name| !name.is_empty())
            .ok_or_else(|| invalid("unknown CUDA executable section"))?;
        if !names.insert(name) || section.data().map_err(invalid)?.is_empty() {
            return Err(invalid(format!("duplicate or empty CUDA entry {name}")));
        }
        sections.insert(section.index().0, name);
    }
    let mut functions = Functions::new();
    for symbol in file.symbols() {
        if symbol.kind() != SymbolKind::Text || !symbol.is_definition() {
            continue;
        }
        let section = symbol
            .section_index()
            .and_then(|s| sections.get(&s.0))
            .copied()
            .ok_or_else(|| invalid("CUDA function outside executable section"))?;
        let name = symbol.name().map_err(invalid)?;
        let SymbolFlags::Elf { st_other, .. } = symbol.flags() else {
            return Err(invalid("missing CUDA function flags"));
        };
        let entry = entry_name(
            section,
            name,
            symbol.is_global(),
            symbol.is_weak(),
            st_other,
        )?;
        // Fast compilation can put linked device helpers in their own text
        // sections. They have a frame record but only a launchable kernel
        // has a linked minimum that includes nested calls.
        let detached_helper = (entry.is_none() && section == name).then_some(name);
        if section == name && !names.remove(name) {
            return Err(invalid(format!("duplicate CUDA function symbol {name}")));
        }
        functions.insert(
            symbol.index().0,
            Function {
                entry,
                detached_helper,
                ..Function::default()
            },
        );
    }
    if let Some(name) = names.first() {
        return Err(invalid(format!("missing CUDA function symbol {name}")));
    }
    Ok(functions)
}

fn metadata<'a>(file: &ElfFile64<'a, LittleEndian>) -> Result<&'a [u8], CudaError> {
    let mut sections = file
        .sections()
        .filter(|s| s.name_bytes().ok() == Some(b".nv.info"));
    let info = sections.next().ok_or_else(|| invalid("missing .nv.info"))?;
    if sections.next().is_some() {
        return Err(invalid("duplicate .nv.info"));
    }
    let link = info.elf_section_header().sh_link(file.endian());
    if link as usize != file.elf_symbol_table().section().0 {
        return Err(invalid("invalid .nv.info symbol table"));
    }
    info.data().map_err(invalid)
}

fn read_attributes(info: &[u8], functions: &mut Functions<'_>) -> Result<(), CudaError> {
    // The supported module-level attributes are sized records with two
    // little-endian words. Entry-local .nv.info.<name> has a different ABI.
    let (records, tail) = info.as_chunks::<12>();
    if !tail.is_empty() {
        return Err(invalid("truncated CUDA module attribute"));
    }
    for record in records {
        let &[4, kind, 8, 0, a, b, c, d, e, f, g, h] = record else {
            return Err(invalid("invalid CUDA module attribute format or size"));
        };
        let index = u32::from_le_bytes([a, b, c, d]);
        let value = u32::from_le_bytes([e, f, g, h]);
        let function = functions
            .get_mut(&(index as usize))
            .ok_or_else(|| invalid(format!("unknown CUDA function symbol {index}")))?;
        let field = match kind {
            EIATTR_FRAME_SIZE => &mut function.frame,
            EIATTR_MIN_STACK_SIZE => &mut function.minimum,
            EIATTR_REGCOUNT => &mut function.registers,
            _ => return Err(invalid(format!("unknown CUDA module attribute {kind:#x}"))),
        };
        if field.replace(value).is_some() {
            return Err(invalid(format!(
                "duplicate CUDA attribute {kind:#x} for symbol {index}"
            )));
        }
    }
    Ok(())
}

fn check_helper(function: &Function<'_>, limit: u32) -> Result<(), CudaError> {
    let Some(name) = function.detached_helper else {
        return Ok(());
    };
    let frame = function
        .frame
        .ok_or_else(|| invalid(format!("missing EIATTR_FRAME_SIZE for helper {name}")))?;
    if function.minimum.is_some() || function.registers.is_none() {
        return Err(invalid(format!("invalid CUDA helper metadata for {name}")));
    }
    if frame > limit {
        return Err(invalid(format!(
            "{name} helper frame {frame} B exceeds {limit} B/thread"
        )));
    }
    Ok(())
}

fn usage(functions: &Functions<'_>, limit: u32) -> Result<StackUsage, CudaError> {
    let mut usage = StackUsage {
        entries: 0,
        max_bytes: 0,
        largest: String::new(),
    };
    for function in functions.values() {
        let Some(name) = function.entry else {
            check_helper(function, limit)?;
            continue;
        };
        let frame = function
            .frame
            .ok_or_else(|| invalid(format!("missing EIATTR_FRAME_SIZE for {name}")))?;
        let minimum = function
            .minimum
            .ok_or_else(|| invalid(format!("missing EIATTR_MIN_STACK_SIZE for {name}")))?;
        let bytes = frame.max(minimum);
        if bytes > limit {
            return Err(invalid(format!(
                "{name} frame {frame} B, minimum stack {minimum} B, limit {limit} B/thread"
            )));
        }
        if usage.entries == 0 || bytes > usage.max_bytes {
            usage.largest = name.to_owned();
            usage.max_bytes = bytes;
        }
        usage.entries += 1;
    }
    if usage.entries == 0 {
        return Err(invalid("no launchable CUDA entries"));
    }
    Ok(usage)
}

pub(super) fn check_image(
    image: &[u8],
    limit: u32,
    baseline: Option<&str>,
) -> Result<StackUsage, CudaError> {
    let Some(entry) = baseline else {
        return check(image, limit);
    };
    let usage = check(image, u32::MAX)?;
    if usage.max_bytes <= limit {
        return Ok(usage);
    }
    if usage.entries != 1 || usage.largest != entry {
        return check(image, limit);
    }
    eprintln!("Replaying unbounded baseline {entry}");
    Ok(usage)
}

fn check(image: &[u8], limit: u32) -> Result<StackUsage, CudaError> {
    if limit == 0 {
        return Err(invalid("per-thread stack limit must be positive"));
    }
    let file = ElfFile64::<LittleEndian>::parse(image).map_err(invalid)?;
    let header = file.elf_header();
    if header.e_machine(file.endian()) != EM_CUDA || header.e_type(file.endian()) != ET_EXEC {
        return Err(invalid("expected a linked CUDA executable"));
    }
    let mut functions = functions(&file)?;
    read_attributes(metadata(&file)?, &mut functions)?;
    usage(&functions, limit)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(kind: u8, index: u32, value: u32) -> [u8; 12] {
        let mut bytes = [0; 12];
        bytes[..4].copy_from_slice(&[4, kind, 8, 0]);
        bytes[4..8].copy_from_slice(&index.to_le_bytes());
        bytes[8..].copy_from_slice(&value.to_le_bytes());
        bytes
    }

    fn read(info: &[u8]) -> Result<StackUsage, CudaError> {
        let mut table = Functions::new();
        for (index, entry) in [(12, Some("seed")), (15, None), (20, Some("solve"))] {
            table.insert(
                index,
                Function {
                    entry,
                    ..Function::default()
                },
            );
        }
        read_attributes(info, &mut table)?;
        usage(&table, 4096)
    }

    fn entries(frame: u32, minimum: u32) -> Vec<u8> {
        [
            record(EIATTR_REGCOUNT, 20, 128),
            record(EIATTR_FRAME_SIZE, 15, 65_536),
            record(EIATTR_FRAME_SIZE, 20, frame),
            record(EIATTR_FRAME_SIZE, 12, 0),
            record(EIATTR_MIN_STACK_SIZE, 12, 0),
            record(EIATTR_MIN_STACK_SIZE, 20, minimum),
        ]
        .concat()
    }

    #[test]
    fn matches_global_functions_to_their_own_entry_sections() {
        assert_eq!(
            entry_name("seed", "seed", true, false, STO_CUDA_ENTRY).unwrap(),
            Some("seed")
        );
        assert_eq!(
            entry_name("seed", "$seed$helper", false, false, 0).unwrap(),
            None
        );
        assert_eq!(entry_name("seed", "div", true, true, 0).unwrap(), None);
        assert!(entry_name("seed", "solve", true, true, STO_CUDA_ENTRY).is_err());
        assert!(entry_name("seed", "solve", true, false, 0).is_err());
        assert!(usage(&Functions::new(), 4096).is_err());
    }

    #[test]
    fn linked_helpers_cannot_impersonate_entries_or_escape_the_stack_limit() {
        assert!(entry_name("solve", "solve", false, false, STO_CUDA_ENTRY).is_err());
        assert_eq!(entry_name("div", "div", true, true, 0).unwrap(), None);
        let mut f = Function {
            detached_helper: Some("div"),
            frame: Some(256),
            registers: Some(32),
            ..Function::default()
        };
        check_helper(&f, 256).unwrap();
        assert!(check_helper(&f, 255).is_err());
        f.minimum = Some(512);
        assert!(check_helper(&f, 1024).is_err());
        f.minimum = None;
        f.registers = None;
        assert!(check_helper(&f, 1024).is_err());
        f.registers = Some(32);
        f.frame = None;
        assert!(check_helper(&f, 1024).is_err());
    }

    #[test]
    fn module_maximum_uses_both_sizes_and_skips_local_helpers() {
        let report = read(&entries(2256, 4096)).unwrap();
        assert_eq!(report.entries, 2);
        assert_eq!(report.largest, "solve");
        assert_eq!(report.max_bytes, 4096);
        assert_eq!(read(&entries(1024, 0)).unwrap().max_bytes, 1024);
        let zero = read(&entries(0, 0)).unwrap();
        assert_eq!(zero.max_bytes, 0);
        assert_eq!(zero.largest, "seed");
        for (frame, minimum) in [(4097, 1), (0, 68_080)] {
            let error = read(&entries(frame, minimum)).unwrap_err();
            assert!(error.to_string().contains("solve"));
        }
    }

    #[test]
    fn each_entry_requires_a_complete_unambiguous_stack_pair() {
        let valid = entries(0, 0);
        for item in 2..6 {
            let mut partial = valid.clone();
            partial.drain(item * 12..(item + 1) * 12);
            assert!(read(&partial).is_err());
        }
        for extra in [
            record(EIATTR_FRAME_SIZE, 20, 0),
            record(EIATTR_MIN_STACK_SIZE, 12, 0),
            record(EIATTR_FRAME_SIZE, 99, 0),
            record(0xff, 20, 0),
        ] {
            let mut invalid = valid.clone();
            invalid.extend(extra);
            assert!(read(&invalid).is_err());
        }
    }

    #[test]
    fn malformed_images_sizes_formats_and_limits_fail_closed() {
        assert!(check(&[], 0).unwrap_err().to_string().contains("positive"));
        assert!(check(&[0; 32], 1024).is_err());
        let mut bytes = entries(0, 0);
        assert!(read(&bytes[1..]).is_err());
        bytes[2] = 4;
        assert!(read(&bytes).is_err());
        bytes[2] = 8;
        bytes[0] = 3;
        assert!(read(&bytes).is_err());
    }
}
