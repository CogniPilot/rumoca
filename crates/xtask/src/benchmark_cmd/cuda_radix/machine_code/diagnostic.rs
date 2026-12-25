// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Explain the constant-bank operands of SM86 diagnostic calls.
//! This is a diagnostic only. The original bytes and all strict checks stand.

use object::read::elf::ElfFile64;
use object::{
    LittleEndian, Object, ObjectSection, ObjectSymbol, RelocationFlags, RelocationTarget,
    SymbolKind,
};

type Instruction = [u8; 16];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Binding {
    function: u64,
    format: u64,
}

/// The caller has already checked SM86, ABI and parameter layout.
pub(super) fn matching_relocations(
    (left_elf, left): (&[u8], &[u8]),
    (right_elf, right): (&[u8], &[u8]),
) -> Option<(usize, usize)> {
    let (a, sites) = operands(left)?;
    let (b, other) = operands(right)?;
    if sites != other || a == b || !only_operands(left, right, &sites) {
        return None;
    }
    let format = resolve(left_elf, a)?;
    (format == resolve(right_elf, b)?).then_some((sites.len(), format.len()))
}

fn only_operands(left: &[u8], right: &[u8], sites: &[[usize; 3]]) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right)
            .enumerate()
            .all(|(i, (a, b))| a == b || sites.iter().any(|locations| locations.contains(&i)))
}

// SM86 MOV or IMAD.MOV.U32 from c[4] with a word index below 256.
// Keep higher address bits, predicate and register checks exact.
fn format_load(op: &Instruction, reg: u8) -> bool {
    op[2] == reg
        && op[4] == 0
        && op[6..8] == [0, 1]
        && ((op[..2] == [2, 0x7a] && op[3] == 0 && op[8..12] == [0, 0x0f, 0, 0])
            || (op[..2] == [0x24, 0x76] && op[3] == 0xff && op[8..12] == [0xff, 0, 0x8e, 7]))
}

// Within the call setup, R5:R4 receives the format pointer and LDC.64
// reads the callee from c[4] via a register carrying a byte offset.
fn call_site(code: &[Instruction], call: usize) -> Option<(Binding, [usize; 3])> {
    let start = call.saturating_sub(16);
    let mut setup = (start..call).rev();
    let low = setup.clone().find(|&i| format_load(&code[i], 4))?;
    let high = setup.clone().find(|&i| format_load(&code[i], 5))?;
    let load = setup.find(|&i| {
        code[i][..3] == [0x82, 0x7b, code[call][3]] && code[i][4..12] == [0, 0, 0, 1, 0, 0x0a, 0, 0]
    })?;
    let function = (start..load).rev().find(|&i| {
        code[i][..4] == [2, 0x78, code[load][3], 0] && code[i][5..12] == [0, 0, 0, 0, 0x0f, 0, 0]
    })?;
    let word = code[low][5];
    let offset = code[function][4];
    if !word.is_multiple_of(2) || code[high][5] != word.checked_add(1)? || !offset.is_multiple_of(8)
    {
        return None;
    }
    let binding = Binding {
        function: u64::from(offset),
        format: u64::from(word) * 4,
    };
    Some((binding, [function * 16 + 4, low * 16 + 5, high * 16 + 5]))
}

fn operands(text: &[u8]) -> Option<(Binding, Vec<[usize; 3]>)> {
    let (code, tail) = text.as_chunks::<16>();
    if !tail.is_empty() {
        return None;
    }
    let mut binding = None;
    let mut sites = Vec::new();
    for (i, op) in code.iter().enumerate() {
        // CALL.ABS.NOINC Rn
        if op[..3] != [0x43, 0x73, 0] || op[4..12] != [0, 0, 0, 0, 0, 0, 0xc0, 3] {
            continue;
        }
        let (next, positions) = call_site(code, i)?;
        if binding.replace(next).is_some_and(|prior| prior != next) {
            return None;
        }
        sites.push(positions);
    }
    Some((binding?, sites))
}

// Each consumed bank slot must have exactly one 64-bit symbol relocation
// and a zero implicit addend. Match the actual format bytes, including NUL.
fn resolve(artifact: &[u8], binding: Binding) -> Option<&[u8]> {
    let elf = ElfFile64::<LittleEndian>::parse(artifact).ok()?;
    let bank = elf.section_by_name(".nv.constant4")?;
    let pointer = |offset: u64| {
        let mut overlapping = bank.relocations().filter(|(at, _)| at.abs_diff(offset) < 8);
        let (at, relocation) = overlapping.next()?;
        if at != offset
            || overlapping.next().is_some()
            || !matches!(relocation.flags(), RelocationFlags::Elf { r_type: 2 })
            || !relocation.has_implicit_addend()
            || relocation.addend() != 0
            || bank.data_range(offset, 8).ok()?? != [0; 8]
        {
            return None;
        }
        let RelocationTarget::Symbol(index) = relocation.target() else {
            return None;
        };
        elf.symbol_by_index(index).ok()
    };
    let function = pointer(binding.function)?;
    let string = pointer(binding.format)?;
    if !function.is_undefined()
        || !function.is_global()
        || function.kind() != SymbolKind::Text
        || function.name().ok()? != "vprintf"
        || string.kind() != SymbolKind::Data
    {
        return None;
    }
    let section = elf.section_by_index(string.section_index()?).ok()?;
    if section.name().ok()? != ".nv.global.init" || section.relocations().next().is_some() {
        return None;
    }
    let bytes = section.data_range(string.address(), string.size()).ok()??;
    (bytes.last() == Some(&0) && bytes.len() > 1).then_some(bytes)
}

#[cfg(test)]
mod tests {
    use super::{Binding, only_operands, operands};

    #[test]
    fn only_accept_paired_bank_four_loads_for_the_indirect_call() {
        let mut code = [[0u8; 16]; 14];
        code[0][..10].copy_from_slice(&[2, 0x78, 0, 0, 0, 0, 0, 0, 0, 0x0f]);
        code[2][..10].copy_from_slice(&[2, 0x7a, 5, 0, 0, 0x53, 0, 1, 0, 0x0f]);
        code[3][..12].copy_from_slice(&[0x24, 0x76, 4, 0xff, 0, 0x52, 0, 1, 0xff, 0, 0x8e, 7]);
        code[5][..10].copy_from_slice(&[0x82, 0x7b, 2, 0, 0, 0, 0, 1, 0, 0x0a]);
        code[13][..12].copy_from_slice(&[0x43, 0x73, 0, 2, 0, 0, 0, 0, 0, 0, 0xc0, 3]);
        let (binding, sites) = operands(code.as_flattened()).unwrap();
        assert_eq!(
            binding,
            Binding {
                function: 0,
                format: 0x148
            }
        );
        let mut other = code;
        other[0][4] = 8;
        other[2][5] = 1;
        other[3][5] = 0;
        assert_eq!(
            operands(other.as_flattened()).unwrap().0,
            Binding {
                function: 8,
                format: 0
            }
        );
        assert!(only_operands(
            code.as_flattened(),
            other.as_flattened(),
            &sites
        ));
        other[7][1] ^= 1;
        assert!(!only_operands(
            code.as_flattened(),
            other.as_flattened(),
            &sites
        ));
        for (slot, byte) in [(0, 4), (2, 5), (3, 7), (5, 2), (13, 3)] {
            let mut broken = code;
            broken[slot][byte] ^= 1;
            assert_eq!(operands(broken.as_flattened()), None);
        }
    }
}
