//! Frame-cell reuse of one program body.
//!
//! Every register whose home is the body's own cells belongs to the group of
//! its root, which shares one range of the root's scalar count. A group lives
//! from its first definition to its last read; groups are placed in order of
//! first definition, each into the lowest free range it fits, and a range is
//! freed once its group's last read precedes the next group's definition,
//! merging with adjacent free ranges. This is the in-process compiled
//! target's own compaction (`emit/typed_program/storage.rs`), ported
//! unchanged; the plan now issues it. Address-free scalar homes do not
//! participate in these groups and receive no frame offset.

use std::collections::BTreeMap;

use serde::Serialize;

use crate::workspace_ranges::{WorkspaceLifetime, place_workspace_ranges};

use super::super::{SolveSpannedOperation, SolveValueType};
use super::SolveRegisterHome;

/// The reused frame range of every register that lives in the body's own
/// cells, as a scalar offset from the start of the register frame.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveFrameCells {
    offsets: Box<[Option<u32>]>,
    extent: u32,
}

impl SolveFrameCells {
    /// `last_reads` are the fusion-extended last reads and `homes` the
    /// resolved alias homes. A layout whose extent would not fit a `u32` is
    /// not compacted: no register is given an offset.
    pub(in crate::typed_program) fn of(
        register_types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        last_reads: &[Option<usize>],
        homes: &[SolveRegisterHome],
    ) -> Self {
        compact(register_types, operations, last_reads, homes).unwrap_or_else(|| Self {
            offsets: vec![None; register_types.len()].into_boxed_slice(),
            extent: 0,
        })
    }

    /// The frame offset of each register, `None` for one that lives in a
    /// slot or scalar home (or for every register of an overflowing layout).
    #[must_use]
    pub fn offsets(&self) -> &[Option<u32>] {
        &self.offsets
    }

    /// The scalar cells the register frame needs.
    #[must_use]
    pub const fn extent(&self) -> u32 {
        self.extent
    }
}

/// One root's registers and the span they are live.
struct Group {
    width: u32,
    first_definition: usize,
    last_read: usize,
    registers: Vec<usize>,
}

fn compact(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    last_reads: &[Option<usize>],
    homes: &[SolveRegisterHome],
) -> Option<SolveFrameCells> {
    let definitions = definitions(register_types.len(), operations);
    let mut groups = BTreeMap::<usize, Group>::new();
    for (register, home) in homes.iter().enumerate() {
        let root = match home {
            SolveRegisterHome::Own => register,
            SolveRegisterHome::Register { register } => *register,
            SolveRegisterHome::InputSlot { .. }
            | SolveRegisterHome::OutputSlot { .. }
            | SolveRegisterHome::Scalar { .. } => continue,
        };
        // A checked body defines every register before reading it.
        let definition = definitions.get(register).copied().flatten().unwrap_or(0);
        let last_read = last_reads
            .get(register)
            .copied()
            .flatten()
            .unwrap_or(definition);
        let width = register_types.get(root)?.scalar_count();
        let group = groups.entry(root).or_insert_with(|| Group {
            width,
            first_definition: definition,
            last_read,
            registers: Vec::new(),
        });
        group.first_definition = group.first_definition.min(definition);
        group.last_read = group.last_read.max(last_read);
        group.registers.push(register);
    }
    let groups = groups.into_values().collect::<Vec<_>>();
    let lifetimes = groups
        .iter()
        .map(|group| WorkspaceLifetime {
            width: group.width as usize,
            first: group.first_definition,
            last: group.last_read,
        })
        .collect::<Vec<_>>();
    let (ranges, extent) = place_workspace_ranges(&lifetimes)?;
    let mut offsets = vec![None; register_types.len()];
    for (group, range) in groups.into_iter().zip(ranges) {
        let offset = u32::try_from(range).ok()?;
        for register in group.registers {
            offsets[register] = Some(offset);
        }
    }
    Some(SolveFrameCells {
        offsets: offsets.into_boxed_slice(),
        extent: u32::try_from(extent).ok()?,
    })
}

/// The operation defining each register.
fn definitions(registers: usize, operations: &[SolveSpannedOperation]) -> Vec<Option<usize>> {
    let mut definitions = vec![None; registers];
    for (index, issued) in operations.iter().enumerate() {
        issued.operation.visit_output_registers(|register| {
            if let Some(definition) = definitions.get_mut(register.index()) {
                *definition = Some(index);
            }
        });
    }
    definitions
}
