//! Storage a printer may skip, issued with the program.
//!
//! A C printer serves some registers without storage of their own. These
//! decisions are construction facts about the program, so they are issued
//! here, once, and a printer reads them instead of re-deriving them from the
//! program's serialized form.

use super::{SolveOperation, SolveSlot, SolveSpannedOperation, SolveValueType};
use crate::SolveScalarType;

mod storage;
pub(super) use storage::{StorageInputs, StorageLayout};

/// Per register: the slot a load reads in place, so the register needs no
/// storage and no copy.
///
/// A load qualifies when no later operation of its program stores that slot
/// (nested regions store only their own slots, and a call writes only its
/// destination registers) and the register has the slot's exact type,
/// Integer excepted: a narrower Integer field must still widen into the
/// wider Integer arithmetic.
pub(super) fn aliased_loads(
    slots: &[SolveSlot],
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
) -> Box<[Option<usize>]> {
    let mut aliases = vec![None; register_types.len()];
    for (index, spanned) in operations.iter().enumerate() {
        let SolveOperation::Load { destination, slot } = spanned.operation() else {
            continue;
        };
        let Some(value_type) = register_types.get(destination.index()) else {
            continue;
        };
        let same_type = slots
            .get(slot.index())
            .is_some_and(|declared| declared.value_type() == value_type);
        let integer = matches!(value_type.element_type(), SolveScalarType::Integer(_));
        let stored_later = operations[index + 1..].iter().any(|later| {
            matches!(
                later.operation(),
                SolveOperation::Store { slot: stored, .. } if stored == slot
            )
        });
        if same_type && !integer && !stored_later {
            aliases[destination.index()] = Some(slot.index());
        }
    }
    aliases.into_boxed_slice()
}

/// Per operation: the row-major offset (from the 1-based indices) of an
/// element read or update whose indices are all Integer constants inside the
/// aggregate. Its bounds check cannot fail, so a printer indexes directly.
pub(super) fn static_offsets(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
) -> Box<[Option<u64>]> {
    let mut constants = std::collections::BTreeMap::new();
    operations
        .iter()
        .map(|spanned| match spanned.operation() {
            SolveOperation::Constant { destination, value } => {
                if let crate::SolveValueKind::Integer(value) = value.kind() {
                    constants.insert(destination.index(), value);
                }
                None
            }
            SolveOperation::ProjectElementDynamic {
                aggregate, indices, ..
            }
            | SolveOperation::UpdateElement {
                aggregate, indices, ..
            } => {
                let dimensions = register_types.get(aggregate.index())?.dimensions();
                if indices.len() != dimensions.len() {
                    return None;
                }
                indices
                    .iter()
                    .zip(dimensions)
                    .try_fold(0u64, |offset, (index, &extent)| {
                        let value = *constants.get(&index.index())?;
                        let value = u64::try_from(value)
                            .ok()
                            .filter(|value| (1..=u64::from(extent)).contains(value))?;
                        Some(offset * u64::from(extent) + (value - 1))
                    })
            }
            _ => None,
        })
        .collect()
}

/// The else-if chain a conditional starts: its `if_false` body holds exactly
/// one top-level conditional, at `link`, and `depth` counts the links of the
/// chain. A printer prints the chain iteratively instead of nesting one call
/// per link (#483: an entry-wise matrix built in a loop nests dozens).
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
pub(super) struct SolveElseLink {
    link: usize,
    depth: u64,
}

/// Per operation: the else-if chain a conditional starts, if any. A region's
/// body is assembled before the program holding it, so a link's depth reads
/// the chain its target already issued.
pub(super) fn else_chains(operations: &[SolveSpannedOperation]) -> Box<[Option<SolveElseLink>]> {
    operations
        .iter()
        .map(|spanned| {
            let SolveOperation::Conditional { if_false, .. } = spanned.operation() else {
                return None;
            };
            let body = if_false.body();
            let mut nested = body.operations().iter().enumerate().filter(|(_, issued)| {
                matches!(issued.operation(), SolveOperation::Conditional { .. })
            });
            let (link, _) = nested.next()?;
            if nested.next().is_some() {
                return None;
            }
            let depth = body.else_chains[link].map_or(0, |inner| inner.depth);
            Some(SolveElseLink {
                link,
                depth: depth + 1,
            })
        })
        .collect()
}
