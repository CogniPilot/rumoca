//! Storage a printer may skip, issued with the program.
//!
//! A C printer serves some registers without storage of their own. These
//! decisions are construction facts about the program, so they are issued
//! here, once, and a printer reads them instead of re-deriving them from the
//! program's serialized form.

use std::sync::OnceLock;

use serde::Serialize;

use super::assigned_state::AssignedStateLayout;
use super::{
    SolveOperation, SolvePrintPlan, SolveSlot, SolveSpannedOperation, SolveStoragePlan,
    SolveValueType, TypedProgram, storage_plan,
};
use crate::{SolveArithmeticProfile, SolveScalarType};

mod constant_tables;
mod storage;
use constant_tables::ConstantTables;
use storage::{StorageInputs, StorageLayout};

/// Everything a C printer reads beside the program: the loads read in place,
/// the constant-index offsets, the else-if chains and the storage decisions.
///
/// Solve IR issues it, from the program alone, but only a printer reads it,
/// so it is built on first use rather than with every program: simulation,
/// which never prints, never pays for it.
#[derive(Debug, Clone)]
pub(super) struct PrintLayout {
    alias_of: Box<[Option<usize>]>,
    static_offsets: Box<[Option<u64>]>,
    else_chains: Box<[Option<SolveElseLink>]>,
    storage_layout: StorageLayout,
    constant_tables: ConstantTables,
}

/// Why a [`PrintLayout`] could not be built: a form its storage decisions
/// read did not serialize. It surfaces as the printer's serialization error,
/// never as a silently different decision.
type PrintLayoutError = String;

impl PrintLayout {
    fn of(program: &TypedProgram) -> Result<Self, PrintLayoutError> {
        let (slots, register_types, operations) = (
            &*program.slots,
            &*program.register_types,
            &*program.operations,
        );
        let alias_of = aliased_loads(slots, register_types, operations);
        let static_offsets = static_offsets(register_types, operations);
        let else_chains = else_chains(operations)?;
        let storage_layout = serde_json::to_value(&program.assigned_states)
            .and_then(|assigned_states| {
                StorageLayout::of(&StorageInputs {
                    slots,
                    register_types,
                    operations,
                    assigned_states,
                    alias_of: &alias_of,
                    static_offsets: &static_offsets,
                })
            })
            .map_err(|error| format!("print layout: {error}"))?;
        Ok(Self {
            alias_of,
            static_offsets,
            else_chains,
            storage_layout,
            constant_tables: ConstantTables::of(program),
        })
    }
}

/// A program's [`PrintLayout`], built the first time it is read.
///
/// It is a function of the program's slots, register types, operations and
/// assigned states, which never change after assembly, so it takes no part in
/// equality: two programs equal in those are equal in their layouts too,
/// whether or not either has been built yet. For the same reason its `Debug`
/// output does not say whether it has been built: a program reads the same
/// before and after its first print.
#[derive(Clone, Default)]
pub(super) struct PrintLayoutCell(OnceLock<Result<PrintLayout, PrintLayoutError>>);

impl std::fmt::Debug for PrintLayoutCell {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("PrintLayoutCell")
    }
}

impl PartialEq for PrintLayoutCell {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl Eq for PrintLayoutCell {}

impl TypedProgram {
    /// What a C printer reads beside this program, built the first time it is
    /// asked for.
    fn print_layout(&self) -> Result<&PrintLayout, &str> {
        self.print_layout
            .0
            .get_or_init(|| PrintLayout::of(self))
            .as_ref()
            .map_err(String::as_str)
    }
}

/// One table of a program's [`PrintLayout`], serialized as derived content.
/// The layout is built only when this is serialized, which the block digest
/// never does: it leaves derived content out unread.
struct PrintLayoutTable<'a, T> {
    program: &'a TypedProgram,
    table: fn(&PrintLayout) -> &T,
}

impl<'a, T> PrintLayoutTable<'a, T> {
    fn new(program: &'a TypedProgram, table: fn(&PrintLayout) -> &T) -> Self {
        Self { program, table }
    }
}

impl<T: Serialize> Serialize for PrintLayoutTable<'_, T> {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let layout = self
            .program
            .print_layout()
            .map_err(serde::ser::Error::custom)?;
        (self.table)(layout).serialize(serializer)
    }
}

impl Serialize for TypedProgram {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        /// The serialized form: the program, its derived plans, and the
        /// print-layout tables under the names a printer reads.
        #[derive(Serialize)]
        #[serde(rename = "TypedProgram")]
        struct Form<'a> {
            arithmetic: &'a SolveArithmeticProfile,
            slots: &'a [SolveSlot],
            register_types: &'a [SolveValueType],
            operations: &'a [SolveSpannedOperation],
            assigned_states: &'a AssignedStateLayout,
            #[serde(serialize_with = "storage_plan::derived")]
            storage: &'a SolveStoragePlan,
            #[serde(serialize_with = "storage_plan::derived")]
            print: &'a SolvePrintPlan,
            #[serde(serialize_with = "storage_plan::derived")]
            alias_of: PrintLayoutTable<'a, Box<[Option<usize>]>>,
            #[serde(serialize_with = "storage_plan::derived")]
            static_offsets: PrintLayoutTable<'a, Box<[Option<u64>]>>,
            #[serde(serialize_with = "storage_plan::derived")]
            else_chains: PrintLayoutTable<'a, Box<[Option<SolveElseLink>]>>,
            #[serde(serialize_with = "storage_plan::derived")]
            storage_layout: PrintLayoutTable<'a, StorageLayout>,
            #[serde(serialize_with = "storage_plan::derived")]
            constant_tables: PrintLayoutTable<'a, ConstantTables>,
        }
        Form {
            arithmetic: &self.arithmetic,
            slots: &self.slots,
            register_types: &self.register_types,
            operations: &self.operations,
            assigned_states: &self.assigned_states,
            storage: &self.storage,
            print: &self.print,
            alias_of: PrintLayoutTable::new(self, |layout| &layout.alias_of),
            static_offsets: PrintLayoutTable::new(self, |layout| &layout.static_offsets),
            else_chains: PrintLayoutTable::new(self, |layout| &layout.else_chains),
            storage_layout: PrintLayoutTable::new(self, |layout| &layout.storage_layout),
            constant_tables: PrintLayoutTable::new(self, |layout| &layout.constant_tables),
        }
        .serialize(serializer)
    }
}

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

/// Per operation: the else-if chain a conditional starts, if any. A link's
/// depth reads the chain its target body issues.
fn else_chains(
    operations: &[SolveSpannedOperation],
) -> Result<Box<[Option<SolveElseLink>]>, PrintLayoutError> {
    operations
        .iter()
        .map(|spanned| {
            let SolveOperation::Conditional { if_false, .. } = spanned.operation() else {
                return Ok(None);
            };
            let body = if_false.body();
            let mut nested = body.operations().iter().enumerate().filter(|(_, issued)| {
                matches!(issued.operation(), SolveOperation::Conditional { .. })
            });
            let Some((link, _)) = nested.next() else {
                return Ok(None);
            };
            if nested.next().is_some() {
                return Ok(None);
            }
            let depth = body.print_layout()?.else_chains[link].map_or(0, |inner| inner.depth);
            Ok(Some(SolveElseLink {
                link,
                depth: depth + 1,
            }))
        })
        .collect()
}
