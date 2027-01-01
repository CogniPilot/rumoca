//! Storage a printer may skip, issued with the program.
//!
//! A C printer serves some registers without storage of their own. These
//! decisions are construction facts about the program, so they are issued
//! here, once, and a printer reads them instead of re-deriving them from the
//! program's serialized form.

use std::{cell::Cell, sync::OnceLock};

use serde::{Serialize, Serializer, ser::SerializeStruct};

use super::{
    SolveOperation, SolveSlot, SolveSpannedOperation, SolveValueType, TypedProgram, storage_plan,
};
use crate::SolveScalarType;

mod constant_tables;
mod facts;
mod frame;
mod storage;
pub use constant_tables::SolveLiteralInitialization;
use constant_tables::{ConstantTables, Placement};
pub use facts::SolvePrintFacts;
pub use frame::{
    SolveFrameLayout, SolveFrameMember, SolveFrameMemberKind, SolveFramePool, SolvePooledProgram,
    SolveRegionField, SolveRegionStep,
};
use storage::{StorageInputs, StorageLayout};
pub(super) use storage::{output_slot, single_store};

/// Everything a C printer reads beside the program: the loads read in place,
/// the region links of nested conditionals and the storage decisions specific to printing.
///
/// Solve IR issues it, from the program alone, but only a printer reads it,
/// so it is built on first use rather than with every program: simulation,
/// which never prints, never pays for it.
#[derive(Debug, Clone)]
pub(super) struct PrintLayout {
    alias_of: Box<[Option<usize>]>,
    region_links: Box<[Option<SolveRegionLink>]>,
    storage_layout: StorageLayout,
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
        let region_links = region_links(operations)?;
        let storage_layout = StorageLayout::of(&StorageInputs {
            slots,
            register_types,
            operations,
            alias_of: &alias_of,
            static_offsets: program.storage_plan().element_offsets(),
            fold_carries: &|operation| program.print_plan().fold_carry_registers(operation),
        });
        Ok(Self {
            alias_of,
            region_links,
            storage_layout,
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
pub(super) struct PrintLayoutCell {
    layout: OnceLock<Result<PrintLayout, PrintLayoutError>>,
    constant_tables: OnceLock<ConstantTables>,
    copied_tables: OnceLock<ConstantTables>,
}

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
            .layout
            .get_or_init(|| PrintLayout::of(self))
            .as_ref()
            .map_err(String::as_str)
    }

    /// The checked host view whose placement and region links come from the
    /// typed storage and print plans. Nested programs use the same view.
    pub fn host_print_view(&self) -> SolveHostPrintView<'_> {
        SolveHostPrintView(self)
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
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let layout = self
            .program
            .print_layout()
            .map_err(serde::ser::Error::custom)?;
        (self.table)(layout).serialize(serializer)
    }
}

struct ConstantTablesView<'a>(&'a TypedProgram);

impl Serialize for ConstantTablesView<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.0
            .print_layout
            .constant_tables
            .get_or_init(|| ConstantTables::of(self.0, Placement::Borrow))
            .serialize(serializer)
    }
}

/// Thread-bound projection for one synchronous serialization, including
/// typed programs nested in regions of its checked operation graph.
#[derive(Debug)]
pub struct SolveHostPrintView<'a>(&'a TypedProgram);

thread_local! {
    static HOST_PRINT_VIEW: Cell<bool> = const { Cell::new(false) };
    static WIRE_VIEW: Cell<bool> = const { Cell::new(false) };
}

/// Whether a wire is being written on this thread: a typed program then
/// writes only its construction inputs ([`TypedProgram::wire_inputs`]).
pub(super) fn in_wire_view() -> bool {
    WIRE_VIEW.get()
}

/// The open wire view of one synchronous serialization, restored on drop.
pub(super) struct WireViewScope(bool);

impl WireViewScope {
    pub(super) fn enter() -> Self {
        Self(WIRE_VIEW.replace(true))
    }
}

impl Drop for WireViewScope {
    fn drop(&mut self) {
        WIRE_VIEW.set(self.0);
    }
}

pub(super) fn omit_host_provenance(_: &rumoca_core::Span) -> bool {
    in_host_view()
}

pub(super) fn in_host_view() -> bool {
    HOST_PRINT_VIEW.get()
}

struct HostPrintScope(bool);

impl Drop for HostPrintScope {
    fn drop(&mut self) {
        HOST_PRINT_VIEW.set(self.0);
    }
}

impl Serialize for SolveHostPrintView<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let _scope = HostPrintScope(HOST_PRINT_VIEW.replace(true));
        self.0.serialize(serializer)
    }
}

struct Derived<T>(T);

impl<T: Serialize> Serialize for Derived<T> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        storage_plan::derived(&self.0, serializer)
    }
}

impl Serialize for TypedProgram {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if in_wire_view() {
            return self.wire_inputs().serialize(serializer);
        }
        let host_view = HOST_PRINT_VIEW.get();
        let mut fields =
            serializer.serialize_struct("TypedProgram", if host_view { 10 } else { 14 })?;
        fields.serialize_field("arithmetic", &self.arithmetic)?;
        fields.serialize_field("slots", &self.slots)?;
        fields.serialize_field("register_types", &self.register_types)?;
        fields.serialize_field("runtime_tensor_inputs", self.runtime_tensor_inputs())?;
        fields.serialize_field("operations", &self.operations)?;
        fields.serialize_field("assigned_states", &self.assigned_states)?;
        fields.serialize_field("storage", &Derived(&self.storage))?;
        fields.serialize_field("print", &Derived(self.print_plan()))?;
        fields.serialize_field("may_fault", &Derived(MayFault(self)))?;
        if !host_view {
            fields.serialize_field(
                "alias_of",
                &Derived(PrintLayoutTable::new(self, |layout| &layout.alias_of)),
            )?;
            fields.serialize_field(
                "static_offsets",
                &Derived(self.storage_plan().element_offsets()),
            )?;
            fields.serialize_field(
                "region_links",
                &Derived(PrintLayoutTable::new(self, |layout| &layout.region_links)),
            )?;
            fields.serialize_field(
                "storage_layout",
                &Derived(PrintLayoutTable::new(self, |layout| &layout.storage_layout)),
            )?;
        }
        fields.serialize_field("constant_tables", &Derived(ConstantTablesView(self)))?;
        fields.end()
    }
}

/// Per operation: whether it can fault by itself
/// ([`TypedProgram::faults_by_itself`]), so a printer prints a check for it
/// and only for it.
struct MayFault<'program>(&'program TypedProgram);

impl Serialize for MayFault<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.collect_seq(
            (0..self.0.operations.len()).map(|operation| self.0.faults_by_itself(operation)),
        )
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

/// The chain of nested conditionals a conditional starts: of its regions, in
/// [`conditional_regions`](super::conditional_regions) order, the one at
/// `region`, and of that region's top-level conditionals the one at `link`,
/// whose own chain is deepest, the last on a tie, so an else-if chain links
/// through its `otherwise`; `depth` counts the links of the chain. Every
/// other conditional prints in its region's text and starts its own chain. A printer prints the chain
/// iteratively instead of nesting one call per link, wherever in the region
/// tree the nesting sits: an entry-wise matrix built in a loop nests dozens of
/// else tails (#483), and a condition that is itself an `elseif` chain nests
/// one guard per level (#1011).
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
pub(super) struct SolveRegionLink {
    region: usize,
    link: usize,
    depth: u64,
}

/// Per operation: the region link a conditional starts, if any. A link's
/// depth reads the chain its target body issues.
fn region_links(
    operations: &[SolveSpannedOperation],
) -> Result<Box<[Option<SolveRegionLink>]>, PrintLayoutError> {
    operations
        .iter()
        .map(|spanned| deepest_region_link(spanned.operation()))
        .collect()
}

fn deepest_region_link(
    operation: &SolveOperation,
) -> Result<Option<SolveRegionLink>, PrintLayoutError> {
    let SolveOperation::Conditional {
        if_true,
        else_ifs,
        otherwise,
        ..
    } = operation
    else {
        return Ok(None);
    };
    let mut chosen: Option<SolveRegionLink> = None;
    for (region, program) in super::conditional_regions(if_true, else_ifs, otherwise)
        .map(|region| region.body())
        .enumerate()
    {
        let layout = program.print_layout()?;
        for (link, issued) in program.operations().iter().enumerate() {
            if !matches!(issued.operation(), SolveOperation::Conditional { .. }) {
                continue;
            }
            let depth = layout.region_links[link].map_or(0, |inner| inner.depth) + 1;
            if chosen.is_none_or(|best| depth >= best.depth) {
                chosen = Some(SolveRegionLink {
                    region,
                    link,
                    depth,
                });
            }
        }
    }
    Ok(chosen)
}
