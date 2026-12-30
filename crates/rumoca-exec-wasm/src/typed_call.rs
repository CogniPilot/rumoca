//! Checked typed-call helpers shared by retained programs and event transactions.
mod aggregates;
mod assigned_state;
mod calls;
mod cells;
mod checked_assertions;
mod control;
pub(crate) mod cost;
mod emit;
mod form;
mod known;
mod layout;
mod link;
pub(crate) mod literals;
mod math;
mod matrix;
mod numbers;
mod observations;
pub(crate) mod program;
mod promote;
pub(crate) mod retained_event;
mod runtime;
mod scalars;
mod tensor;
mod transaction;
mod value_assertions;
mod views;

#[cfg(host_engine)]
pub use checked_assertions::PreparedCheckedAssertionHost;
#[cfg(feature = "precompiled-programs")]
pub use retained_event::PrecompiledRetainedEvent;
pub use retained_event::{CompiledRetainedEventWasm, EmittedRetainedEventWasm};
pub use runtime::PreparedTypedCallWasm;
#[cfg(feature = "precompiled-programs")]
pub use transaction::PrecompiledEventTransaction;
pub use transaction::PreparedEventTransactionWasm;

/// The module global a value form's failed trial-fault check writes (first
/// wins): the first global the module defines, which is global 0 while the
/// import section declares no global. `emit::add_trial_fault_global` refuses
/// a module where the two would differ.
pub(crate) const TRIAL_FAULT_GLOBAL: u32 = 0;
/// Its export, which the host reads and clears after every entry call.
pub(crate) const TRIAL_FAULT_EXPORT: &str = "trial_fault";

pub use checked_assertions::{
    CheckedAssertionWasmOutcome, CompiledCheckedAssertionWasm, NativeAssertionCells,
    NativeAssertionFrame, NativeAssertionObservation, compile_checked_assertion_wasm,
};
pub use observations::{
    ObservationFrame as NativeAssertionFrameDescriptor,
    ObservationSource as NativeAssertionSourceDescriptor,
};
use rumoca_core::Span;
use rumoca_ir_solve as solve;

/// Positive return codes index this source-bound fault inventory; zero is success.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[cfg_attr(
    feature = "precompiled-programs",
    derive(serde::Serialize, serde::Deserialize)
)]
pub enum TypedCallFaultKind {
    InvalidBuffer,
    InvalidInput,
    IntegerArithmetic,
    IntegerConversion,
    IndexBounds,
    AssertionFailed,
    ObservationCapacity,
    ObservationIntegrity,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(
    feature = "precompiled-programs",
    derive(serde::Serialize, serde::Deserialize)
)]
pub struct TypedCallFault {
    pub status: u32,
    pub owner: solve::SolvePureCallOwnerId,
    pub operation: Option<usize>,
    /// Enclosing (operation, arm); Fold transition and failed-only message are zero.
    pub region_path: Vec<(usize, usize)>,
    pub opcode: std::borrow::Cow<'static, str>,
    pub kind: TypedCallFaultKind,
    pub provenance: Span,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypedCallCompileError {
    SiteMismatch,
    UnsupportedArithmetic,
    UnsupportedRecursiveGroup {
        owner: solve::SolvePureCallOwnerId,
        provenance: Span,
    },
    SizeLimit,
    /// A region body was planned without the Integer intervals the Solve IR
    /// issues for it (`TypedProgram::integer_intervals`); every region the
    /// IR issues has them, so this names a broken contract.
    MissingRegionIntervals,
    /// The largest typed helper whose encoded body exceeds the function byte budget.
    FunctionBudgetExceeded {
        owner: solve::SolvePureCallOwnerId,
        provenance: Span,
        bytes: usize,
        operations: usize,
        budget: usize,
        over_budget_owners: usize,
    },
    UnsupportedOutputKind {
        owner: solve::SolvePureCallOwnerId,
        output: usize,
        kind: solve::SolvePureCallOutputKind,
        provenance: Span,
    },
    UnsupportedOperation {
        owner: solve::SolvePureCallOwnerId,
        operation: usize,
        region_path: Vec<(usize, usize)>,
        opcode: &'static str,
        provenance: Span,
    },
    /// A checked target-admission obligation was violated inside emission.
    AdmissionInvariant {
        owner: solve::SolvePureCallOwnerId,
        operation: usize,
        provenance: Span,
        message: &'static str,
    },
}

impl std::fmt::Display for TypedCallCompileError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "typed-call WASM compilation: {self:?}")
    }
}

impl std::error::Error for TypedCallCompileError {}

/// All pointers address disjoint, aligned eight-byte-cell spans in env.memory.
/// Input/output tuples retain the checked owner's declared value order and types.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedCallLayout {
    pub input_bytes: u32,
    pub output_bytes: u32,
    pub scratch_bytes: u32,
    pub inputs: Vec<solve::SolveValueType>,
    pub outputs: Vec<solve::SolvePureCallOutput>,
}

/// Bytes-only compilation never instantiates against the compiler's own memory.
#[derive(Debug)]
pub struct CompiledTypedCallWasm {
    module_bytes: Vec<u8>,
    layout: TypedCallLayout,
    faults: Vec<TypedCallFault>,
    math_imports: Vec<&'static str>,
}

impl CompiledTypedCallWasm {
    #[must_use]
    pub fn module_bytes(&self) -> &[u8] {
        &self.module_bytes
    }
    #[must_use]
    pub fn layout(&self) -> &TypedCallLayout {
        &self.layout
    }
    #[must_use]
    pub fn faults(&self) -> &[TypedCallFault] {
        &self.faults
    }
    /// Target math imports under `env`, in addition to the memory import.
    /// Bind `pow` to the target's Binary64 exponentiation intrinsic.
    #[must_use]
    pub fn math_imports(&self) -> &[&'static str] {
        &self.math_imports
    }
}

/// Compile one exact issued site, with atomic publication of its complete tuple.
/// Structured branches are lazy; checked finite folds snapshot carried tuples.
/// Carried tensors and calls use private whole-tuple snapshots.
/// Only constructor-derived fatal assigned-read predicates enter the normal
/// call profile; authored assertions retain their separate checked profile.
pub fn compile_pure_call_wasm(
    table: &solve::SolvePureCallTable,
    site: &solve::SolvePureCallSite,
) -> Result<CompiledTypedCallWasm, TypedCallCompileError> {
    compile_entry(table, site, link::AssertionMode::Standalone).map(|(artifact, _)| artifact)
}

fn compile_entry(
    table: &solve::SolvePureCallTable,
    site: &solve::SolvePureCallSite,
    mode: link::AssertionMode,
) -> Result<CompiledEntry, TypedCallCompileError> {
    let entry = entry_layout(table, site, mode)?;
    let (module, faults) = emit::compile(table, &entry.linked, site.owner())?;
    Ok(entry.finish(module, faults))
}

type CompiledEntry = (CompiledTypedCallWasm, Option<observations::ObservationPlan>);

struct LinkedEntry {
    linked: link::LinkedOwners,
    layout: TypedCallLayout,
    carrier: Option<observations::ObservationPlan>,
}

impl LinkedEntry {
    fn finish(self, module_bytes: Vec<u8>, faults: Vec<TypedCallFault>) -> CompiledEntry {
        let artifact = CompiledTypedCallWasm {
            module_bytes,
            layout: self.layout,
            faults,
            math_imports: self
                .linked
                .math_imports
                .iter()
                .map(|import| import.symbol())
                .collect(),
        };
        (artifact, self.carrier)
    }
}

fn entry_layout(
    table: &solve::SolvePureCallTable,
    site: &solve::SolvePureCallSite,
    mode: link::AssertionMode,
) -> Result<LinkedEntry, TypedCallCompileError> {
    if !table.matches_site(site) {
        return Err(TypedCallCompileError::SiteMismatch);
    }
    if table.arithmetic().real_format() != solve::SolveRealFormat::Binary64 {
        return Err(TypedCallCompileError::UnsupportedArithmetic);
    }
    let owner = table
        .owner(site.owner())
        .ok_or(TypedCallCompileError::SiteMismatch)?;
    let linked = link::LinkedOwners::construct(table, owner.id(), mode)?;
    let plan = linked.plan(owner.id())?;
    let layout = TypedCallLayout {
        input_bytes: plan.input_bytes,
        output_bytes: plan.output_bytes,
        scratch_bytes: plan.scratch_bytes,
        inputs: owner.inputs().to_vec(),
        outputs: owner.outputs().to_vec(),
    };
    let carrier = plan.observations.clone();
    Ok(LinkedEntry {
        linked,
        layout,
        carrier,
    })
}
