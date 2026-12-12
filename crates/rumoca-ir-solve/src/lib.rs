//! Solver-facing Solve IR.
//!
//! This crate contains data consumed by simulation backends after DAE-level
//! structural/lowering phases. It must stay free of DAE evaluation and phase
//! logic.

// SPEC_0021 file-size exception - split plan: extract the Solve program validation and invariant checks into ir-solve/src/program_checks.rs, leaving this file as the module facade and re-exports; tracked as RDD2/GALEC cleanup debt (SPEC_0021 follow-up).

mod affinity;
mod assertion_observation;
mod cartesian_pairs;
mod geometric_step;
mod initial_seed_rows;
mod state_derivative_sources;
pub use geometric_step::{GeometricStepPlan, QuaternionStateGroup};
mod mechanical_step;
pub use mechanical_step::{
    MechanicalDampingSource, MechanicalStepError, MechanicalStepPlan, linear_damping_sources,
};
mod certificate;
pub use cartesian_pairs::{CartesianPairError, CartesianPairPlan, direct_state_derivative_reads};
#[cfg(test)]
mod certificate_tests;
mod chart_delta;
mod compact_pattern;
#[cfg(test)]
mod compute_block_tests;
mod conditional_regions;
mod continuous_wire;
mod deferred_stores;
mod event_iteration;
mod event_writes;
mod exact_initial_values;
mod fault;
mod feature_query;
pub mod fmi;
mod initial_values;
mod initialization;
mod issued_assignment_rows;
pub use issued_assignment_rows::{IssuedAssignmentRows, IssuedAssignmentRowsError};
mod layout;
mod linear_op;
mod model;
mod parameter_classification;
mod prepared_kernel_key;
pub use prepared_kernel_key::PreparedKernelSource;
mod parameter_reads;
mod program_occurrences;
mod program_parameter_reads;
pub use program_parameter_reads::program_parameter_indices;
mod projection_stages;
mod quotient_memory;
mod refresh;
mod root_search;
mod row_constants;
mod runtime_flags;
mod scalar_names;
mod scalar_output_placements;
mod scalar_program_output_spans;
mod scalar_program_outputs;
#[cfg(test)]
mod scalar_program_tests;
mod sensitivity;
mod shape_error;
mod static_parameters;
mod storage_run_index;
mod tangent_lanes;
mod tangent_workspace;
mod typed_program;
mod variable_bounds;
mod visible;
mod wasm_capacity;
pub use wasm_capacity::{CheckedNativeWasmCapacityPolicy, NativeWasmCapacityRequest};
pub mod visitor;

use rumoca_core::{
    ExternalTableData, ProvenanceSpan, SourceId, Span, StructuredIndexDomain,
    StructuredIndexDomainError,
};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeSet, HashMap};
use std::sync::Arc;

pub use scalar_output_placements::{
    ScalarOutputPlacementView, ScalarOutputSegment, ScalarProgramOutputPlacement,
};
use scalar_output_placements::{ScalarOutputPlacements, ScalarOutputPlacementsWire};
use storage_run_index::ProducerStorage;

pub use assertion_observation::{
    AssertionCaptureSelector, AssertionProgramProof, CheckedAssertionAction,
    CheckedAssertionConversion, CheckedAssertionInvocation, CheckedAssertionMessagePart,
    ParameterAssertionReceipts, ParameterAssertionReuse, RetainedAssertionAction,
    RetainedAssertionInputError, RetainedAssertionInvocation, RetainedAssertionMessagePart,
    RetainedAssertionResolutionError, RetainedAssertionRoot, RetainedAssertionSource,
    RetainedEventInvocation, RetainedEventProgram, RetainedNativePreparation,
    RetainedNativeSchedule, RetainedNativeScheduleError, SolveAssertionObservationSite,
    SolveExecutionSource,
};
pub use certificate::{
    derive_root_reachable_runtime_rows, derive_root_relation_refresh_roles,
    derive_runtime_assignment_roles,
};
pub use chart_delta::{ChartDeltaError, ChartPlanDelta};
pub use compact_pattern::CompactPatternLayout;
pub use conditional_regions::ConditionalRegionCatalog;
pub use deferred_stores::{DeferredStores, HeldItem, HeldStore};
pub use event_writes::{EventWrites, event_writes};
pub use exact_initial_values::{
    SolveDeclarationStart, SolveExactInitialRun, SolveExactInitialValues,
};
pub use fault::{FaultClass, FaultKind};
pub use feature_query::{
    SolveEventClass, SolveFrameForm, frame_cells_bound, solve_event_class, solve_has_clocks,
    solve_has_events, solve_has_initialization, solve_has_runtime_events,
    solve_initialization_is_explicit, tensor_loads_are_single_lane,
};
pub use initial_values::{SolveInitialValueRun, SolveInitialValues, SolveInitialValuesError};
pub use layout::{
    ComponentReferenceKey, ComponentReferenceKeyError, ComponentReferenceKeyErrorKind,
    ComponentReferenceKeyPart, ComponentReferenceSubscriptKey, IndexedScalarSlot, ScalarSlot,
    VarLayout, VarLayoutShapeContractError, scalar_slot_p, scalar_slot_y,
};
pub use linear_op::{
    AssignmentProgram, CappedValue, SHARED_VALUE_REGISTER_CAP, SharedValueError,
    SharedValueSegment, SharedValueSegments, real_extremum, share_program_values,
    shared_value_proof_failures,
};
pub use linear_op::{
    BinaryOp, BlockResidualSplit, BlockResidualSplitError, CompareOp, FoldContinuation,
    FoldInitialSource, FoldTensorNode, FoldTensorUpdate, FoldTensorUpdateStore,
    FunctionConditionalArmProgram, FunctionConditionalOwnerId, FunctionConditionalProgram,
    FunctionFoldProgram, IntegerPower, IntegerPowerStep, IntegerPowerSteps, LinearOp,
    LoadIndexClass, MAX_TENSOR_LANES, MatrixProductShape, PassedCallInput, PassedCallInputSource,
    RandomGenerator, Reg, ScalarProgramRegisterError, ScalarProgramRegisterFlow, StridedOperand,
    TargetAssignmentShape, TensorConcatenateSource, TensorIndex, TensorInputKind,
    TensorUpdateSubscript, UnaryOp, load_index_classes, pack_registers, passed_pure_call_inputs,
    prune_dead_constants, prune_unread_pure_operations, prune_unread_pure_operations_publishing,
    resolve_indexed_slot, slice_to_output, slice_to_outputs,
};
pub use model::*;
pub use parameter_classification::{ExcludedParameter, ExclusionReason, ParameterClassification};
pub use parameter_reads::{ParameterSlots, read_continuous_parameter_slots, read_parameter_slots};
pub use projection_stages::{ImplicitRowTargets, ProjectionBlocks, ProjectionStage};
pub use refresh::*;
pub use root_search::{RootSearchPlan, RootSearchRole, TimeRootSign, root_neighborhoods};
pub use scalar_names::{SolveScalarNameRun, SolveScalarNames, SolveScalarNamesOverflow};
pub use scalar_program_output_spans::ScalarProgramOutputSpan;
pub use sensitivity::{
    AdmittedRelation, CheckpointPolicy, InitialSensitivityPlan, RelationOperand, SensitivityLayout,
    SensitivityParameter, SensitivityProblem, SensitivityRefusal, SettlePolicy, SwitchingValueNote,
    updates_read_algebraics,
};
pub use shape_error::{AffineTensorNodeKind, SolveProblemShapeContractError};
pub use static_parameters::ContinuousStaticParameters;
pub use tangent_lanes::{
    ColoredLaneCall, ColoredTangentPlan, TangentLaneCatalog, TangentLaneError, TangentLaneProgram,
    TangentRowSource, TornTangentPlan, TornTangentResidual, TornTangentSchedule,
    TornTangentScheduleRefusal, TornTangentSlots, TornTangentStep, tensor_lanes,
};
pub use tangent_workspace::{
    SolveTangentOccurrence, SolveTangentSchedule, SolveTangentWorkspace, SolveTangentWorkspaceError,
};
pub use typed_program::*;
pub use visible::*;
pub use visitor::{
    LinearOpSliceKind, SolveVisitor, walk_compute_block, walk_compute_node, walk_pure_call_table,
    walk_scalar_program_block, walk_solve_artifacts, walk_solve_model, walk_solve_problem,
    walk_typed_program,
};

pub use initial_seed_rows::InitialSeedRow;
pub use initialization::{
    InitializationAssignment, InitializationSolveSystem, InitializationSystemInput,
};

/// 78 checks lazy quotient root/step activation and exact inactive private holds.
/// 79 to 88 carry this lineage's native-product Solve rows on top of that.
/// 89 carries checked producer partitions within one event-iteration declaration.
/// 90 carries source-checked direct Cartesian kinematic pairs.
/// 91 carries source-bound coupled mechanical mass/damping plans.
/// 93 carries `LinearOp::TensorIntegerPower`, the elementwise literal power,
/// which renumbers every later `LinearOp` variant.
/// 94 carries the accepted-step assertion refresh plan in the refresh owners.
/// 95 nests a phasor's component scalars, which an angle may be recorded
/// without.
/// 96 carries a declaration identity as a decimal string in JSON, and an
/// equation occurrence names its declaring class instead of a scope id.
/// 97 carries the assigned states a pure call hands over and receives, so a
/// record field is checked where it is read (#686).
/// 98 carries a guarded assignment's owning periodic clocks as a sorted set
/// (`clock_owners`), so a `when`/`elsewhen` over different sample clocks is
/// owned by each and issued in the clock-partition schedule.
/// 99 carries the arithmetic a problem's rows are evaluated in (`row_arithmetic`),
/// issued from the profile the compile request gives its pure calls.
pub const SOLVE_SCHEMA_VERSION: u16 = 99;

pub fn source_span_from_offsets(source: u64, start: usize, end: usize) -> Span {
    Span::from_offsets(SourceId(source), start, end)
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ExternalTables {
    tables: Vec<ExternalTableData>,
}

impl ExternalTables {
    pub fn new(tables: Vec<ExternalTableData>) -> Self {
        Self { tables }
    }

    pub fn as_slice(&self) -> &[ExternalTableData] {
        &self.tables
    }

    pub fn is_empty(&self) -> bool {
        self.tables.is_empty()
    }

    pub fn len(&self) -> usize {
        self.tables.len()
    }
}

/// A checked block of scalar programs with exact row provenance and output identity.
///
/// Invariant-bearing columns cannot be mutated after construction:
///
/// ```compile_fail
/// use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};
///
/// let mut block = ScalarProgramBlock::default();
/// block.programs.push(vec![LinearOp::StoreOutput { src: 0 }]);
/// ```
#[derive(Clone, Debug, Default)]
pub struct ScalarProgramBlock {
    data: Arc<ScalarProgramData>,
}

#[derive(Debug, Default)]
struct ScalarProgramData {
    programs: Vec<Vec<LinearOp>>,
    program_spans: Vec<Span>,
    output_placements: ScalarOutputPlacements,
    materialized_output_indices: std::sync::OnceLock<Vec<usize>>,
    program_output_ends: Box<[usize]>,
    output_spans: Vec<Vec<Option<ScalarProgramOutputSpan>>>,
    /// Construction-owned execution capacity for each stored program.
    ///
    /// This proof is rebuilt on wire replay and deliberately is not
    /// serialized as a second source of truth.
    program_register_counts: Box<[usize]>,
    /// The component occurrence of each program (SPEC_0040 FLAT-C08): empty,
    /// or one entry per program. Only lowering sets it; every other
    /// constructor leaves it empty, so a re-cut block never carries a
    /// misaligned identity.
    program_occurrences: Box<[Option<rumoca_core::ComponentOccurrence>]>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ScalarProgramBlockWire {
    programs: Vec<Vec<LinearOp>>,
    program_spans: Vec<Span>,
    output_placements: ScalarOutputPlacementsWire,
    #[serde(default)]
    program_occurrences: Vec<Option<rumoca_core::ComponentOccurrence>>,
}

impl Serialize for ScalarProgramBlock {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        program_occurrences::ScalarProgramBlockWireRef {
            programs: &self.data.programs,
            program_spans: &self.data.program_spans,
            output_placements: self.data.output_placements.view(),
            program_occurrences: &self.data.program_occurrences,
        }
        .serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for ScalarProgramBlock {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let wire = ScalarProgramBlockWire::deserialize(deserializer)?;
        let block = Self::construct(wire.programs, wire.program_spans, wire.output_placements)
            .map_err(serde::de::Error::custom)?;
        block
            .with_program_occurrences(wire.program_occurrences)
            .map_err(serde::de::Error::custom)
    }
}

impl ScalarProgramBlock {
    /// Whether both handles retain the same complete immutable program owner.
    pub fn shares_program_owner(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.data, &other.data)
    }

    /// Constructs programs whose stored outputs use dense local indices.
    ///
    /// Provenance is mandatory at the API boundary:
    ///
    /// ```compile_fail
    /// use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};
    ///
    /// let _ = ScalarProgramBlock::with_program_spans(vec![vec![
    ///     LinearOp::Const { dst: 0, value: 1.0 },
    ///     LinearOp::StoreOutput { src: 0 },
    /// ]]);
    /// ```
    pub fn with_program_spans(
        programs: Vec<Vec<LinearOp>>,
        program_spans: Vec<Span>,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let count = stored_output_count(&programs);
        Self::construct(
            programs,
            program_spans,
            ScalarOutputPlacementsWire::Dense { count },
        )
    }

    /// A block of checked tangent-lane programs, each storing its lane-major
    /// outputs at local positions. Only these blocks carry tensor aggregates
    /// wider than two lanes; a backend without that width refuses them.
    pub fn with_tangent_lane_programs(
        programs: &[TangentLaneProgram],
        program_spans: Vec<Span>,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let operations = programs
            .iter()
            .map(|program| program.ops().to_vec())
            .collect::<Vec<_>>();
        let program_output_ends = checked_program_output_ends(&operations, &program_spans)?;
        let entries = operations
            .iter()
            .map(|ops| ScalarProgramOutputPlacement::Range(0..Self::program_output_count(ops)))
            .collect();
        validate_scalar_program_metadata_lengths(
            "ScalarProgramBlock",
            0,
            operations.len(),
            program_spans.len(),
            0,
            0,
            first_span(&program_spans),
        )?;
        let output_placements = ScalarOutputPlacements::checked(
            ScalarOutputPlacementsWire::ProgramRanges(entries),
            &program_output_ends,
            &program_spans,
        )?;
        validate_scalar_program_provenance("ScalarProgramBlock", 0, &program_spans)?;
        validate_scalar_program_outputs("ScalarProgramBlock", 0, &operations, &program_spans)?;
        let register_counts = programs
            .iter()
            .map(TangentLaneProgram::register_count)
            .collect();
        Ok(Self::from_valid_parts(
            operations,
            program_spans,
            output_placements,
            program_output_ends,
            register_counts,
        ))
    }

    /// Largest interleaved lane count of any tensor aggregate in the block:
    /// 2 for every block but a tangent-lane block. A backend compares it with
    /// the width it supports.
    #[must_use]
    pub fn max_tensor_lanes(&self) -> usize {
        self.programs()
            .iter()
            .flatten()
            .filter_map(tangent_lanes::tensor_lanes)
            .max()
            .unwrap_or(1)
    }

    pub fn with_output_indices(
        programs: Vec<Vec<LinearOp>>,
        program_spans: Vec<Span>,
        output_indices: Vec<usize>,
    ) -> Result<Self, SolveProblemShapeContractError> {
        Self::construct(
            programs,
            program_spans,
            ScalarOutputPlacementsWire::Explicit(output_indices),
        )
    }

    pub fn with_program_output_placements(
        programs: Vec<Vec<LinearOp>>,
        program_spans: Vec<Span>,
        placements: Vec<ScalarProgramOutputPlacement>,
    ) -> Result<Self, SolveProblemShapeContractError> {
        Self::construct(
            programs,
            program_spans,
            ScalarOutputPlacementsWire::ProgramRanges(placements),
        )
    }

    fn construct(
        programs: Vec<Vec<LinearOp>>,
        program_spans: Vec<Span>,
        placement_input: ScalarOutputPlacementsWire,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let program_output_ends = checked_program_output_ends(&programs, &program_spans)?;
        let count = program_output_ends.last().copied().unwrap_or(0);
        validate_scalar_program_metadata_lengths(
            "ScalarProgramBlock",
            0,
            programs.len(),
            program_spans.len(),
            count,
            count,
            first_span(&program_spans),
        )?;
        let output_placements =
            ScalarOutputPlacements::checked(placement_input, &program_output_ends, &program_spans)?;
        validate_scalar_program_provenance("ScalarProgramBlock", 0, &program_spans)?;
        validate_scalar_program_outputs("ScalarProgramBlock", 0, &programs, &program_spans)?;
        validate_function_conditional_owners("ScalarProgramBlock", 0, &programs, &program_spans)?;
        let program_register_counts = derive_scalar_program_register_counts(
            "ScalarProgramBlock",
            0,
            &programs,
            &program_spans,
        )?;
        Ok(Self::from_valid_parts(
            programs,
            program_spans,
            output_placements,
            program_output_ends,
            program_register_counts,
        ))
    }

    fn from_valid_parts(
        programs: Vec<Vec<LinearOp>>,
        program_spans: Vec<Span>,
        output_placements: ScalarOutputPlacements,
        program_output_ends: Box<[usize]>,
        program_register_counts: Box<[usize]>,
    ) -> Self {
        Self {
            data: Arc::new(ScalarProgramData {
                output_spans: scalar_program_output_spans::output_spans(
                    &programs,
                    &output_placements,
                    &program_output_ends,
                ),
                programs,
                program_spans,
                output_placements,
                program_output_ends,
                materialized_output_indices: std::sync::OnceLock::new(),
                program_register_counts,
                program_occurrences: Box::default(),
            }),
        }
    }

    /// Constructs dense-output programs owned by one exact source occurrence.
    ///
    /// A raw or dummy [`Span`] cannot cross this boundary:
    ///
    /// ```compile_fail
    /// use rumoca_core::{SourceId, Span};
    /// use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};
    ///
    /// let raw_span = Span::from_offsets(SourceId::from_source_name("fixture.mo"), 0, 1);
    /// let _ = ScalarProgramBlock::with_source_span(
    ///     vec![vec![
    ///         LinearOp::Const { dst: 0, value: 1.0 },
    ///         LinearOp::StoreOutput { src: 0 },
    ///     ]],
    ///     raw_span,
    /// );
    /// ```
    pub fn with_source_span(
        programs: Vec<Vec<LinearOp>>,
        provenance: ProvenanceSpan,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let span = provenance.span();
        let program_spans = vec![span; programs.len()];
        Self::with_program_spans(programs, program_spans)
    }

    pub fn program_span(&self, row: usize) -> Option<Span> {
        self.data.program_spans.get(row).copied()
    }

    pub fn programs(&self) -> &[Vec<LinearOp>] {
        &self.data.programs
    }

    pub fn program(&self, index: usize) -> Option<&[LinearOp]> {
        self.data.programs.get(index).map(Vec::as_slice)
    }

    pub fn program_spans(&self) -> &[Span] {
        &self.data.program_spans
    }

    /// Exact register capacity proved when this program entered the block.
    /// Whether both blocks are clones of one construction, sharing every
    /// program.
    #[must_use]
    pub fn shares_programs_with(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.data, &other.data)
    }

    pub fn program_register_count(&self, index: usize) -> Option<usize> {
        self.data.program_register_counts.get(index).copied()
    }

    pub fn output_indices(&self) -> &[usize] {
        if let ScalarOutputPlacementView::Explicit(indices) = self.output_placements() {
            return indices;
        }
        self.data
            .materialized_output_indices
            .get_or_init(|| self.data.output_placements.indices().collect())
    }

    pub fn output_placements(&self) -> ScalarOutputPlacementView<'_> {
        self.data.output_placements.view()
    }

    pub fn output_index_at(&self, ordinal: usize) -> Option<usize> {
        self.data
            .output_placements
            .index_at(ordinal, &self.data.program_output_ends)
    }

    pub fn program_output_ordinals(&self, program: usize) -> Option<std::ops::Range<usize>> {
        let end = *self.data.program_output_ends.get(program)?;
        let start = program
            .checked_sub(1)
            .map_or(0, |p| self.data.program_output_ends[p]);
        Some(start..end)
    }

    pub fn program_contiguous_output_range(
        &self,
        program: usize,
    ) -> Option<std::ops::Range<usize>> {
        let ordinals = self.program_output_ordinals(program)?;
        let span = self.data.output_placements.span_for_ordinals(
            ordinals.start,
            ordinals.len(),
            &self.data.program_output_ends,
        )?;
        if span.count() > 1 && (span.descending() || span.stride() != 1) {
            return None;
        }
        Some(span.start()..span.start().checked_add(span.count())?)
    }

    pub fn first_source_span(&self) -> Option<Span> {
        self.data.program_spans.first().copied()
    }

    /// Number of `StoreOutput` ops in a single program.
    ///
    /// A program may emit more than one output: matmul/linsolve nodes lower to
    /// one self-contained program that computes its operands once and stores
    /// every result via consecutive `StoreOutput` ops.
    pub fn program_output_count(program: &[LinearOp]) -> usize {
        checked_program_output_count(program).unwrap_or(usize::MAX)
    }

    /// Source-store cardinality, including native ranges, or `None` on overflow.
    /// This arithmetic query does not issue a checked program or placement proof.
    pub fn checked_program_output_count(program: &[LinearOp]) -> Option<usize> {
        checked_program_output_count(program)
    }

    /// Total number of `StoreOutput` ops produced by this block.
    pub fn stored_output_count(&self) -> usize {
        self.data.output_placements.count()
    }

    pub fn uses_linear_solve_component(&self) -> bool {
        self.data
            .programs
            .iter()
            .any(|program| linear_ops_use_linear_solve_component(program))
    }

    /// Map a dense output slot to the program that produces it.
    ///
    /// `output_indices` may be sparse, so this first maps the output slot to
    /// its stored-output ordinal and then finds the owning program.
    pub fn program_index_for_output(&self, output: usize) -> Option<usize> {
        self.output_position(output).map(|(program, _)| program)
    }

    /// The program that produces dense output slot `output` and the position
    /// of that output among the program's own stored outputs.
    pub fn output_position(&self, output: usize) -> Option<(usize, usize)> {
        let ordinal = self
            .data
            .output_placements
            .ordinal_for_output(output, &self.data.program_output_ends)?;
        let program = self
            .data
            .program_output_ends
            .partition_point(|&end| end <= ordinal);
        let start = program
            .checked_sub(1)
            .map_or(0, |previous| self.data.program_output_ends[previous]);
        Some((program, ordinal - start))
    }

    /// Source span for a dense output slot, looked up via its owning program.
    ///
    /// All outputs of a matmul/linsolve program share the node's span, matching
    /// the pre-existing per-node span attribution.
    pub fn span_for_output(&self, output: usize) -> Option<Span> {
        let program_index = self.program_index_for_output(output)?;
        self.program_span(program_index)
    }

    pub fn len(&self) -> usize {
        self.output_count()
    }

    pub fn row_count(&self) -> usize {
        self.data.programs.len()
    }

    pub fn output_count(&self) -> usize {
        self.data
            .output_placements
            .maximum()
            .map_or(0, |index| index + 1)
    }

    pub fn uses_local_contiguous_output_indices(&self) -> bool {
        self.data.output_placements.is_dense()
    }

    pub fn compute_block_output_indices(
        &self,
        context: &str,
        node_index: usize,
        output_cursor: usize,
    ) -> Result<Vec<usize>, SolveProblemShapeContractError> {
        if self.uses_local_contiguous_output_indices() {
            let end = output_cursor
                .checked_add(self.stored_output_count())
                .ok_or_else(|| {
                    output_index_overflow(context, node_index, self.first_program_span())
                })?;
            Ok((output_cursor..end).collect())
        } else {
            Ok(self.data.output_placements.indices().collect())
        }
    }

    pub fn advance_compute_block_output_cursor(
        &self,
        context: &str,
        node_index: usize,
        output_cursor: usize,
    ) -> Result<usize, SolveProblemShapeContractError> {
        if self.uses_local_contiguous_output_indices() {
            return output_cursor
                .checked_add(self.stored_output_count())
                .ok_or_else(|| {
                    output_index_overflow(context, node_index, self.first_program_span())
                });
        }
        let Some(max_index) = self.data.output_placements.maximum() else {
            return Ok(output_cursor);
        };
        let next = max_index
            .checked_add(1)
            .ok_or_else(|| output_index_overflow(context, node_index, self.first_program_span()))?;
        Ok(output_cursor.max(next))
    }

    pub fn is_empty(&self) -> bool {
        self.data.programs.is_empty()
    }

    fn first_program_span(&self) -> Option<Span> {
        self.first_source_span()
    }
}

fn first_span(spans: &[Span]) -> Option<Span> {
    spans.first().copied()
}

fn checked_program_output_count(program: &[LinearOp]) -> Option<usize> {
    program.iter().try_fold(0usize, |count, op| {
        count.checked_add(match op {
            LinearOp::StoreOutput { .. } => 1,
            LinearOp::StoreOutputRange { count, .. } => *count,
            _ => 0,
        })
    })
}

fn stored_output_count(programs: &[Vec<LinearOp>]) -> usize {
    programs
        .iter()
        .map(|program| ScalarProgramBlock::program_output_count(program))
        .fold(0usize, usize::saturating_add)
}

fn checked_program_output_ends(
    programs: &[Vec<LinearOp>],
    spans: &[Span],
) -> Result<Box<[usize]>, SolveProblemShapeContractError> {
    let mut end = 0usize;
    programs
        .iter()
        .enumerate()
        .map(|(program, ops)| {
            end = checked_program_output_count(ops)
                .and_then(|count| end.checked_add(count))
                .ok_or_else(|| {
                    output_index_overflow(
                        "ScalarProgramBlock",
                        program,
                        spans.get(program).copied(),
                    )
                })?;
            Ok(end)
        })
        .collect()
}

fn validate_scalar_program_provenance(
    context: &str,
    node_index: usize,
    program_spans: &[Span],
) -> Result<(), SolveProblemShapeContractError> {
    let Some(program_index) = program_spans.iter().position(Span::is_dummy) else {
        return Ok(());
    };
    Err(
        SolveProblemShapeContractError::ScalarProgramMissingProvenance {
            context: context.to_string(),
            node_index,
            program_index,
        },
    )
}

fn validate_scalar_program_metadata_lengths(
    context: impl Into<String>,
    node_index: usize,
    programs: usize,
    spans: usize,
    stored_outputs: usize,
    output_indices: usize,
    span: Option<Span>,
) -> Result<(), SolveProblemShapeContractError> {
    let context = context.into();
    if spans != programs {
        return Err(SolveProblemShapeContractError::ScalarProgramSpanMismatch {
            context,
            node_index,
            programs,
            spans,
            span,
        });
    }
    if output_indices != stored_outputs {
        return Err(
            SolveProblemShapeContractError::ScalarProgramOutputIndexMismatch {
                context,
                node_index,
                programs: stored_outputs,
                output_indices,
                span,
            },
        );
    }
    Ok(())
}

fn validate_scalar_program_outputs(
    context: &str,
    node_index: usize,
    programs: &[Vec<LinearOp>],
    program_spans: &[Span],
) -> Result<(), SolveProblemShapeContractError> {
    let Some(program_index) = programs
        .iter()
        .position(|program| ScalarProgramBlock::program_output_count(program) == 0)
    else {
        return Ok(());
    };
    let span = program_spans.get(program_index).copied();
    Err(SolveProblemShapeContractError::ScalarProgramMissingOutput {
        context: context.to_string(),
        node_index,
        program_index,
        span,
    })
}

pub(crate) fn derive_scalar_program_register_counts(
    context: &str,
    node_index: usize,
    programs: &[Vec<LinearOp>],
    program_spans: &[Span],
) -> Result<Box<[usize]>, SolveProblemShapeContractError> {
    // The enclosing constructor has already proved that each issued owner id
    // denotes one exact body, so replay that body once even when wire decoding
    // reconstructed several equal `Arc` allocations for its references.
    let mut validation = linear_op::ScalarProgramValidationCache::for_checked_owner_table();
    let mut register_counts = Vec::with_capacity(programs.len());
    for (program_index, program) in programs.iter().enumerate() {
        let flow = match ScalarProgramRegisterFlow::derive_with_cache(program, &mut validation) {
            Ok(flow) => flow,
            Err(error) => {
                let span = program_spans.get(program_index).copied();
                return Err(SolveProblemShapeContractError::ScalarProgramRegisterFlow {
                    context: context.to_string(),
                    node_index,
                    program_index,
                    error,
                    span,
                });
            }
        };
        register_counts.push(flow.register_count());
    }
    Ok(register_counts.into_boxed_slice())
}

fn validate_function_conditional_owners(
    context: &str,
    node_index: usize,
    programs: &[Vec<LinearOp>],
    program_spans: &[Span],
) -> Result<(), SolveProblemShapeContractError> {
    fn visit<'a>(
        operations: &'a [LinearOp],
        owners: &mut HashMap<FunctionConditionalOwnerId, &'a FunctionConditionalProgram>,
    ) -> Option<u64> {
        for operation in operations {
            let mismatched = match operation {
                LinearOp::FunctionConditional { program, .. } => visit_conditional(program, owners),
                LinearOp::FunctionFold { program, .. }
                | LinearOp::GuardedFunctionFold { program, .. }
                | LinearOp::StoreOutputFunctionFold { program, .. } => {
                    program.regions().find_map(|region| visit(region, owners))
                }
                _ => None,
            };
            if mismatched.is_some() {
                return mismatched;
            }
        }
        None
    }

    /// Claims the conditional body for its owner id, then walks its arms and
    /// fallback in construction order.
    fn visit_conditional<'a>(
        program: &'a FunctionConditionalProgram,
        owners: &mut HashMap<FunctionConditionalOwnerId, &'a FunctionConditionalProgram>,
    ) -> Option<u64> {
        if let Some(owner) = claim_conditional_owner(program, owners) {
            return Some(owner);
        }
        for arm in &program.arms {
            if let Some(owner) =
                visit(&arm.condition, owners).or_else(|| visit(&arm.result, owners))
            {
                return Some(owner);
            }
        }
        visit(&program.fallback, owners)
    }

    /// Records the first checked body seen for an owner id, reporting the owner
    /// when a later body claims the same id with different contents.
    fn claim_conditional_owner<'a>(
        program: &'a FunctionConditionalProgram,
        owners: &mut HashMap<FunctionConditionalOwnerId, &'a FunctionConditionalProgram>,
    ) -> Option<u64> {
        let owner = program.owner?;
        let Some(previous) = owners.get(&owner) else {
            owners.insert(owner, program);
            return None;
        };
        if !std::ptr::eq(*previous, program) && *previous != program {
            return Some(owner.get());
        }
        None
    }

    let mut owners = HashMap::new();
    for (program_index, program) in programs.iter().enumerate() {
        if let Some(owner) = visit(program, &mut owners) {
            return Err(
                SolveProblemShapeContractError::FunctionConditionalOwnerMismatch {
                    context: context.to_string(),
                    node_index,
                    owner,
                    program_index,
                    span: program_spans.get(program_index).copied(),
                },
            );
        }
    }
    Ok(())
}

mod index_intervals;
pub use index_intervals::{IndexIntervals, SettledIntervals};
mod register_versions;
mod root_storage;
pub use root_storage::{RootRegisterLayout, RootRegisterTarget};
mod structural_pattern;
pub use register_versions::{
    BorrowedCallInput, BorrowedCallInputs, BorrowedParameterGathers, RegisterOperandPiece,
    RegisterOperationVersions, RegisterVersionProgram, ScalarBooleanCall, ScalarCallDemand,
};
pub use structural_pattern::{
    ColoredStructuralPattern, ColumnColoring, ExecutionYReadPrefix, KinematicStates,
    NonKinematicReason, PatternDerivation, PatternProvenance, ScalarProgramExecutionYDependency,
    StateJacobianCompactConstruction, StateJacobianCompactInput, StateJacobianProduct,
    StateJacobianProductConstruction, StateJacobianProductConstructionError,
    StateJacobianProductDomain, StateJacobianProductInput, StateJacobianProductValue,
    StructuralPattern, StructuralPatternError, StructuralPatternView,
};

#[cfg(test)]
pub(crate) fn fixture_pattern(rows: usize, columns: usize, diagonal: bool) -> StructuralPattern {
    let dependencies = (0..rows)
        .map(|row| {
            if diagonal {
                (row < columns).then_some(row).into_iter().collect()
            } else {
                (0..columns).collect()
            }
        })
        .collect::<Vec<_>>();
    let provenance = PatternProvenance::derived(
        PatternDerivation::TensorOperand,
        Span::from_offsets(
            SourceId::from_source_name("solve_ir_pattern_fixture.mo"),
            0,
            1,
        ),
    )
    .expect("fixture provenance");
    StructuralPattern::from_row_dependencies(rows, columns, &dependencies, provenance)
        .expect("fixture pattern")
}

mod solver_views;
mod tensor;
use tensor::output_index_overflow;
pub use tensor::{
    AdjointMatrixProduct, AffineStencilConstStride, AffineStencilConstStrideTerm,
    AffineStencilIndexStrideTerm, AffineStencilLoadStride, ComputeBlock, ComputeNode,
    ComputeNodeCounts, ComputeOutputImage, ComputeOutputPlacement, ComputeSourceView,
    DirectMatrixPullback, DispatchBounds, MatrixInputView, MatrixPullbackLayout,
    NativeDispatchEntry, NativeDispatchError, NativeDispatchFamily, NativeDispatchGeometry,
    ScalarFallback, TensorElementType, TensorLayout, TensorNodeMetadata, TensorOutputMap,
    TensorOutputMapError, TensorSource,
};

#[cfg(test)]
mod tests;

#[derive(Clone, Debug, Serialize)]
pub struct SolveProblem {
    pub schema_version: u16,
    pub layout: VarLayout,
    pub solve_layout: SolveLayout,
    pub cartesian_pairs: Option<CartesianPairPlan>,
    pub mechanical_step: Option<MechanicalStepPlan>,
    pub continuous: ContinuousSolveSystem,
    pub initialization: InitializationSolveSystem,
    pub discrete: DiscreteSolveSystem,
    pub events: SolveEventPartition,
    pub clocks: SolveClockPartition,
    /// The arithmetic every row program is evaluated in (its Real format and
    /// Integer domain), issued at lowering from the compile request.
    pub row_arithmetic: SolveArithmeticProfile,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SolveProblemWire {
    schema_version: u16,
    layout: VarLayout,
    solve_layout: SolveLayout,
    cartesian_pairs: Option<CartesianPairPlan>,
    mechanical_step: Option<MechanicalStepPlan>,
    continuous: ContinuousSolveSystem,
    initialization: InitializationSolveSystem,
    discrete: DiscreteSolveSystem,
    events: SolveEventPartition,
    clocks: SolveClockPartition,
    row_arithmetic: SolveArithmeticProfile,
}

impl Default for SolveProblem {
    fn default() -> Self {
        Self {
            schema_version: SOLVE_SCHEMA_VERSION,
            layout: VarLayout::default(),
            solve_layout: SolveLayout::default(),
            cartesian_pairs: None,
            mechanical_step: None,
            continuous: ContinuousSolveSystem::default(),
            initialization: InitializationSolveSystem::default(),
            discrete: DiscreteSolveSystem::default(),
            events: SolveEventPartition::default(),
            clocks: SolveClockPartition::default(),
            row_arithmetic: SolveArithmeticProfile::BINARY64,
        }
    }
}

impl<'de> Deserialize<'de> for SolveProblem {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let wire = SolveProblemWire::deserialize(deserializer)?;
        if wire.schema_version != SOLVE_SCHEMA_VERSION {
            return Err(serde::de::Error::custom(format!(
                "unsupported Solve schema_version {}; expected {}",
                wire.schema_version, SOLVE_SCHEMA_VERSION
            )));
        }

        let mut problem = Self {
            schema_version: wire.schema_version,
            layout: wire.layout,
            solve_layout: wire.solve_layout,
            cartesian_pairs: wire.cartesian_pairs,
            mechanical_step: wire.mechanical_step,
            continuous: wire.continuous,
            initialization: wire.initialization,
            discrete: wire.discrete,
            events: wire.events,
            clocks: wire.clocks,
            row_arithmetic: wire.row_arithmetic,
        };
        problem
            .continuous
            .refresh_owners
            .rebuild_exact_assignment_programs(&problem.continuous.implicit_rhs)
            .map_err(serde::de::Error::custom)?;
        if problem
            .continuous
            .refresh_owners
            .has_compact_source_recipe()
        {
            issue_native_assignment_schedule(&mut problem);
        }
        problem.validate().map_err(serde::de::Error::custom)?;
        // The native value schedule is issued from the checked canonical rows.
        if !problem
            .continuous
            .refresh_owners
            .has_compact_source_recipe()
        {
            issue_native_assignment_schedule(&mut problem);
        }
        Ok(problem)
    }
}

impl SolveProblem {
    /// Build a continuous-only problem from one checked derivative program and
    /// the variable layout that program addresses.
    ///
    /// The layout is a required input rather than a default: the derivative
    /// seed space is `y_scalars + p_scalars` wide and parameter seeds start at
    /// `y_scalars`, so a layout that does not own the program's own `Y`/`P`
    /// loads silently aliases derivative columns. The state extent is taken
    /// from the program's checked output count, and the finished problem is
    /// validated before it is returned.
    ///
    /// Every solver coordinate of such a problem is a state, so the layout's
    /// `Y` storage must be exactly the states, each named by one scalar
    /// binding; those names become the solver coordinates. A layout with more
    /// or fewer `Y` scalars than states, or with an unnamed state slot, is
    /// refused.
    pub fn with_derivative_rhs(
        derivative_rhs: ComputeBlock,
        layout: VarLayout,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let state_scalar_count = derivative_rhs.output_count("continuous.derivative_rhs")?;
        layout.validate_named_y_coverage(state_scalar_count)?;
        let problem = Self {
            layout,
            solve_layout: SolveLayout {
                state_scalar_count,
                ..SolveLayout::default()
            },
            continuous: ContinuousSolveSystem {
                derivative_rhs,
                ..ContinuousSolveSystem::default()
            },
            ..Self::default()
        };
        problem.validate()?;
        Ok(problem)
    }

    pub fn compute_node_counts(&self) -> ComputeNodeCounts {
        let mut counts = self.continuous.implicit_rhs.compute_node_counts();
        counts.add_assign(self.continuous.residual.compute_node_counts());
        counts.add_assign(self.continuous.manifold_residual.compute_node_counts());
        counts.add_assign(self.continuous.derivative_rhs.compute_node_counts());
        counts
    }

    pub fn uses_linear_solve_component(&self) -> bool {
        self.continuous.implicit_rhs.uses_linear_solve_component()
            || self.continuous.residual.uses_linear_solve_component()
            || self
                .continuous
                .manifold_residual
                .uses_linear_solve_component()
            || self.continuous.derivative_rhs.uses_linear_solve_component()
    }

    pub fn validate_shape_contract(&self) -> Result<(), SolveProblemShapeContractError> {
        if self.schema_version != SOLVE_SCHEMA_VERSION {
            return Err(SolveProblemShapeContractError::SchemaVersion {
                actual: self.schema_version,
                expected: SOLVE_SCHEMA_VERSION,
            });
        }
        self.layout
            .validate_shape_contract()
            .map_err(SolveProblemShapeContractError::Layout)?;
        validate_variable_storage_runs(self)?;
        row_constants::validate_row_constants(self)?;
        runtime_flags::validate(self)?;
        self.validate_solver_storage()?;
        validate_event_iteration_plan(self)?;
        validate_continuous_system_shape(self)?;
        if let Some(plan) = &self.cartesian_pairs {
            if plan.state_count() != self.solve_layout.state_scalar_count()
                || !self.continuous.manifold_residual.is_empty()
                || !self.continuous.reduced_chart_set.charts.is_empty()
            {
                return Err(SolveProblemShapeContractError::SolverStorage {
                    detail: "Cartesian plan state extent differs from the source".into(),
                });
            }
            plan.validate(&self.continuous.derivative_rhs)
                .map_err(|error| SolveProblemShapeContractError::SolverStorage {
                    detail: error.to_string(),
                })?;
        }
        if let Some(plan) = &self.mechanical_step {
            if self.cartesian_pairs.as_ref() != Some(plan.cartesian()) {
                return Err(SolveProblemShapeContractError::SolverStorage {
                    detail: "mechanical plan differs from its checked kinematic owner".into(),
                });
            }
            plan.validate(&self.continuous.derivative_rhs)
                .map_err(|error| SolveProblemShapeContractError::SolverStorage {
                    detail: error.to_string(),
                })?;
        }
        validate_initialization_system_shape(self)?;
        validate_discrete_system_shape(self)?;
        validate_event_partition_shape(self)?;
        Ok(())
    }

    /// Validate the complete finalized Solve-IR stage contract.
    pub fn validate(&self) -> Result<(), SolveProblemShapeContractError> {
        self.validate_shape_contract()
    }
}

/// An owned, immutable model that has passed the complete Solve contract.
pub struct ValidatedSolveModel(SolveModel);

impl ValidatedSolveModel {
    pub fn new(model: SolveModel) -> Result<Self, SolveProblemShapeContractError> {
        model.validate()?;
        Ok(Self(model))
    }

    pub fn into_model(self) -> SolveModel {
        self.0
    }
}

impl SolveModel {
    /// Validate the finalized model, including every issued pure-call
    /// reference against this model's sole checked owner table.
    pub fn validate(&self) -> Result<(), SolveProblemShapeContractError> {
        self.problem.validate()?;
        self.visible_projection
            .validate_against(&self.problem)
            .map_err(|error| SolveProblemShapeContractError::SolverStorage {
                detail: error.to_string(),
            })?;
        let mut validator = ModelPureCallSiteValidator::new(&self.problem, &self.pure_calls);
        validator.visit_solve_model(self)
    }
}

/// Prove that every pure-call reference already present in a finalized Solve
/// problem belongs to, and exactly matches, its sole model-level owner table.
pub fn validate_problem_pure_call_sites(
    problem: &SolveProblem,
    table: &SolvePureCallTable,
) -> Result<(), SolveProblemShapeContractError> {
    problem.validate()?;
    validate_problem_call_references(problem, table)
}

/// Check call-table membership during construction, before refresh owners and
/// artifacts exist. This does not prove the finalized problem shape contract.
pub fn validate_problem_call_references(
    problem: &SolveProblem,
    table: &SolvePureCallTable,
) -> Result<(), SolveProblemShapeContractError> {
    let mut validator = ModelPureCallSiteValidator::new(problem, table);
    validator.visit_solve_problem(problem)
}

struct ModelPureCallSiteValidator<'model> {
    table: &'model SolvePureCallTable,
    events: &'model SolveEventPartition,
    observation_allowed: bool,
}

impl SolveVisitor for ModelPureCallSiteValidator<'_> {
    type Error = SolveProblemShapeContractError;

    fn visit_scalar_program_block(
        &mut self,
        block: &ScalarProgramBlock,
    ) -> Result<(), Self::Error> {
        let previous = self.observation_allowed;
        self.observation_allowed = std::ptr::eq(block, &self.events.root_conditions)
            || std::ptr::eq(block, &self.events.action_conditions);
        let result = visitor::walk_scalar_program_block(self, block);
        self.observation_allowed = previous;
        result
    }

    fn visit_linear_op_slice(
        &mut self,
        kind: LinearOpSliceKind,
        ops: &[LinearOp],
    ) -> Result<(), Self::Error> {
        let mut checked_program = None;
        for (index, operation) in ops.iter().enumerate() {
            if let LinearOp::PureCallObservation { site, .. } = operation
                && (!self.observation_allowed
                    || !admitted_assertion_observation(
                        self.table,
                        &self.events.actions,
                        ops,
                        index,
                        &mut checked_program,
                    ))
            {
                return Err(SolveProblemShapeContractError::PureCallSiteMismatch {
                    context: "checked event-action assertion observation",
                    owner: site.value_site().owner().index(),
                    span: linear_op_slice_span(kind),
                });
            }
        }
        visitor::walk_linear_op_slice(self, kind, ops)
    }

    fn visit_event_transaction_program(
        &mut self,
        _index: usize,
        program: &EventTransactionProgram,
    ) -> Result<(), Self::Error> {
        self.require_site(
            "discrete.event_transactions",
            program.site(),
            Some(program.span()),
        )
    }

    fn visit_linear_op(
        &mut self,
        kind: LinearOpSliceKind,
        _op_index: usize,
        op: &LinearOp,
    ) -> Result<(), Self::Error> {
        if let LinearOp::PureCall { site, .. } = op {
            self.require_site(
                "SolveModel scalar program",
                site,
                linear_op_slice_span(kind),
            )?;
        }
        Ok(())
    }
}

impl<'model> ModelPureCallSiteValidator<'model> {
    fn new(problem: &'model SolveProblem, table: &'model SolvePureCallTable) -> Self {
        Self {
            table,
            events: &problem.events,
            observation_allowed: false,
        }
    }

    fn require_site(
        &self,
        context: &'static str,
        site: &SolvePureCallSite,
        span: Option<Span>,
    ) -> Result<(), SolveProblemShapeContractError> {
        if self.table.matches_site(site) {
            return Ok(());
        }
        Err(SolveProblemShapeContractError::PureCallSiteMismatch {
            context,
            owner: site.owner().index(),
            span,
        })
    }
}

fn admitted_assertion_observation<'program>(
    table: &'program SolvePureCallTable,
    actions: &'program [SolveEventAction],
    ops: &'program [LinearOp],
    index: usize,
    checked: &mut Option<assertion_observation::CheckedAssertionProgram<'program>>,
) -> bool {
    if checked.is_none() {
        *checked = assertion_observation::CheckedAssertionProgram::new(ops);
    }
    checked
        .as_ref()
        .and_then(|program| program.invocation(table, index, actions))
        .is_some()
}

const fn linear_op_slice_span(kind: LinearOpSliceKind) -> Option<Span> {
    match kind {
        LinearOpSliceKind::ScalarProgram { span, .. } => span,
        LinearOpSliceKind::GuardedAssignmentProgram { span, .. }
        | LinearOpSliceKind::MatMulLhs { span, .. }
        | LinearOpSliceKind::MatMulRhs { span, .. }
        | LinearOpSliceKind::LinSolveSetup { span, .. }
        | LinearOpSliceKind::MapBase { span, .. }
        | LinearOpSliceKind::AffineStencilBase { span, .. } => Some(span),
    }
}

fn validate_variable_storage_runs(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    if problem.solve_layout.variable_storage_runs.len()
        != problem.solve_layout.variable_declarations.len()
    {
        return Err(variable_storage_contract(
            0,
            "storage and declaration catalogs have different lengths",
        ));
    }
    for (variable, storage) in problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .copied()
        .enumerate()
    {
        let declaration = problem.solve_layout.variable_declarations[variable];
        if storage.role != declaration.role() || storage.value_kind != declaration.value_kind() {
            return Err(variable_storage_contract(
                variable,
                "storage role or kind disagrees with its immutable declaration",
            ));
        }
        let role_uses_p = matches!(
            storage.role,
            SolveVariableStorageRole::Parameter
                | SolveVariableStorageRole::Constant
                | SolveVariableStorageRole::ExternalInput
                | SolveVariableStorageRole::DiscreteReal
                | SolveVariableStorageRole::DiscreteValue
        );
        let (base, extent, base_uses_p) = match storage.base {
            ScalarSlot::P { index, .. } => (index, problem.layout.p_scalars(), true),
            ScalarSlot::Y { index, .. } => (index, problem.layout.y_scalars(), false),
            ScalarSlot::Time | ScalarSlot::Constant(_) => {
                return Err(variable_storage_contract(
                    variable,
                    "storage base is not a mutable Y/P coordinate",
                ));
            }
        };
        if role_uses_p != base_uses_p {
            return Err(variable_storage_contract(
                variable,
                "storage column disagrees with its typed variable role",
            ));
        }
        let kind_matches_role = match storage.role {
            SolveVariableStorageRole::State
            | SolveVariableStorageRole::Algebraic
            | SolveVariableStorageRole::Output
            | SolveVariableStorageRole::DiscreteReal => {
                storage.value_kind == SolveVariableValueKind::Real
            }
            SolveVariableStorageRole::DiscreteValue => matches!(
                storage.value_kind,
                SolveVariableValueKind::Integer
                    | SolveVariableValueKind::Boolean
                    | SolveVariableValueKind::Enumeration
            ),
            SolveVariableStorageRole::Parameter
            | SolveVariableStorageRole::Constant
            | SolveVariableStorageRole::ExternalInput => true,
        };
        if !kind_matches_role {
            return Err(variable_storage_contract(
                variable,
                "value kind disagrees with its typed variable role",
            ));
        }
        if !variable_time_domain_matches_role(declaration, storage.role) {
            return Err(variable_storage_contract(
                variable,
                "effective time domain disagrees with its typed variable role",
            ));
        }
        let end = base.checked_add(storage.scalar_count).ok_or_else(|| {
            variable_storage_contract(variable, "storage scalar range overflowed")
        })?;
        if end > extent {
            return Err(variable_storage_contract(
                variable,
                "storage scalar range exceeds its Y/P column",
            ));
        }
    }
    Ok(())
}

fn variable_time_domain_matches_role(
    declaration: SolveVariableDeclaration,
    role: SolveVariableStorageRole,
) -> bool {
    match role {
        SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant => {
            declaration.time_domain() == SolveVariableTimeDomain::Static
        }
        SolveVariableStorageRole::DiscreteReal | SolveVariableStorageRole::DiscreteValue => {
            declaration.time_domain() == SolveVariableTimeDomain::EventDiscrete
        }
        SolveVariableStorageRole::Algebraic | SolveVariableStorageRole::Output => matches!(
            declaration.time_domain(),
            SolveVariableTimeDomain::ContinuousTime | SolveVariableTimeDomain::EventDiscontinuous
        ),
        SolveVariableStorageRole::ExternalInput | SolveVariableStorageRole::State => {
            declaration.time_domain() == SolveVariableTimeDomain::ContinuousTime
        }
    }
}

fn variable_storage_contract(
    variable: usize,
    detail: &'static str,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::DiscreteCertificate {
        context: "solve_layout.variable_storage_runs",
        row: variable,
        detail,
        span: None,
    }
}

#[derive(Default)]
struct EventIterationClaims {
    partitions: BTreeSet<usize>,
    covered_variables: BTreeSet<usize>,
    covered_bindings: BTreeSet<usize>,
    current_indices: BTreeSet<usize>,
    pre_indices: BTreeSet<usize>,
    scalar_rows: BTreeSet<usize>,
    structured_updates: BTreeSet<usize>,
    guarded_ranges: BTreeSet<(usize, usize)>,
    transaction_targets: BTreeSet<(usize, usize)>,
}

fn validate_event_iteration_plan(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let expected_variables = layout
        .variable_storage_runs
        .iter()
        .enumerate()
        .filter_map(|(variable, storage)| {
            (storage.scalar_count != 0 && storage.event_iteration_kind().is_some())
                .then_some(variable)
        })
        .collect::<BTreeSet<_>>();
    let mut claims = EventIterationClaims::default();
    validate_event_transaction_producer_coverage(problem, &mut claims)?;
    for (row, run) in problem
        .discrete
        .event_iteration_plan
        .runs
        .iter()
        .enumerate()
    {
        validate_event_iteration_run(problem, row, run, &mut claims)?;
    }
    if claims.covered_variables != expected_variables {
        return Err(event_iteration_contract(
            0,
            "plan is not a reverse bijection over typed discrete variable owners",
        ));
    }
    if claims.partitions.len() != problem.discrete.event_iteration_plan.partitions.len() {
        return Err(event_iteration_contract(
            0,
            "event-iteration partition table contains unclaimed entries",
        ));
    }
    validate_scalar_event_producers(problem, &claims.scalar_rows)?;
    quotient_memory::validate(problem)?;
    validate_structured_event_producers(problem, &claims.structured_updates)?;
    validate_guarded_event_producers(problem, &claims.guarded_ranges)?;
    validate_event_transaction_target_claims(problem, &claims.transaction_targets)
}

fn validate_event_iteration_run(
    problem: &SolveProblem,
    row: usize,
    run: &EventIterationRun,
    claims: &mut EventIterationClaims,
) -> Result<(), SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let storage = layout
        .variable_storage_runs
        .get(run.variable)
        .ok_or_else(|| event_iteration_contract(row, "variable owner is out of bounds"))?;
    if storage.event_iteration_kind().is_none() {
        return Err(event_iteration_contract(
            row,
            "variable owner is not a typed discrete coordinate",
        ));
    }
    if !claims.covered_variables.insert(run.variable) {
        return Err(event_iteration_contract(
            row,
            "variable owner is duplicated",
        ));
    }
    if storage.scalar_count == 0 {
        return Err(event_iteration_contract(row, "run is empty"));
    }
    let current_base = validate_event_iteration_bindings(problem, row, run, *storage, claims)?;
    validate_event_iteration_owner(problem, row, run, *storage, current_base, claims)
}

fn validate_event_iteration_bindings(
    problem: &SolveProblem,
    row: usize,
    run: &EventIterationRun,
    storage: SolveVariableStorageRun,
    claims: &mut EventIterationClaims,
) -> Result<usize, SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let end = run
        .pre_binding_start
        .checked_add(storage.scalar_count)
        .ok_or_else(|| event_iteration_contract(row, "binding range overflowed"))?;
    let bindings = layout
        .pre_param_bindings
        .get(run.pre_binding_start..end)
        .ok_or_else(|| event_iteration_contract(row, "binding range is out of bounds"))?;
    let ScalarSlot::P {
        index: current_base,
        ..
    } = storage.base
    else {
        return Err(event_iteration_contract(
            row,
            "typed discrete coordinate is not P-backed",
        ));
    };
    let mut pre_base = None;
    let mut overlapping = false;
    for (offset, binding) in bindings.iter().enumerate() {
        let binding_index = run.pre_binding_start + offset;
        if !claims.covered_bindings.insert(binding_index) {
            return Err(event_iteration_contract(row, "binding ranges overlap"));
        }
        if binding.clock_schedule.is_some() {
            return Err(event_iteration_contract(
                row,
                "run contains a clocked previous binding",
            ));
        }
        let PreParamSource::P { index: current } = binding.source else {
            return Err(event_iteration_contract(
                row,
                "run source is not a discrete P slot",
            ));
        };
        let expected_pre = pre_base
            .get_or_insert(binding.dest_p_index)
            .checked_add(offset);
        if current_base.checked_add(offset) != Some(current)
            || expected_pre != Some(binding.dest_p_index)
        {
            return Err(event_iteration_contract(
                row,
                "run bindings are not contiguous",
            ));
        }
        validate_indices(
            "discrete.event_iteration_plan.current",
            &[current],
            problem.layout.p_scalars(),
        )?;
        validate_indices(
            "discrete.event_iteration_plan.pre",
            &[binding.dest_p_index],
            problem.layout.p_scalars(),
        )?;
        if !claims.current_indices.insert(current)
            || !claims.pre_indices.insert(binding.dest_p_index)
        {
            return Err(event_iteration_contract(
                row,
                "current or pre lanes are duplicated",
            ));
        }
        // The two sets were disjoint before this run, so a shared lane is one a
        // lane of this run added to the opposite set.
        overlapping |= claims.pre_indices.contains(&current)
            || claims.current_indices.contains(&binding.dest_p_index);
    }
    if overlapping {
        return Err(event_iteration_contract(
            row,
            "current and pre lanes overlap",
        ));
    }
    Ok(current_base)
}

fn validate_event_iteration_owner(
    problem: &SolveProblem,
    row: usize,
    run: &EventIterationRun,
    storage: SolveVariableStorageRun,
    current_base: usize,
    claims: &mut EventIterationClaims,
) -> Result<(), SolveProblemShapeContractError> {
    match run.owner {
        EventIterationOwner::Partitioned {
            first_partition,
            partition_count,
        } => {
            event_iteration::validate_partitioned_owner(
                problem,
                row,
                run,
                storage,
                current_base,
                (first_partition, partition_count),
                claims,
            )?;
        }
        EventIterationOwner::Hold => {
            if storage.role != SolveVariableStorageRole::DiscreteReal {
                return Err(event_iteration_contract(
                    row,
                    "only ordinary discrete Real runs may hold",
                ));
            }
        }
        EventIterationOwner::ScalarRows { start_row } => {
            validate_scalar_event_owner(
                problem,
                row,
                start_row,
                storage.scalar_count,
                current_base,
                &mut claims.scalar_rows,
            )?;
        }
        EventIterationOwner::StructuredUpdate { update_index } => {
            validate_structured_event_owner(
                problem,
                row,
                update_index,
                storage,
                &mut claims.structured_updates,
            )?;
        }
        EventIterationOwner::GuardedAssignment {
            program_index,
            target_range_index,
        } => {
            validate_guarded_event_owner(
                problem,
                row,
                program_index,
                target_range_index,
                storage,
                &mut claims.guarded_ranges,
            )?;
        }
        EventIterationOwner::EventTransaction {
            program_index,
            target_index,
        } => validate_event_transaction_owner(
            problem,
            row,
            program_index,
            target_index,
            storage,
            &mut claims.transaction_targets,
        )?,
    }
    Ok(())
}

fn validate_event_transaction_owner(
    problem: &SolveProblem,
    row: usize,
    program_index: usize,
    target_index: usize,
    storage: SolveVariableStorageRun,
    claimed_targets: &mut BTreeSet<(usize, usize)>,
) -> Result<(), SolveProblemShapeContractError> {
    let transaction = problem
        .discrete
        .event_transactions
        .get(program_index)
        .ok_or_else(|| event_iteration_contract(row, "transaction owner is out of bounds"))?;
    let target = transaction
        .targets()
        .get(target_index)
        .ok_or_else(|| event_iteration_contract(row, "transaction target is out of bounds"))?;
    if target.base() != storage.base
        || target.value_type().scalar_count() as usize != storage.scalar_count
    {
        return Err(event_iteration_contract(
            row,
            "transaction target does not define the run",
        ));
    }
    if !claimed_targets.insert((program_index, target_index)) {
        return Err(event_iteration_contract(
            row,
            "transaction target is claimed more than once",
        ));
    }
    Ok(())
}

fn validate_event_transaction_target_claims(
    problem: &SolveProblem,
    claimed_targets: &BTreeSet<(usize, usize)>,
) -> Result<(), SolveProblemShapeContractError> {
    let expected = problem
        .discrete
        .event_transactions
        .iter()
        .enumerate()
        .flat_map(|(program_index, program)| {
            (0..program.targets().len()).map(move |target_index| (program_index, target_index))
        })
        .collect::<BTreeSet<_>>();
    if &expected != claimed_targets {
        return Err(event_iteration_contract(
            0,
            "event-plan runs do not exactly cover transaction targets",
        ));
    }
    Ok(())
}

fn validate_event_transaction_producer_coverage(
    problem: &SolveProblem,
    claims: &mut EventIterationClaims,
) -> Result<(), SolveProblemShapeContractError> {
    let mut scalar_transaction = HashMap::new();
    let mut guarded_transaction = HashMap::new();
    let mut producer_claims = EventTransactionProducerClaims {
        event_iteration: claims,
        scalar_transaction: &mut scalar_transaction,
        guarded_transaction: &mut guarded_transaction,
    };
    for (program_index, transaction) in problem.discrete.event_transactions.iter().enumerate() {
        for (target, owner) in transaction
            .targets()
            .iter()
            .zip(transaction.producer_owners())
        {
            producer_claims.claim(problem, program_index, transaction, target, *owner)?;
        }
    }
    validate_complete_scalar_program_coverage(problem, &scalar_transaction)?;
    validate_complete_guarded_program_coverage(problem, &guarded_transaction)
}

struct EventTransactionProducerClaims<'a> {
    event_iteration: &'a mut EventIterationClaims,
    scalar_transaction: &'a mut HashMap<usize, usize>,
    guarded_transaction: &'a mut HashMap<(usize, usize), usize>,
}

impl EventTransactionProducerClaims<'_> {
    fn claim(
        &mut self,
        problem: &SolveProblem,
        transaction_index: usize,
        transaction: &EventTransactionProgram,
        target: &EventTransactionTarget,
        owner: EventTransactionProducerOwner,
    ) -> Result<(), SolveProblemShapeContractError> {
        let storage = exact_transaction_target_storage(problem, target).ok_or_else(|| {
            event_transaction_contract(
                transaction_index,
                "transaction target is not one complete canonical variable-storage run",
                transaction.span(),
            )
        })?;
        match owner {
            EventTransactionProducerOwner::ScalarRows { start_row } => {
                self.claim_scalar(problem, transaction_index, transaction, target, start_row)
            }
            EventTransactionProducerOwner::StructuredUpdate { update_index } => self
                .claim_structured(
                    problem,
                    transaction_index,
                    transaction,
                    storage,
                    target.clock_owner(),
                    update_index,
                ),
            EventTransactionProducerOwner::GuardedAssignment {
                program_index,
                target_range_index,
            } => self.claim_guarded(
                problem,
                transaction_index,
                transaction,
                storage,
                target.clock_owner(),
                (program_index, target_range_index),
            ),
        }
    }

    fn claim_scalar(
        &mut self,
        problem: &SolveProblem,
        transaction_index: usize,
        transaction: &EventTransactionProgram,
        target: &EventTransactionTarget,
        start_row: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        let width = target.value_type().scalar_count() as usize;
        let current_base = scalar_slot_index(target.base()).ok_or_else(|| {
            event_transaction_contract(
                transaction_index,
                "transaction scalar target is not P-backed",
                transaction.span(),
            )
        })?;
        validate_scalar_event_owner(
            problem,
            transaction_index,
            start_row,
            width,
            current_base,
            &mut self.event_iteration.scalar_rows,
        )?;
        for row in start_row..start_row + width {
            require_unique_transaction_scalar_row(
                self.scalar_transaction,
                row,
                transaction_index,
                transaction.span(),
            )?;
        }
        require_transaction_clock(
            problem.discrete.clock_owners[start_row],
            target.clock_owner(),
            transaction_index,
            transaction.span(),
        )
    }

    fn claim_structured(
        &mut self,
        problem: &SolveProblem,
        transaction_index: usize,
        transaction: &EventTransactionProgram,
        storage: SolveVariableStorageRun,
        target_clock: Option<PeriodicClockId>,
        update_index: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        validate_structured_event_owner(
            problem,
            transaction_index,
            update_index,
            storage,
            &mut self.event_iteration.structured_updates,
        )?;
        require_transaction_clock(
            problem.discrete.structured_updates[update_index].clock_owner,
            target_clock,
            transaction_index,
            transaction.span(),
        )
    }

    fn claim_guarded(
        &mut self,
        problem: &SolveProblem,
        transaction_index: usize,
        transaction: &EventTransactionProgram,
        storage: SolveVariableStorageRun,
        target_clock: Option<PeriodicClockId>,
        guarded: (usize, usize),
    ) -> Result<(), SolveProblemShapeContractError> {
        let (program_index, target_range_index) = guarded;
        validate_guarded_event_owner(
            problem,
            transaction_index,
            program_index,
            target_range_index,
            storage,
            &mut self.event_iteration.guarded_ranges,
        )?;
        if self
            .guarded_transaction
            .insert(guarded, transaction_index)
            .is_some()
        {
            return Err(event_transaction_contract(
                transaction_index,
                "guarded producer target is covered more than once",
                transaction.span(),
            ));
        }
        // A transaction claims a producer of one clock or none; a guarded
        // owner of several clocks is never a transaction producer.
        let producer_clock =
            match problem.discrete.guarded_assignments[program_index].clock_owners() {
                [] => None,
                [clock] => Some(*clock),
                _ => {
                    return Err(event_transaction_contract(
                        transaction_index,
                        "guarded producer is owned by several clocks",
                        transaction.span(),
                    ));
                }
            };
        require_transaction_clock(
            producer_clock,
            target_clock,
            transaction_index,
            transaction.span(),
        )
    }
}

fn require_unique_transaction_scalar_row(
    owners: &mut HashMap<usize, usize>,
    row: usize,
    transaction_index: usize,
    span: Span,
) -> Result<(), SolveProblemShapeContractError> {
    if owners.insert(row, transaction_index).is_none() {
        return Ok(());
    }
    Err(event_transaction_contract(
        transaction_index,
        "scalar producer row is covered more than once",
        span,
    ))
}

fn exact_transaction_target_storage(
    problem: &SolveProblem,
    target: &EventTransactionTarget,
) -> Option<SolveVariableStorageRun> {
    problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .copied()
        .find(|storage| {
            storage.base == target.base()
                && storage.scalar_count == target.value_type().scalar_count() as usize
                && storage.event_iteration_kind().is_some()
        })
}

const fn scalar_slot_index(slot: ScalarSlot) -> Option<usize> {
    match slot {
        ScalarSlot::P { index, .. } => Some(index),
        ScalarSlot::Y { .. } | ScalarSlot::Time | ScalarSlot::Constant(_) => None,
    }
}

fn require_transaction_clock(
    producer: Option<PeriodicClockId>,
    transaction: Option<PeriodicClockId>,
    program_index: usize,
    span: Span,
) -> Result<(), SolveProblemShapeContractError> {
    if producer == transaction {
        return Ok(());
    }
    Err(event_transaction_contract(
        program_index,
        "producer and transaction clocks disagree",
        span,
    ))
}

fn validate_complete_scalar_program_coverage(
    problem: &SolveProblem,
    owners: &HashMap<usize, usize>,
) -> Result<(), SolveProblemShapeContractError> {
    let mut output_cursor = 0usize;
    for program in problem.discrete.rhs.programs() {
        let count = ScalarProgramBlock::program_output_count(program);
        let outputs = &problem.discrete.rhs.output_indices()[output_cursor..output_cursor + count];
        output_cursor += count;
        let Some(transaction) = outputs
            .iter()
            .find_map(|output| owners.get(output))
            .copied()
        else {
            continue;
        };
        if outputs
            .iter()
            .any(|output| owners.get(output) != Some(&transaction))
        {
            return Err(event_iteration_contract(
                transaction,
                "a transaction does not cover one complete scalar producer program",
            ));
        }
    }
    Ok(())
}

fn validate_complete_guarded_program_coverage(
    problem: &SolveProblem,
    owners: &HashMap<(usize, usize), usize>,
) -> Result<(), SolveProblemShapeContractError> {
    for (program_index, program) in problem.discrete.guarded_assignments.iter().enumerate() {
        let Some(transaction) = (0..program.target_ranges().len())
            .find_map(|target| owners.get(&(program_index, target)).copied())
        else {
            continue;
        };
        if (0..program.target_ranges().len())
            .any(|target| owners.get(&(program_index, target)) != Some(&transaction))
        {
            return Err(event_iteration_contract(
                transaction,
                "a transaction does not cover one complete guarded producer program",
            ));
        }
    }
    Ok(())
}

fn event_transaction_contract(
    program_index: usize,
    detail: &'static str,
    span: Span,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::EventTransactionProgram {
        program_index,
        detail,
        span: Some(span),
    }
}

fn validate_guarded_event_owner(
    problem: &SolveProblem,
    row: usize,
    program_index: usize,
    target_range_index: usize,
    storage: SolveVariableStorageRun,
    claimed_ranges: &mut BTreeSet<(usize, usize)>,
) -> Result<(), SolveProblemShapeContractError> {
    let program = problem
        .discrete
        .guarded_assignments
        .get(program_index)
        .ok_or_else(|| event_iteration_contract(row, "guarded owner is out of bounds"))?;
    let range = program
        .target_ranges()
        .get(target_range_index)
        .ok_or_else(|| event_iteration_contract(row, "guarded target range is out of bounds"))?;
    if range.base() != storage.base || range.count() != storage.scalar_count {
        return Err(event_iteration_contract(
            row,
            "guarded target range does not define the run",
        ));
    }
    if program.role() != DiscreteRowRole::Equation {
        return Err(event_iteration_contract(
            row,
            "guarded event-plan owner is not an equation",
        ));
    }
    if !claimed_ranges.insert((program_index, target_range_index)) {
        return Err(event_iteration_contract(
            row,
            "guarded target range is claimed more than once",
        ));
    }
    Ok(())
}

fn validate_scalar_event_owner(
    problem: &SolveProblem,
    row: usize,
    start_row: usize,
    scalar_count: usize,
    current_base: usize,
    claimed_rows: &mut BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    let row_end = start_row
        .checked_add(scalar_count)
        .ok_or_else(|| event_iteration_contract(row, "owner row range overflowed"))?;
    let targets = problem
        .discrete
        .update_targets
        .get(start_row..row_end)
        .ok_or_else(|| event_iteration_contract(row, "owner row range is out of bounds"))?;
    let clocks = problem
        .discrete
        .clock_owners
        .get(start_row..row_end)
        .ok_or_else(|| event_iteration_contract(row, "owner clock range is out of bounds"))?;
    let owner_clock = clocks.first().copied().flatten();
    for (offset, target) in targets.iter().enumerate() {
        let expected_target = current_base
            .checked_add(offset)
            .ok_or_else(|| event_iteration_contract(row, "owner target range overflowed"))?;
        if *target != scalar_slot_p(expected_target) {
            return Err(event_iteration_contract(
                row,
                "owner rows do not define the run",
            ));
        }
        if clocks[offset] != owner_clock {
            return Err(event_iteration_contract(
                row,
                "owner rows disagree on their typed clock",
            ));
        }
        if !claimed_rows.insert(start_row + offset) {
            return Err(event_iteration_contract(
                row,
                "scalar event producer is claimed more than once",
            ));
        }
    }
    Ok(())
}

fn validate_structured_event_owner(
    problem: &SolveProblem,
    row: usize,
    update_index: usize,
    storage: SolveVariableStorageRun,
    claimed_updates: &mut BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    let update = problem
        .discrete
        .structured_updates
        .get(update_index)
        .ok_or_else(|| event_iteration_contract(row, "structured owner is out of bounds"))?;
    let Some(ComputeNode::Map { domain, .. }) =
        problem.discrete.structured_rhs.nodes.get(update.node_index)
    else {
        return Err(event_iteration_contract(
            row,
            "structured owner is not a compact Map",
        ));
    };
    let dense = TensorOutputMap::dense_contiguous(0, domain)
        .map_err(|_| event_iteration_contract(row, "structured owner domain is invalid"))?;
    if update.target.base != storage.base
        || update.target.map != dense
        || domain.scalar_count().ok() != Some(storage.scalar_count)
    {
        return Err(event_iteration_contract(
            row,
            "structured owner does not define the run",
        ));
    }
    if !claimed_updates.insert(update_index) {
        return Err(event_iteration_contract(
            row,
            "structured event producer is claimed more than once",
        ));
    }
    Ok(())
}

fn validate_scalar_event_producers(
    problem: &SolveProblem,
    claimed_rows: &BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let storage = ProducerStorage::new(layout);
    for (row, target) in problem.discrete.update_targets.iter().copied().enumerate() {
        let storage_variable = storage
            .variable(target)
            .map_err(|detail| event_iteration_contract(row, detail))?;
        let is_discrete = storage_variable.is_some_and(|variable| {
            layout.variable_storage_runs[variable]
                .event_iteration_kind()
                .is_some()
        });
        if storage_variable.is_some() && !is_discrete {
            return Err(event_iteration_contract(
                row,
                "a producer targets a canonical non-discrete variable",
            ));
        }
        if problem.discrete.row_roles.get(row) == Some(&DiscreteRowRole::Equation)
            && (!is_discrete || !claimed_rows.contains(&row))
        {
            return Err(event_iteration_contract(
                row,
                "an equation producer is not owned by exactly one typed event-plan variable",
            ));
        }
        if is_discrete && !claimed_rows.contains(&row) {
            return Err(event_iteration_contract(
                row,
                "a scalar discrete producer is not owned by its plan run",
            ));
        }
        if storage.external_input(target) {
            return Err(event_iteration_contract(
                row,
                "an external input cannot have a discrete producer",
            ));
        }
    }
    Ok(())
}

fn validate_structured_event_producers(
    problem: &SolveProblem,
    claimed_updates: &BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let storage = ProducerStorage::new(layout);
    for (update_index, update) in problem.discrete.structured_updates.iter().enumerate() {
        let storage_variable = storage
            .variable(update.target.base)
            .map_err(|detail| event_iteration_contract(update_index, detail))?;
        let is_discrete = storage_variable.is_some_and(|variable| {
            layout.variable_storage_runs[variable]
                .event_iteration_kind()
                .is_some()
        });
        if storage_variable.is_some() && !is_discrete {
            return Err(event_iteration_contract(
                update_index,
                "a structured producer targets a canonical non-discrete variable",
            ));
        }
        if update.role == DiscreteRowRole::Equation
            && (!is_discrete || !claimed_updates.contains(&update_index))
        {
            return Err(event_iteration_contract(
                update_index,
                "a structured equation producer is not owned by exactly one typed event-plan variable",
            ));
        }
        if is_discrete && !claimed_updates.contains(&update_index) {
            return Err(event_iteration_contract(
                update_index,
                "a structured discrete producer is not owned by its plan run",
            ));
        }
        if storage.external_input(update.target.base) {
            return Err(event_iteration_contract(
                update_index,
                "an external input cannot have a structured producer",
            ));
        }
    }
    Ok(())
}

fn validate_guarded_event_producers(
    problem: &SolveProblem,
    claimed_ranges: &BTreeSet<(usize, usize)>,
) -> Result<(), SolveProblemShapeContractError> {
    let layout = &problem.solve_layout;
    let storage = ProducerStorage::new(layout);
    for (program_index, program) in problem.discrete.guarded_assignments.iter().enumerate() {
        for (target_range_index, range) in program.target_ranges().iter().enumerate() {
            let storage_variable = storage
                .variable(range.base())
                .map_err(|detail| event_iteration_contract(program_index, detail))?;
            let is_discrete = storage_variable.is_some_and(|variable| {
                layout.variable_storage_runs[variable]
                    .event_iteration_kind()
                    .is_some()
            });
            let claimed = claimed_ranges.contains(&(program_index, target_range_index));
            if program.role() == DiscreteRowRole::Equation && (!is_discrete || !claimed) {
                return Err(event_iteration_contract(
                    program_index,
                    "a guarded equation target is not owned by exactly one typed event-plan variable",
                ));
            }
            if is_discrete && !claimed {
                return Err(event_iteration_contract(
                    program_index,
                    "a guarded discrete target is not owned by its plan run",
                ));
            }
            if storage.external_input(range.base()) {
                return Err(event_iteration_contract(
                    program_index,
                    "an external input cannot have a guarded producer",
                ));
            }
        }
    }
    Ok(())
}
fn event_iteration_contract(row: usize, detail: &'static str) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::DiscreteCertificate {
        context: "discrete.event_iteration_plan",
        row,
        detail,
        span: None,
    }
}

fn validate_continuous_system_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.continuous;
    system
        .refresh_owners
        .validate_compact_root(problem)
        .map_err(
            |error| SolveProblemShapeContractError::ContinuousRefreshOwner {
                detail: error.to_string(),
            },
        )?;
    system
        .implicit_rhs
        .validate_shape_contract("continuous.implicit_rhs")?;
    system
        .residual
        .validate_shape_contract("continuous.residual")?;
    system
        .manifold_residual
        .validate_shape_contract("continuous.manifold_residual")?;
    system
        .derivative_rhs
        .validate_shape_contract("continuous.derivative_rhs")?;
    system
        .refresh_owners
        .validate_against(&system.implicit_rhs)
        .and_then(|()| {
            system
                .refresh_owners
                .validate_projection_ownership(&system.algebraic_projection_plan)
        })
        .map_err(
            |error| SolveProblemShapeContractError::ContinuousRefreshOwner {
                detail: error.to_string(),
            },
        )?;
    for (context, block) in [
        ("continuous.implicit_rhs", &system.implicit_rhs),
        ("continuous.residual", &system.residual),
        ("continuous.manifold_residual", &system.manifold_residual),
        ("continuous.derivative_rhs", &system.derivative_rhs),
    ] {
        variable_bounds::validate_compute_block_variable_bounds(block, context, &problem.layout)?;
    }
    let implicit_count = system
        .implicit_rhs
        .output_count("continuous.implicit_rhs")?;
    validate_count(
        "continuous.implicit_row_targets",
        implicit_count,
        system.implicit_row_targets.len(),
    )?;
    validate_projection_plan(
        "continuous.algebraic_projection_plan",
        &system.algebraic_projection_plan,
        implicit_count,
        problem.solve_layout.solver_scalar_count(),
    )?;
    validate_implicit_output_ownership(problem)?;
    let manifold_count = system
        .manifold_residual
        .output_count("continuous.manifold_residual")?;
    validate_manifold_projection_plan(
        "continuous.manifold_projection_plan",
        &system.manifold_projection_plan,
        manifold_count,
        problem.solve_layout.state_scalar_count(),
    )
}

fn validate_implicit_output_ownership(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    projection_stages::validate_root_inventory(problem)
}

fn validate_initialization_system_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.initialization;
    validate_indices(
        "initialization.given_state_indices",
        system.given_state_indices(),
        problem.solve_layout.state_scalar_count,
    )?;

    validate_count(
        "initialization.manifold_row_count",
        problem.continuous.manifold_residual.len()?,
        system.manifold_row_count(),
    )?;

    system
        .residual()
        .validate_shape_contract("initialization.residual")?;
    let residual_count = system.residual().len()?;
    validate_count(
        "initialization.row_targets",
        residual_count,
        system.row_targets().len(),
    )?;
    validate_count(
        "initialization.row_roles",
        residual_count,
        system.row_roles().len(),
    )?;
    validate_count(
        "initialization.update_targets",
        system.update_rhs().len(),
        system.update_targets().len(),
    )?;
    validate_initial_projection_unknowns(
        "initialization.projection_unknowns",
        system.projection_unknowns(),
        problem.solve_layout.solver_scalar_count(),
        problem.layout.p_scalars(),
    )?;
    validate_initial_projection_plan(
        "initialization.projection_plan",
        system.projection_plan(),
        residual_count,
        problem.solve_layout.solver_scalar_count(),
        problem.layout.p_scalars(),
    )
}

fn validate_discrete_system_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.discrete;
    certificate::validate_discrete_certificate_shape(problem)?;
    variable_bounds::validate_scalar_program_block_variable_bounds(
        &system.rhs,
        "discrete.rhs",
        &problem.layout,
    )?;
    system
        .structured_rhs
        .validate_shape_contract("discrete.structured_rhs")?;
    validate_count(
        "discrete.update_targets",
        system.rhs.len(),
        system.update_targets.len(),
    )?;
    validate_count(
        "discrete.row_roles",
        system.rhs.len(),
        system.row_roles.len(),
    )?;
    validate_count(
        "discrete.pre_modes",
        system.rhs.len(),
        system.pre_modes.len(),
    )?;
    validate_count(
        "discrete.observation_refresh",
        system.rhs.len(),
        system.observation_refresh.len(),
    )?;
    validate_observation_refresh_coupling(system)?;
    validate_count(
        "discrete.integrator_history_effects",
        system.rhs.len(),
        system.integrator_history_effects.len(),
    )?;
    validate_count(
        "discrete.clock_owners",
        system.rhs.len(),
        system.clock_owners.len(),
    )?;
    let clock_count = problem.clocks.periodic_event_schedules.len();
    for clock in system.clock_owners.iter().flatten().copied() {
        validate_indices("discrete.clock_owners", &[clock.index()], clock_count)?;
    }
    for clocks in &system.clock_partition_intermediate_clocks {
        for clock in clocks {
            validate_indices(
                "discrete.clock_partition_intermediate_clocks",
                &[clock.index()],
                clock_count,
            )?;
        }
    }
    validate_structured_discrete_shape(problem, clock_count)?;
    validate_guarded_assignment_shape(problem, clock_count)?;
    validate_event_transaction_shape(problem, clock_count)?;
    validate_count(
        "clocks.activation_parameter_indices",
        clock_count,
        problem.clocks.activation_parameter_indices.len(),
    )?;
    validate_indices(
        "clocks.activation_parameter_indices",
        &problem.clocks.activation_parameter_indices,
        problem.layout.p_scalars(),
    )?;
    validate_unique_indices(
        "clocks.activation_parameter_indices",
        &problem.clocks.activation_parameter_indices,
    )?;
    Ok(())
}

fn validate_observation_refresh_coupling(
    system: &DiscreteSolveSystem,
) -> Result<(), SolveProblemShapeContractError> {
    for (row, selected) in system.observation_refresh.iter().copied().enumerate() {
        if !selected {
            continue;
        }
        if system.clock_owners.get(row) != Some(&None)
            || system.pre_modes.get(row) != Some(&DiscreteEventPreMode::FollowCurrent)
        {
            return Err(SolveProblemShapeContractError::DiscreteCertificate {
                context: "discrete.observation_refresh",
                row,
                detail: "selected observation row is not unclocked FollowCurrent",
                span: system.rhs.span_for_output(row),
            });
        }
    }
    if system.observation_refresh_reads_y {
        return Ok(());
    }
    let mut output_ordinal = 0usize;
    for (program_index, program) in system.rhs.programs().iter().enumerate() {
        let span = system.rhs.program_span(program_index);
        let dependencies = StructuralPattern::derive_output_execution_y_dependency_ranges(
            program, span,
        )
        .map_err(|_| SolveProblemShapeContractError::DiscreteCertificate {
            context: "discrete.observation_refresh_reads_y",
            row: program_index,
            detail: "observation dependency program is not certifiable",
            span,
        })?;
        for y_dependencies in dependencies {
            let row = system
                .rhs
                .output_indices()
                .get(output_ordinal)
                .copied()
                .ok_or(SolveProblemShapeContractError::DiscreteCertificate {
                    context: "discrete.observation_refresh_reads_y",
                    row: program_index,
                    detail: "observation output has no row identity",
                    span,
                })?;
            if system.observation_refresh.get(row) == Some(&true) && !y_dependencies.is_empty() {
                return Err(SolveProblemShapeContractError::DiscreteCertificate {
                    context: "discrete.observation_refresh_reads_y",
                    row,
                    detail: "false certificate omits a selected row Y dependency",
                    span: system.rhs.span_for_output(row),
                });
            }
            output_ordinal = output_ordinal.checked_add(1).ok_or(
                SolveProblemShapeContractError::DiscreteCertificate {
                    context: "discrete.observation_refresh_reads_y",
                    row,
                    detail: "observation output ordinal overflow",
                    span,
                },
            )?;
        }
    }
    Ok(())
}

fn validate_event_transaction_shape(
    problem: &SolveProblem,
    clock_count: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut claimed_actions = BTreeSet::new();
    for (program_index, program) in problem.discrete.event_transactions.iter().enumerate() {
        for &clock in program.clock_owners() {
            validate_indices(
                "discrete.event_transactions.clock_owners",
                &[clock.index()],
                clock_count,
            )?;
        }
        for input in program.inputs() {
            validate_event_transaction_storage_range(
                "discrete.event_transactions.input",
                input.source(),
                input.value_type().scalar_count() as usize,
                &problem.layout,
                Some(program.span()),
            )?;
        }
        for target in program.targets() {
            validate_event_transaction_storage_range(
                "discrete.event_transactions.target",
                target.base(),
                target.value_type().scalar_count() as usize,
                &problem.layout,
                Some(program.span()),
            )?;
        }
        if program.assertions().iter().any(|action| {
            action
                .clock_owner
                .is_some_and(|clock| clock.index() >= clock_count)
        }) {
            return Err(SolveProblemShapeContractError::EventTransactionProgram {
                program_index,
                detail: "assertion clock owner is out of bounds",
                span: Some(program.span()),
            });
        }
        validate_event_transaction_action_projections(
            problem,
            program_index,
            program,
            &mut claimed_actions,
        )?;
    }
    Ok(())
}

fn validate_event_transaction_action_projections(
    problem: &SolveProblem,
    program_index: usize,
    program: &EventTransactionProgram,
    claimed_actions: &mut BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    for (assertion, action_indices) in program
        .assertions()
        .iter()
        .zip(program.assertion_action_indices())
    {
        validate_event_transaction_action_group(
            problem,
            program_index,
            program.span(),
            assertion,
            action_indices,
            claimed_actions,
        )?;
    }
    Ok(())
}

fn validate_event_transaction_action_group(
    problem: &SolveProblem,
    program_index: usize,
    span: Span,
    assertion: &SolveEventAction,
    action_indices: &[usize],
    claimed_actions: &mut BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    for &action_index in action_indices {
        let action = problem.events.actions.get(action_index).ok_or_else(|| {
            event_transaction_contract(
                program_index,
                "assertion action projection is out of bounds",
                span,
            )
        })?;
        if action != assertion {
            return Err(event_transaction_contract(
                program_index,
                "assertion action projection does not match its predicate action",
                span,
            ));
        }
        if !claimed_actions.insert(action_index) {
            return Err(event_transaction_contract(
                program_index,
                "assertion action projection is covered more than once",
                span,
            ));
        }
    }
    Ok(())
}

fn validate_event_transaction_storage_range(
    context: &'static str,
    slot: ScalarSlot,
    count: usize,
    layout: &VarLayout,
    span: Option<Span>,
) -> Result<(), SolveProblemShapeContractError> {
    let (storage, start, extent) = match slot {
        ScalarSlot::Y { index, .. } => ("Y", index, layout.y_scalars()),
        ScalarSlot::P { index, .. } => ("P", index, layout.p_scalars()),
        ScalarSlot::Time | ScalarSlot::Constant(_) => return Ok(()),
    };
    let end = start.checked_add(count).ok_or(
        SolveProblemShapeContractError::VariableIndexOutOfBounds {
            context,
            storage,
            index: usize::MAX,
            extent,
            span,
        },
    )?;
    if end > extent {
        return Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
            context,
            storage,
            index: end - 1,
            extent,
            span,
        });
    }
    Ok(())
}

fn validate_guarded_assignment_shape(
    problem: &SolveProblem,
    clock_count: usize,
) -> Result<(), SolveProblemShapeContractError> {
    for (program_index, program) in problem.discrete.guarded_assignments.iter().enumerate() {
        variable_bounds::validate_guarded_assignment_variable_bounds(
            program,
            program_index,
            &problem.layout,
        )?;
        let clocks = program
            .clock_owners()
            .iter()
            .map(|clock| clock.index())
            .collect::<Vec<_>>();
        validate_indices(
            "discrete.guarded_assignments.clock_owners",
            &clocks,
            clock_count,
        )?;
        for range in program.target_ranges() {
            let (storage, base, extent) = match range.base() {
                ScalarSlot::Y { index, .. } => ("Y", index, problem.layout.y_scalars()),
                ScalarSlot::P { index, .. } => ("P", index, problem.layout.p_scalars()),
                ScalarSlot::Time | ScalarSlot::Constant(_) => {
                    return Err(SolveProblemShapeContractError::GuardedAssignmentProgram {
                        program_index,
                        detail: "target range is not backed by Y/P storage",
                        span: Some(program.span()),
                    });
                }
            };
            let end = base.checked_add(range.count()).ok_or(
                SolveProblemShapeContractError::GuardedAssignmentProgram {
                    program_index,
                    detail: "target range overflows",
                    span: Some(program.span()),
                },
            )?;
            if end > extent {
                return Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
                    context: "discrete.guarded_assignments.target",
                    storage,
                    index: end - 1,
                    extent,
                    span: Some(program.span()),
                });
            }
        }
    }
    Ok(())
}

fn validate_structured_discrete_shape(
    problem: &SolveProblem,
    clock_count: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.discrete;
    validate_count(
        "discrete.structured_updates",
        system.structured_rhs.nodes.len(),
        system.structured_updates.len(),
    )?;
    let scalar_targets = system
        .update_targets
        .iter()
        .filter_map(|target| match target {
            ScalarSlot::Y { index, .. } => Some(("Y", *index)),
            ScalarSlot::P { index, .. } => Some(("P", *index)),
            ScalarSlot::Time | ScalarSlot::Constant(_) => None,
        })
        .collect::<BTreeSet<_>>();
    let mut structured_nodes = BTreeSet::new();
    let mut structured_targets = BTreeSet::new();
    for (update_index, update) in system.structured_updates.iter().enumerate() {
        if !structured_nodes.insert(update.node_index) {
            return Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "compute node is claimed by more than one update",
                span: None,
            });
        }
        if let Some(clock) = update.clock_owner {
            validate_indices(
                "discrete.structured_updates.clock_owner",
                &[clock.index()],
                clock_count,
            )?;
        }
        for (target, _) in system.structured_assignments(update_index)? {
            let (storage, index, extent) = match target {
                ScalarSlot::Y { index, .. } => ("Y", index, problem.layout.y_scalars()),
                ScalarSlot::P { index, .. } => ("P", index, problem.layout.p_scalars()),
                ScalarSlot::Time | ScalarSlot::Constant(_) => {
                    return Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                        update_index,
                        node_index: update.node_index,
                        detail: "target is not backed by Y/P storage",
                        span: None,
                    });
                }
            };
            if index >= extent {
                return Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
                    context: "discrete.structured_updates.target",
                    storage,
                    index,
                    extent,
                    span: None,
                });
            }
            if scalar_targets.contains(&(storage, index)) {
                return Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                    update_index,
                    node_index: update.node_index,
                    detail: "target is also owned by a scalar discrete update",
                    span: None,
                });
            }
            if !structured_targets.insert((storage, index)) {
                return Err(SolveProblemShapeContractError::DuplicateIndex {
                    context: "discrete.structured_updates.target",
                    index,
                    span: None,
                });
            }
        }
    }
    Ok(())
}

fn validate_event_partition_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let events = &problem.events;
    certificate::validate_root_certificate_shape(problem)?;
    validate_count(
        "events.root_relation_memory_targets",
        events.root_conditions.len(),
        events.root_relation_memory_targets.len(),
    )?;
    validate_count(
        "events.root_zero_domains",
        events.root_conditions.len(),
        events.root_zero_domains.len(),
    )?;
    validate_scheduled_root_conditions(
        "events.scheduled_root_conditions",
        &events.scheduled_root_conditions,
        events.root_conditions.len(),
    )?;
    validate_count(
        "events.action_conditions",
        events.actions.len(),
        events.action_conditions.len(),
    )?;
    let clock_count = problem.clocks.periodic_event_schedules.len();
    for owner in events
        .actions
        .iter()
        .filter_map(|action| action.clock_owner)
    {
        validate_indices("events.actions.clock_owner", &[owner.index()], clock_count)?;
    }
    validate_terminal_event_shape(problem)?;
    validate_delay_partition_shape(problem)
}

fn validate_terminal_event_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    match (
        problem.events.has_terminal_event,
        problem.solve_layout.terminal_event_parameter_index,
    ) {
        (true, Some(index)) => validate_indices(
            "solve_layout.terminal_event_parameter_index",
            &[index],
            problem.layout.p_scalars(),
        ),
        (true, None) => validate_count("solve_layout.terminal_event_parameter_index", 1, 0),
        (false, Some(_)) => validate_count("solve_layout.terminal_event_parameter_index", 0, 1),
        (false, None) => Ok(()),
    }
}

fn validate_delay_partition_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let delays = &problem.events.delays;
    let delay_count = delays.source_rhs.len();
    validate_count(
        "events.delays.delay_time_rhs",
        delay_count,
        delays.delay_time_rhs.len(),
    )?;
    validate_count(
        "events.delays.delay_max_rhs",
        delay_count,
        delays.delay_max_rhs.len(),
    )?;
    validate_count(
        "events.delays.value_parameter_indices",
        delay_count,
        delays.value_parameter_indices.len(),
    )?;
    validate_count(
        "events.delays.source_is_discrete",
        delay_count,
        delays.source_is_discrete.len(),
    )?;
    validate_indices(
        "events.delays.value_parameter_indices",
        &delays.value_parameter_indices,
        problem.layout.p_scalars(),
    )?;
    validate_unique_indices(
        "events.delays.value_parameter_indices",
        &delays.value_parameter_indices,
    )
}

fn linear_ops_use_linear_solve_component(ops: &[LinearOp]) -> bool {
    ops.iter()
        .any(|op| matches!(op, LinearOp::LinearSolveComponent { .. }))
}

fn validate_count(
    context: &'static str,
    expected: usize,
    actual: usize,
) -> Result<(), SolveProblemShapeContractError> {
    if expected == actual {
        return Ok(());
    }
    Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
        context,
        expected,
        actual,
        span: None,
    })
}

fn validate_indices(
    context: &'static str,
    indices: &[usize],
    upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    for &index in indices {
        if index < upper_bound {
            continue;
        }
        return Err(SolveProblemShapeContractError::SolverIndexOutOfBounds {
            context,
            index,
            upper_bound,
            span: None,
        });
    }
    Ok(())
}

fn validate_unique_indices(
    context: &'static str,
    indices: &[usize],
) -> Result<(), SolveProblemShapeContractError> {
    let mut seen = BTreeSet::new();
    for &index in indices {
        if seen.insert(index) {
            continue;
        }
        return Err(SolveProblemShapeContractError::DuplicateIndex {
            context,
            index,
            span: None,
        });
    }
    Ok(())
}

fn validate_scheduled_root_conditions(
    context: &'static str,
    roots: &[ScheduledRootCondition],
    upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    for root in roots {
        validate_indices(context, &[root.root_index], upper_bound)?;
        if root.period_seconds.is_finite()
            && root.period_seconds > 0.0
            && root.phase_seconds.is_finite()
        {
            continue;
        }
        return Err(SolveProblemShapeContractError::InvalidScheduledRootTiming {
            context,
            root_index: root.root_index,
            span: None,
        });
    }
    Ok(())
}

fn validate_projection_plan(
    context: &'static str,
    plan: &AlgebraicProjectionPlan,
    row_upper_bound: usize,
    y_upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut rows_seen = IndexIntervals::default();
    let mut unknowns_seen = IndexIntervals::default();
    for stage in plan.blocks.stages() {
        let (rows, unknowns) = match stage {
            ProjectionStage::Explicit(block) => {
                validate_projection_block_shape(context, block.rows.len(), block.y_indices.len())?;
                validate_indices(context, &block.rows, row_upper_bound)?;
                validate_indices(context, &block.y_indices, y_upper_bound)?;
                validate_unique_indices(context, &block.rows)?;
                validate_unique_indices(context, &block.y_indices)?;
                (
                    IndexIntervals::of(block.rows.iter().copied()),
                    IndexIntervals::of(block.y_indices.iter().copied()),
                )
            }
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } => {
                let ScalarSlot::Y { index, .. } = storage.base else {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run requires Y storage".into(),
                    });
                };
                let row_end = first_row.checked_add(storage.scalar_count);
                let target_end = index.checked_add(storage.scalar_count);
                let (Some(row_end), Some(target_end)) = (row_end, target_end) else {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run overflows host range".into(),
                    });
                };
                if storage.scalar_count == 0 {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run is empty".into(),
                    });
                }
                validate_indices(context, &[row_end - 1], row_upper_bound)?;
                validate_indices(context, &[target_end - 1], y_upper_bound)?;
                (
                    IndexIntervals::range(*first_row, row_end),
                    IndexIntervals::range(index, target_end),
                )
            }
        };
        for overlap in [
            rows_seen.intersection(&rows),
            unknowns_seen.intersection(&unknowns),
        ] {
            if let Some(index) = overlap.iter().next() {
                return Err(SolveProblemShapeContractError::DuplicateIndex {
                    context,
                    index,
                    span: None,
                });
            }
        }
        rows_seen = rows_seen.union(&rows);
        unknowns_seen = unknowns_seen.union(&unknowns);
    }
    Ok(())
}

fn validate_manifold_projection_plan(
    context: &'static str,
    plan: &AlgebraicProjectionPlan,
    row_upper_bound: usize,
    state_upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut rows_seen = BTreeSet::new();
    let mut states_seen = BTreeSet::new();
    for stage in plan.blocks.stages() {
        let ProjectionStage::Explicit(block) = stage else {
            return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                detail: "manifold projection cannot own an algebraic declaration run".into(),
            });
        };
        if block.rows.is_empty()
            || block.y_indices.is_empty()
            || block.rows.len() > block.y_indices.len()
        {
            return Err(
                SolveProblemShapeContractError::ProjectionBlockShapeMismatch {
                    context,
                    row_count: block.rows.len(),
                    unknown_count: block.y_indices.len(),
                    span: None,
                },
            );
        }
        validate_indices(context, &block.rows, row_upper_bound)?;
        validate_indices(context, &block.y_indices, state_upper_bound)?;
        validate_unique_projection_indices(context, &block.rows, &mut rows_seen)?;
        validate_unique_projection_indices(context, &block.y_indices, &mut states_seen)?;
    }
    validate_count(context, row_upper_bound, rows_seen.len())
}

fn validate_initial_projection_plan(
    context: &'static str,
    plan: &InitializationProjectionPlan,
    row_upper_bound: usize,
    y_upper_bound: usize,
    p_upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut rows_seen = BTreeSet::new();
    let mut unknowns_seen = BTreeSet::new();
    for block in &plan.blocks {
        validate_projection_block_shape(context, block.rows.len(), block.unknowns.len())?;
        validate_initial_projection_scales(block)?;
        validate_indices(context, &block.rows, row_upper_bound)?;
        validate_initial_projection_unknowns(
            context,
            &block.unknowns,
            y_upper_bound,
            p_upper_bound,
        )?;
        validate_unique_projection_indices(context, &block.rows, &mut rows_seen)?;
        for unknown in &block.unknowns {
            let Some(key) = projection_unknown_key(*unknown) else {
                return Err(SolveProblemShapeContractError::InvalidProjectionUnknown {
                    context,
                    unknown: format!("{unknown:?}"),
                    y_upper_bound,
                    p_upper_bound,
                    span: None,
                });
            };
            if unknowns_seen.insert(key) {
                continue;
            }
            return Err(SolveProblemShapeContractError::DuplicateProjectionUnknown {
                context,
                unknown: format!("{unknown:?}"),
                span: None,
            });
        }
    }
    Ok(())
}

/// Each unknown carries one scale of its own storage kind: a solver coordinate
/// its solver scale, a parameter a finite positive `nominal` or its guess.
fn validate_initial_projection_scales(
    block: &InitializationProjectionBlock,
) -> Result<(), SolveProblemShapeContractError> {
    let invalid = |detail| SolveProblemShapeContractError::InitializationOwnership { detail };
    if block.scales.len() != block.unknowns.len() {
        return Err(invalid(
            "initialization projection scales are not aligned with the block unknowns",
        ));
    }
    for (unknown, scale) in block.unknowns.iter().zip(&block.scales) {
        let consistent = match (unknown, scale) {
            (ScalarSlot::Y { .. }, InitializationUnknownScale::Solver) => true,
            (ScalarSlot::P { .. }, InitializationUnknownScale::GuessMagnitude) => true,
            (ScalarSlot::P { .. }, InitializationUnknownScale::Nominal(nominal)) => {
                nominal.is_finite() && *nominal > 0.0
            }
            _ => false,
        };
        if !consistent {
            return Err(invalid(
                "an initialization unknown's scale does not match its storage kind",
            ));
        }
    }
    Ok(())
}

fn validate_projection_block_shape(
    context: &'static str,
    row_count: usize,
    unknown_count: usize,
) -> Result<(), SolveProblemShapeContractError> {
    if row_count == unknown_count {
        return Ok(());
    }
    Err(
        SolveProblemShapeContractError::ProjectionBlockShapeMismatch {
            context,
            row_count,
            unknown_count,
            span: None,
        },
    )
}

fn validate_unique_projection_indices(
    context: &'static str,
    indices: &[usize],
    seen: &mut BTreeSet<usize>,
) -> Result<(), SolveProblemShapeContractError> {
    for &index in indices {
        if seen.insert(index) {
            continue;
        }
        return Err(SolveProblemShapeContractError::DuplicateIndex {
            context,
            index,
            span: None,
        });
    }
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum ProjectionUnknownKey {
    Y(usize),
    P(usize),
}

fn projection_unknown_key(slot: ScalarSlot) -> Option<ProjectionUnknownKey> {
    match slot {
        ScalarSlot::Y { index, .. } => Some(ProjectionUnknownKey::Y(index)),
        ScalarSlot::P { index, .. } => Some(ProjectionUnknownKey::P(index)),
        ScalarSlot::Time | ScalarSlot::Constant(_) => None,
    }
}

fn validate_initial_projection_unknowns(
    context: &'static str,
    unknowns: &[ScalarSlot],
    y_upper_bound: usize,
    p_upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut seen = BTreeSet::new();
    for unknown in unknowns {
        let key = projection_unknown_key(*unknown).filter(|key| match *key {
            ProjectionUnknownKey::Y(index) => index < y_upper_bound,
            ProjectionUnknownKey::P(index) => index < p_upper_bound,
        });
        let Some(key) = key else {
            return Err(SolveProblemShapeContractError::InvalidProjectionUnknown {
                context,
                unknown: format!("{unknown:?}"),
                y_upper_bound,
                p_upper_bound,
                span: None,
            });
        };
        if !seen.insert(key) {
            return Err(SolveProblemShapeContractError::DuplicateProjectionUnknown {
                context,
                unknown: format!("{unknown:?}"),
                span: None,
            });
        }
    }
    Ok(())
}
