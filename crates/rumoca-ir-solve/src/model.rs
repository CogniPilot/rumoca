mod affine_elimination;
mod assignment_decomposition;
mod chart_transfer;
mod clock_partition;
mod continuous_source;
mod event_schedule;
mod event_transaction;
mod guarded_assignment;
mod jacobian_order;
mod jacobian_outputs;
pub(super) mod matrix_output;
mod model_views;
mod seeded_clock_intermediates;
mod variable_storage;

#[cfg(test)]
mod jacobian_column_cache_tests;

#[cfg(test)]
mod storage_tests;

use super::*;
pub use affine_elimination::AffineEliminationLayout;
pub use assignment_decomposition::{CheckedAssignmentDecomposition, ScalarArtifactRefusal};
pub use chart_transfer::ChartStateTransfer;
pub use continuous_source::{ContinuousNumericalSource, ContinuousNumericalSourceError};
pub use event_schedule::{
    CoupledNewtonPolicy, EventIterationSchedule, EventPassStep, EventScheduleError,
    RelationPassStep, SettleStep,
};
pub use event_transaction::*;
pub use guarded_assignment::{GuardedAssignmentProgram, GuardedAssignmentTargetRange};
pub use jacobian_order::{StoredStateJacobianOrderError, StoredStateJacobianOutputOrder};
pub use jacobian_outputs::*;
pub use matrix_output::{SolveMatrixOutput, SolveMatrixWrite};
pub use seeded_clock_intermediates::SeededClockLiteral;
pub use variable_storage::{
    SolveLayout, SolveVariableDeclaration, SolveVariableDeclarationError, SolveVariableStorageRole,
    SolveVariableStorageRun, SolveVariableTimeDomain, SolveVariableValueKind,
};

/// An owned model that has passed the complete Solve contract.
pub struct ValidatedSolveModel(SolveModel);

impl ValidatedSolveModel {
    pub fn new(model: SolveModel) -> Result<Self, SolveProblemShapeContractError> {
        model.validate()?;
        Ok(Self(model))
    }

    pub fn model(&self) -> &SolveModel {
        &self.0
    }

    /// Replace one initial value without changing storage shape or program references.
    pub fn set_initial_value(
        &mut self,
        index: usize,
        value: f64,
    ) -> Result<(), SolveInitialValuesError> {
        self.0.initial_y.set(index, value)
    }

    pub fn into_model(self) -> SolveModel {
        self.0
    }
}

#[derive(Clone, Debug, Default)]
pub struct ContinuousSolveSystem {
    pub implicit_rhs: ComputeBlock,
    pub implicit_row_targets: ImplicitRowTargets,
    pub algebraic_projection_plan: AlgebraicProjectionPlan,
    pub residual: ComputeBlock,
    /// Lower-order holonomic and velocity residuals retained when structural
    /// index reduction replaces them with acceleration-level equations.
    pub manifold_residual: ComputeBlock,
    /// Connected state-coordinate blocks used to project accepted numerical
    /// steps onto `manifold_residual = 0`. Blocks may have more state
    /// coordinates than residual rows; runtimes use a minimum-norm correction.
    pub manifold_projection_plan: AlgebraicProjectionPlan,
    pub derivative_rhs: ComputeBlock,
    /// Exact checked refresh owners issued during Solve construction. Runtime
    /// adapters prepare these schedules but never discover or filter them.
    pub refresh_owners: ContinuousRefreshOwners,
    /// Admissible reduced state-selection charts for a definitional
    /// first-integral coordinate group.
    ///
    /// A conserved first integral has no globally injective reduced chart: the
    /// fixed primary basis folds when one of its dependent coordinates passes
    /// through zero. Each chart in this bounded set is one alternate
    /// Dependent/Independent column selection of that group, expressed in the
    /// same solver-Y space as the primary basis, so a runtime can re-select a
    /// regular chart across such a fold. Chart index zero is the primary basis.
    ///
    /// An empty set is dropped from human-readable serialization, so a model
    /// with no chart set has byte-identical JSON to one that predates the
    /// field; positional binary formats keep the field so their fixed layout
    /// still round-trips. Each alternate plan travels as a delta against this
    /// system (see `continuous_wire`).
    pub reduced_chart_set: ReducedChartSet,
    /// Projection blocks whose own unknowns a relation under `noEvent`
    /// switches, with no root to localize it (SPEC_0044 ME-EVENT-008, ES016).
    /// Construction warns about each; a projection of such a block that
    /// fails is a typed fold of the relation, never a generic failure.
    pub unlocalizable_guards: Vec<UnlocalizableGuard>,
}

/// One ES016 fact: the solver unknowns of the block and the relation that
/// switches them under `noEvent`.
#[derive(Clone, Debug, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct UnlocalizableGuard {
    /// Solver-Y indices of the block's unknowns.
    pub y_indices: Vec<usize>,
    /// The relation's source text.
    pub relation: String,
    /// The block's unknowns by name, as the warning states them.
    pub unknown_names: String,
}

impl UnlocalizableGuard {
    /// The ES016 failure every executor reports when the block's projection
    /// fails: its branch ended at a fold of the relation.
    #[must_use]
    pub fn fold(&self) -> String {
        format!(
            "the algebraic loop over {} reached a fold of `{}`: the relation switches its own loop under `noEvent`, so no localized branch continues past it",
            self.unknown_names, self.relation
        )
    }

    /// The ES016 warning every executor states before it runs the model.
    #[must_use]
    pub fn warning(&self) -> String {
        format!(
            "the algebraic loop over {} switches on its own unknowns at `{}` under `noEvent`: MLS 3.7.3 forbids localizing that switch, so where the branch ends at a fold the simulation fails with a typed error; write the relation without `noEvent` so it owns an event, or give the switch hysteresis with events",
            self.unknown_names, self.relation
        )
    }

    /// The guard whose block contains solver unknown `y_index`, if any.
    #[must_use]
    pub fn covering(guards: &[Self], y_index: usize) -> Option<&Self> {
        guards
            .iter()
            .find(|guard| guard.y_indices.contains(&y_index))
    }
}

/// A bounded set of admissible reduced state-selection charts. Empty for every
/// model without a folding definitional first-integral coordinate group or an
/// admissible single exchange of a reduced constraint group.
///
/// `exchanges` is the coverage record of a reduced constraint group: every
/// ranked single exchange, issued or withheld (SPEC_0040 STRUCT-T07
/// constraint-fold chart rows). It is empty for a first-integral mirror set and
/// for every model without such a group, and an empty record is dropped from
/// human-readable serialization so that IR stays byte-identical.
#[derive(Clone, Debug, Default, Deserialize)]
pub struct ReducedChartSet {
    pub charts: Vec<ReducedChart>,
    #[serde(default)]
    pub exchanges: Vec<ChartExchange>,
}

impl ReducedChartSet {
    pub fn is_empty(&self) -> bool {
        self.charts.is_empty()
    }
}

impl Serialize for ReducedChartSet {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        use serde::ser::SerializeStruct;
        let omit_exchanges = serializer.is_human_readable() && self.exchanges.is_empty();
        let field_count = if omit_exchanges { 1 } else { 2 };
        let mut state = serializer.serialize_struct("ReducedChartSet", field_count)?;
        state.serialize_field("charts", &self.charts)?;
        if !omit_exchanges {
            state.serialize_field("exchanges", &self.exchanges)?;
        }
        state.end()
    }
}

/// One ranked single exchange of a reduced constraint group: the primary
/// reconstructs `dependent` and integrates `incoming`; the exchange reverses
/// the two roles.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct ChartExchange {
    pub dependent: ChartCoordinate,
    pub incoming: ChartCoordinate,
    pub status: ChartExchangeStatus,
}

/// A source scalar named by its declaration and flat scalar ordinal.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct ChartCoordinate {
    pub variable: String,
    pub scalar: u32,
}

/// Whether an exchange became an alternate chart, and why not when withheld.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub enum ChartExchangeStatus {
    /// Issued as reduced chart `chart` of the set.
    Issued { chart: usize },
    /// Ranked below the per-group alternate cap.
    WithheldByCap,
    /// Its integrated set has no formal successor at some stage, or its
    /// checked candidate construction failed.
    WithheldByConstruction,
    /// It lowered to a solver layout that differs from the primary's.
    WithheldByLayout,
    /// The group's constraint slope is proven constant and nonsingular at
    /// construction, so no chart of it can fold.
    WithheldBySlopeInvariance,
}

/// One admissible reduced chart: a Dependent/Independent column selection of one
/// definitional first-integral coordinate group, in solver-Y index space.
///
/// The Independent coordinates are integrated (bound to generated
/// `$state_coordinates`); the Dependent coordinates are reconstructed by the
/// algebraic projection. `trial_rcond` records the reciprocal conditioning of
/// this chart's dependent Jacobian at the construction trial point, measured
/// against `trial_singular_threshold`; the mirror of a folding coordinate is a
/// structurally admissible chart whose `trial_rcond` may be at or below the
/// threshold at the trial point because it is regular elsewhere.
///
/// `plan` carries the chart's executable reconstruction, derivative kernel, and
/// the runtime-executable solver artifacts of the alternate basis. It is present
/// only for an ALTERNATE chart (chart index one and above): the primary basis
/// (chart index zero) is already executed by the enclosing
/// [`ContinuousSolveSystem`], so it carries no separate plan. An absent plan is
/// dropped from human-readable serialization by the manual [`Serialize`] below,
/// keeping the primary chart and every partition-only chart byte-identical to IR
/// that predates the field; positional binary formats keep the field so their
/// fixed layout still round-trips.
#[derive(Clone, Debug, Default, Deserialize)]
pub struct ReducedChart {
    /// Solver-Y sources of the generated state suffix, in projection order.
    /// The retained prefix consists of physical states in every basis.
    pub generated_state_sources: Vec<usize>,
    pub independent_y_indices: Vec<usize>,
    pub dependent_y_indices: Vec<usize>,
    pub trial_rcond: f64,
    pub trial_singular_threshold: f64,
    #[serde(default)]
    pub plan: Option<ReducedChartPlan>,
}

impl Serialize for ReducedChart {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        use serde::ser::SerializeStruct;
        // A present plan is always written. An absent plan is dropped only from
        // human-readable formats (JSON), keeping a partition-only chart
        // byte-identical, while non-self-describing formats (bincode) retain
        // every field so a positional round-trip reads back the same layout.
        let omit_plan = serializer.is_human_readable() && self.plan.is_none();
        let field_count = if omit_plan { 5 } else { 6 };
        let mut state = serializer.serialize_struct("ReducedChart", field_count)?;
        state.serialize_field("generated_state_sources", &self.generated_state_sources)?;
        state.serialize_field("independent_y_indices", &self.independent_y_indices)?;
        state.serialize_field("dependent_y_indices", &self.dependent_y_indices)?;
        state.serialize_field("trial_rcond", &self.trial_rcond)?;
        state.serialize_field("trial_singular_threshold", &self.trial_singular_threshold)?;
        if !omit_plan {
            state.serialize_field("plan", &self.plan)?;
        }
        state.end()
    }
}

/// The executable reconstruction and derivative kernel of one alternate reduced
/// chart, expressed in the same solver-Y index space as the primary basis.
///
/// A folding definitional first-integral group has no globally regular reduced
/// chart, so the primary basis folds when one of its dependent coordinates
/// passes through zero. This kernel is the alternate basis lowered through the
/// same machinery that produced the primary: `implicit_rhs`/`implicit_row_targets`
/// and `residual` compute the alternate reconstruction rows (its generated
/// `$state_coordinates` identity plus its dependent-coordinate reconstructions),
/// `algebraic_projection_plan` sequences their solves over the alternate
/// Dependent coordinates, and `derivative_rhs` advances the alternate Independent
/// coordinates by their own formal derivatives. It carries no manifold projection
/// (a reduced first-integral group has none).
///
/// `artifacts` and `refresh_owners` complete the runtime-executable image of the
/// alternate basis: everything the continuous solver constructor reads to run
/// this chart (the forward-mode AD Jacobian-vector products, the derived
/// structural patterns, and the issued continuous refresh owners). They are the
/// alternate analogue of [`ContinuousSolveSystem::refresh_owners`] and the
/// enclosing model's continuous [`ContinuousSolveArtifacts`].
///
/// `refresh_owners` is serialized directly and reconstructs its checked schedules
/// on decode, exactly as the primary owners do. `artifacts` is derived data: like
/// the enclosing model's primary artifacts it is never written to the wire and is
/// rebuilt through the same artifact lowering after decode, so a chart-carrying
/// model stays byte-identical across formats and every alternate basis is
/// re-materialized as an executable image before a runtime observes it.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(from = "ReducedChartPlanWire")]
pub struct ReducedChartPlan {
    pub implicit_rhs: ComputeBlock,
    pub implicit_row_targets: ImplicitRowTargets,
    pub algebraic_projection_plan: AlgebraicProjectionPlan,
    pub residual: ComputeBlock,
    pub derivative_rhs: ComputeBlock,
    /// Issued continuous refresh owners of the alternate basis. Serialized and
    /// decoded through [`ContinuousRefreshOwners`]'s own checked replay.
    pub refresh_owners: ContinuousRefreshOwners,
    /// Runtime-executable continuous solver artifacts of the alternate basis:
    /// its AD Jacobian-vector products and derived structural patterns. Derived
    /// data, rebuilt after decode by the owning phase, so it is skipped by every
    /// serializer and defaults to empty until re-materialized.
    #[serde(skip)]
    pub artifacts: ContinuousSolveArtifacts,
    /// The faithful wire delta of this plan against the primary system, issued
    /// once by [`ChartPlanDelta::diff`] at construction or kept from decoding.
    #[serde(skip)]
    pub delta: Option<crate::ChartPlanDelta>,
}

#[derive(Deserialize)]
struct ReducedChartPlanWire {
    implicit_rhs: ComputeBlock,
    implicit_row_targets: crate::projection_stages::ImplicitRowTargetsWire,
    algebraic_projection_plan: AlgebraicProjectionPlan,
    residual: ComputeBlock,
    derivative_rhs: ComputeBlock,
    refresh_owners: ContinuousRefreshOwners,
}

impl From<ReducedChartPlanWire> for ReducedChartPlan {
    fn from(wire: ReducedChartPlanWire) -> Self {
        Self {
            implicit_rhs: wire.implicit_rhs,
            implicit_row_targets: ImplicitRowTargets::from_wire(
                wire.implicit_row_targets,
                &wire.algebraic_projection_plan.blocks,
            ),
            algebraic_projection_plan: wire.algebraic_projection_plan,
            residual: wire.residual,
            derivative_rhs: wire.derivative_rhs,
            refresh_owners: wire.refresh_owners,
            artifacts: ContinuousSolveArtifacts::default(),
            delta: None,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct AlgebraicProjectionPlan {
    pub blocks: ProjectionBlocks,
}

impl AlgebraicProjectionPlan {
    pub fn is_empty(&self) -> bool {
        self.blocks.is_empty()
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
pub struct AlgebraicProjectionBlock {
    pub rows: Vec<usize>,
    pub y_indices: Vec<usize>,
    /// Structural tearing of this coupled block. When present, the runtime
    /// projection iterates Newton only over the tear variables and recovers
    /// the remaining unknowns by ordered back-substitution, in the sense of
    /// Elmqvist and Otter, ESM'94, and Cellier and Kofman, "Continuous System
    /// Simulation", chapter 7. OpenModelica causalizes the same loops the same
    /// way, which makes it a behavioural cross-reference rather than the
    /// authority for the method. Absence selects the dense block Newton over
    /// every unknown.
    #[serde(default)]
    pub tearing: Option<BlockTearing>,
    /// Additional admissible reconstruction charts for this block. Each chart
    /// re-partitions the block's `y_indices` into dependent (reconstructed) and
    /// independent (integrated) coordinates over the same `manifold_residual`
    /// rows; `tearing` remains the primary chart. A definitional first-integral
    /// manifold has no globally regular reduced chart, so a fixed partition
    /// folds when a dependent coordinate passes through zero. This bounded set
    /// of coordinate patches lets a runtime re-select a regular chart across
    /// such a fold. Empty for every single-chart block.
    ///
    /// An empty set is omitted from human-readable serialization by the manual
    /// [`Serialize`] below, so a single-chart block's JSON is byte-identical to
    /// a block that predates the field; positional binary formats keep the
    /// field so their fixed layout still round-trips.
    #[serde(default)]
    pub alternate_charts: Vec<BlockTearing>,
}

impl Serialize for AlgebraicProjectionBlock {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        use serde::ser::SerializeStruct;
        // A non-empty set is always written. An empty set is dropped only from
        // human-readable formats (JSON), keeping single-chart IR byte-identical,
        // while non-self-describing formats (bincode) retain every field so a
        // positional round-trip reads back the same layout.
        let omit_alternate = serializer.is_human_readable() && self.alternate_charts.is_empty();
        let field_count = if omit_alternate { 3 } else { 4 };
        let mut state = serializer.serialize_struct("AlgebraicProjectionBlock", field_count)?;
        state.serialize_field("rows", &self.rows)?;
        state.serialize_field("y_indices", &self.y_indices)?;
        state.serialize_field("tearing", &self.tearing)?;
        if !omit_alternate {
            state.serialize_field("alternate_charts", &self.alternate_charts)?;
        }
        state.end()
    }
}

/// Tearing of one coupled algebraic block into a reduced iteration set plus an
/// ordered back-substitution, expressed in the same solver-index space as the
/// enclosing [`AlgebraicProjectionBlock`].
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct BlockTearing {
    /// Solver-Y indices iterated by the reduced Newton. A subset of the
    /// block's `y_indices`, equal in count to `residual_rows`.
    pub tear_y_indices: Vec<usize>,
    /// Residual rows forming the reduced Newton system driven to zero over the
    /// tear variables. A subset of the block's `rows`.
    pub residual_rows: Vec<usize>,
    /// Back-substitution steps evaluated in order once the tear variables are
    /// fixed: each step solves its residual row for its unknown.
    pub causal_steps: Vec<CausalStep>,
}

/// One back-substitution step: solve `row` for solver-Y unknown `y_index`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct CausalStep {
    pub row: usize,
    pub y_index: usize,
    /// Why the step's isolated coefficient is bounded away from zero; set by
    /// construction and trusted by every executor (SPEC_0043 §4).
    #[serde(default, skip_serializing_if = "causal_coefficient_unproven")]
    pub coefficient: CausalCoefficient,
}

/// The construction proof that a causal step's isolated coefficient is
/// bounded away from zero.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub enum CausalCoefficient {
    /// No proof: the step is not admissible as a causal step.
    #[default]
    Unproven,
    /// The target enters with a unit coefficient (up to sign and a nonzero
    /// literal output scale).
    Unit,
    /// The coefficient is a nonzero literal.
    Literal,
}

fn causal_coefficient_unproven(coefficient: &CausalCoefficient) -> bool {
    *coefficient == CausalCoefficient::Unproven
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InitializationProjectionPlan {
    pub blocks: Vec<InitializationProjectionBlock>,
    /// Whether a planned row reads a discrete coordinate the projection holds
    /// at its current value. The runtime then alternates the projection with
    /// the discrete assignments until the discrete values stop changing, the
    /// fixed point of the MLS §8.6 mixed initialization system.
    pub iterates_discretes: bool,
}

impl InitializationProjectionPlan {
    pub fn is_empty(&self) -> bool {
        self.blocks.is_empty()
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InitializationProjectionBlock {
    pub rows: Vec<usize>,
    /// Initialization unknowns may reside in either solver Y storage or
    /// parameter P storage.  Time and constant slots are invalid here.
    pub unknowns: Vec<ScalarSlot>,
    /// The Newton scale of each unknown, aligned with `unknowns`.
    pub scales: Vec<InitializationUnknownScale>,
}

/// The magnitude an initialization unknown is scaled by in the projection's
/// Newton step (MLS 3.7 §4.8.1: `nominal` exists for solver scaling).
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq)]
pub enum InitializationUnknownScale {
    /// A solver coordinate keeps its solver variable scale
    /// ([`SolveModel::solver_variable_scale`]).
    Solver,
    /// A `fixed = false` parameter with a declared `nominal`, evaluated once
    /// at construction; finite and positive.
    Nominal(f64),
    /// A `fixed = false` parameter without `nominal` is scaled by the
    /// magnitude of its §8.6 start guess when the projection begins, or 1 when
    /// that guess is zero or not finite. A fixed floor would treat a 1e-5 s
    /// time constant as order 1 and let one Newton step leave its branch.
    GuessMagnitude,
}

impl InitializationUnknownScale {
    /// The scale of a parameter unknown whose projection begins at `guess`.
    /// A solver coordinate's scale is not this table's; it reads 1 here.
    pub fn at_guess(self, guess: f64) -> f64 {
        match self {
            Self::Nominal(nominal) => nominal,
            Self::GuessMagnitude if guess.is_finite() && guess != 0.0 => guess.abs(),
            Self::GuessMagnitude | Self::Solver => 1.0,
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct SolveArtifacts {
    pub continuous: ContinuousSolveArtifacts,
    pub initialization: InitializationSolveArtifacts,
    pub discrete: DiscreteSolveArtifacts,
}

/// Forward-mode JVPs of the discrete event rows over `[solver-y | parameter]`
/// seeds, through which the coupled event Newton differentiates the rows it
/// solves. Each is `None` when one of its rows has no derivative lowering.
#[derive(Clone, Debug, Default)]
pub struct DiscreteSolveArtifacts {
    /// Row-aligned with [`DiscreteSolveSystem::rhs`].
    pub rhs_jacobian_v: Option<ScalarProgramBlock>,
    /// Row-aligned with [`DiscreteSolveSystem::runtime_assignment_rhs`].
    pub runtime_assignment_jacobian_v: Option<ScalarProgramBlock>,
    /// Program `i` differentiates guarded assignment `i`, output for output.
    pub guarded_jacobian_v: Option<ScalarProgramBlock>,
    /// Row-aligned with the scalar view of
    /// [`DiscreteSolveSystem::structured_rhs`].
    pub structured_jacobian_v: Option<ScalarProgramBlock>,
}

/// A structural-only artifact; colored execution requires a distinct issued type.
///
/// ```compile_fail
/// use rumoca_ir_solve::JacobianStructure;
/// fn coloring_is_not_a_structural_reader(structure: &JacobianStructure) {
///     let _ = structure.coloring();
/// }
/// ```
#[derive(Clone, Debug)]
pub struct JacobianStructure {
    pattern: StructuralPattern,
    output_evaluations: Box<[ProjectionJacobianOutputs]>,
    residual_output_evaluation: Option<ProjectionOutputSelection>,
    fused_residual_evaluation: Option<Box<FusedResidualSelection>>,
    split_residual_evaluation: Option<Box<SplitResidualSelection>>,
    jacobian_application: Option<Box<ProjectionJacobianApplication>>,
    affine_elimination: Option<Box<AffineEliminationLayout>>,
    linearization_repeatable: bool,
    /// The immutable pattern's rows per column, derived only when a consumer
    /// needs the coordinate view. Clone keeps the established owned-cache
    /// behavior: an initialized view is copied; an unused view stays unused.
    column_rows: std::sync::OnceLock<Vec<Vec<usize>>>,
    /// Compact storage layout shared by every matrix in this pattern.
    compact: std::sync::OnceLock<std::sync::Arc<CompactPatternLayout>>,
    /// `column_rows` bound to `compact`: per column, each listed row's slot.
    /// `None` when some listed entry has no slot in the compact layout.
    column_slots: std::sync::OnceLock<Option<Vec<Box<[usize]>>>>,
}

impl JacobianStructure {
    pub fn derived(pattern: StructuralPattern) -> Self {
        Self {
            pattern,
            column_rows: std::sync::OnceLock::new(),
            compact: std::sync::OnceLock::new(),
            column_slots: std::sync::OnceLock::new(),
            output_evaluations: Box::default(),
            residual_output_evaluation: None,
            fused_residual_evaluation: None,
            split_residual_evaluation: None,
            jacobian_application: None,
            affine_elimination: None,
            linearization_repeatable: false,
        }
    }

    pub const fn pattern(&self) -> &StructuralPattern {
        &self.pattern
    }

    /// [`StructuralPattern::column_rows`] of this structure's pattern.
    pub fn column_rows(&self) -> &[Vec<usize>] {
        self.column_rows
            .get_or_init(|| self.pattern.column_rows())
            .as_slice()
    }

    pub fn output_evaluation(&self, color: usize) -> Option<&ProjectionJacobianOutputs> {
        self.output_evaluations.get(color)
    }

    pub const fn residual_output_evaluation(&self) -> Option<&ProjectionOutputSelection> {
        self.residual_output_evaluation.as_ref()
    }

    /// The residual selection's unsplit programs, for one fused residual entry.
    pub fn fused_residual_evaluation(&self) -> Option<&FusedResidualSelection> {
        self.fused_residual_evaluation.as_deref()
    }

    /// The residual selection's split programs, for one committing sweep of
    /// their dependent parts.
    pub fn split_residual_evaluation(&self) -> Option<&SplitResidualSelection> {
        self.split_residual_evaluation.as_deref()
    }

    pub const fn affine_elimination(&self) -> Option<&AffineEliminationLayout> {
        match &self.affine_elimination {
            Some(layout) => Some(layout),
            None => None,
        }
    }

    pub const fn linearization_is_repeatable(&self) -> bool {
        self.linearization_repeatable
    }

    pub const fn jacobian_application(&self) -> Option<&ProjectionJacobianApplication> {
        match &self.jacobian_application {
            Some(application) => Some(application),
            None => None,
        }
    }

    /// The compact storage order of this structure's pattern.
    pub fn compact_layout(&self) -> &std::sync::Arc<CompactPatternLayout> {
        self.compact
            .get_or_init(|| std::sync::Arc::new(CompactPatternLayout::of(&self.pattern)))
    }

    /// Per column, the [`Self::compact_layout`] slot of each row that
    /// [`Self::column_rows`] lists for it, in that order: the coordinate view
    /// resolved once, so a writer into compact storage performs no search.
    /// `None` when some listed entry has no compact slot.
    pub fn column_slots(&self) -> Option<&[Box<[usize]>]> {
        self.column_slots
            .get_or_init(|| {
                let layout = self.compact_layout();
                self.column_rows()
                    .iter()
                    .enumerate()
                    .map(|(column, rows)| {
                        rows.iter()
                            .map(|&row| layout.slot(row, column))
                            .collect::<Option<Box<[usize]>>>()
                    })
                    .collect()
            })
            .as_deref()
    }
}

/// A projection structure with its coloring obligation completed at construction.
///
/// ```
/// use rumoca_ir_solve::{ColoredJacobianStructure, ColumnColoring};
/// fn borrow_issued_coloring(structure: &ColoredJacobianStructure) -> &ColumnColoring {
///     structure.coloring()
/// }
/// ```
#[derive(Clone, Debug)]
pub struct ColoredJacobianStructure {
    structure: JacobianStructure,
    colored_pattern: ColoredStructuralPattern,
}

impl ColoredJacobianStructure {
    pub fn derived(pattern: StructuralPattern) -> Self {
        let colored_pattern = pattern.with_column_coloring();
        Self {
            structure: JacobianStructure::derived(colored_pattern.pattern().clone()),
            colored_pattern,
        }
    }

    pub const fn pattern(&self) -> &StructuralPattern {
        self.colored_pattern.pattern()
    }

    pub fn coloring(&self) -> &ColumnColoring {
        self.colored_pattern.coloring()
    }

    pub fn column_rows(&self) -> &[Vec<usize>] {
        self.structure.column_rows()
    }

    pub fn compact_layout(&self) -> &std::sync::Arc<CompactPatternLayout> {
        self.structure.compact_layout()
    }

    pub fn column_slots(&self) -> Option<&[Box<[usize]>]> {
        self.structure.column_slots()
    }

    pub fn output_evaluation(&self, color: usize) -> Option<&ProjectionJacobianOutputs> {
        self.structure.output_evaluation(color)
    }

    pub const fn residual_output_evaluation(&self) -> Option<&ProjectionOutputSelection> {
        self.structure.residual_output_evaluation()
    }

    pub fn fused_residual_evaluation(&self) -> Option<&FusedResidualSelection> {
        self.structure.fused_residual_evaluation()
    }

    pub fn split_residual_evaluation(&self) -> Option<&SplitResidualSelection> {
        self.structure.split_residual_evaluation()
    }

    pub const fn affine_elimination(&self) -> Option<&AffineEliminationLayout> {
        self.structure.affine_elimination()
    }

    pub const fn linearization_is_repeatable(&self) -> bool {
        self.structure.linearization_is_repeatable()
    }

    pub const fn jacobian_application(&self) -> Option<&ProjectionJacobianApplication> {
        self.structure.jacobian_application()
    }
}

#[derive(Clone, Debug, Default)]
pub struct ContinuousStructuralArtifacts {
    checked_assignment: Option<CheckedAssignmentDecomposition>,
    algebraic_jacobian_source: Option<ScalarProgramBlock>,
    implicit: Option<JacobianStructure>,
    algebraic_projection: Box<[ColoredJacobianStructure]>,
    algebraic_invalidates_earlier: Box<[bool]>,
    manifold: Option<JacobianStructure>,
    manifold_projection: Box<[ColoredJacobianStructure]>,
    derivative: Option<JacobianStructure>,
    /// The state Jacobian `d(der)/d(states)`, derived from `derivative`
    /// through the algebraic projection ([`StructuralPattern::derive_state_jacobian`]).
    state_jacobian: Option<StructuralPattern>,
    /// The states a partitioned step may advance from the updated slots of
    /// the other states without a new algebraic refresh ([`KinematicStates`]).
    kinematic_states: KinematicStates,
}

impl ContinuousStructuralArtifacts {
    pub fn derived(
        implicit: Option<StructuralPattern>,
        algebraic_projection: Vec<StructuralPattern>,
        algebraic_invalidates_earlier: Vec<bool>,
        manifold: Option<StructuralPattern>,
        manifold_projection: Vec<StructuralPattern>,
        derivative: Option<StructuralPattern>,
    ) -> Self {
        Self {
            checked_assignment: None,
            algebraic_jacobian_source: None,
            implicit: implicit.map(JacobianStructure::derived),
            algebraic_projection: algebraic_projection
                .into_iter()
                .map(ColoredJacobianStructure::derived)
                .collect(),
            algebraic_invalidates_earlier: algebraic_invalidates_earlier.into_boxed_slice(),
            manifold: manifold.map(JacobianStructure::derived),
            manifold_projection: manifold_projection
                .into_iter()
                .map(ColoredJacobianStructure::derived)
                .collect(),
            derivative: derivative.map(JacobianStructure::derived),
            state_jacobian: None,
            kinematic_states: KinematicStates::default(),
        }
    }

    /// Derive the state Jacobian's relation from the derivative relation and
    /// the implicit relation through `plan`. A system without states has an
    /// empty one.
    pub fn with_state_jacobian(
        mut self,
        plan: &AlgebraicProjectionPlan,
        state_count: usize,
        solver_count: usize,
    ) -> Result<Self, crate::StructuralPatternError> {
        self.state_jacobian = match &self.derivative {
            Some(derivative) => Some(StructuralPattern::derive_state_jacobian(
                derivative.pattern(),
                self.implicit.as_ref().map(JacobianStructure::pattern),
                plan,
                state_count,
                solver_count,
            )?),
            None => None,
        };
        Ok(self)
    }

    /// Issue the kinematic state partition ([`KinematicStates::derive`]).
    #[must_use]
    pub fn with_kinematic_states(mut self, kinematic_states: KinematicStates) -> Self {
        self.kinematic_states = kinematic_states;
        self
    }

    /// The kinematic continuous states, ascending: empty when the system has
    /// none or the partition was not issued.
    pub fn kinematic_states(&self) -> &[usize] {
        self.kinematic_states.states()
    }

    /// The state Jacobian's certified relation, one row per state derivative
    /// and one column per state.
    pub const fn state_jacobian(&self) -> Option<&StructuralPattern> {
        self.state_jacobian.as_ref()
    }

    pub const fn implicit(&self) -> Option<&JacobianStructure> {
        self.implicit.as_ref()
    }

    pub const fn algebraic_jacobian_source(&self) -> Option<&ScalarProgramBlock> {
        self.algebraic_jacobian_source.as_ref()
    }

    pub fn algebraic_projection(&self) -> &[ColoredJacobianStructure] {
        &self.algebraic_projection
    }

    pub fn algebraic_invalidates_earlier(&self, block_index: usize) -> Option<bool> {
        self.algebraic_invalidates_earlier.get(block_index).copied()
    }

    pub const fn manifold(&self) -> Option<&JacobianStructure> {
        self.manifold.as_ref()
    }

    pub fn manifold_projection(&self) -> &[ColoredJacobianStructure] {
        &self.manifold_projection
    }

    pub const fn derivative(&self) -> Option<&JacobianStructure> {
        self.derivative.as_ref()
    }
}

#[derive(Clone, Debug, Default)]
pub struct InitializationStructuralArtifacts {
    residual: Option<JacobianStructure>,
    projection: Box<[ColoredJacobianStructure]>,
}

impl InitializationStructuralArtifacts {
    pub fn derived(
        residual: Option<StructuralPattern>,
        projection: Vec<StructuralPattern>,
    ) -> Self {
        Self {
            residual: residual.map(JacobianStructure::derived),
            projection: projection
                .into_iter()
                .map(ColoredJacobianStructure::derived)
                .collect(),
        }
    }

    pub const fn residual(&self) -> Option<&JacobianStructure> {
        self.residual.as_ref()
    }

    pub fn projection(&self) -> &[ColoredJacobianStructure] {
        &self.projection
    }
}

/// Compact solver-facing mass-matrix representation.
///
/// The matrix dimension is the state scalar count in the accompanying
/// [`SolveLayout`]. Identity therefore needs no payload, while general sparse
/// matrices retain only their nonzero entries.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum MassMatrix {
    #[default]
    Identity,
    Diagonal {
        values: Vec<f64>,
    },
    Sparse {
        entries: Vec<MassMatrixEntry>,
    },
}

#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Serialize)]
pub struct MassMatrixEntry {
    pub row: usize,
    pub column: usize,
    pub value: f64,
}

#[derive(Clone, Debug, Default)]
pub struct ContinuousSolveArtifacts {
    /// Constructor-derived metadata; canonical Solve replay reconstructs it.
    pub structural: ContinuousStructuralArtifacts,
    pub mass_matrix: MassMatrix,
    pub implicit_jacobian_v: ComputeBlock,
    /// Per-row forward-mode AD JVP of the *scalarized* `implicit_rhs`, row-aligned
    /// with successful `to_scalar_program_block(implicit_rhs)` output (and hence
    /// with the algebraic refresh plan's `row_idx`). Used by the state-only path
    /// to propagate the state seed through the algebraic projection
    /// (`d(alg)/d(state)`). Distinct from the tensor `implicit_jacobian_v`, whose
    /// scalarization is not row-aligned when the system has linear
    /// (`LinSolve`/`MatMul`) blocks.
    pub implicit_jacobian_v_scalar: ScalarProgramBlock,
    /// Forward-mode state Jacobian-vector product for
    /// [`ContinuousSolveSystem::manifold_residual`].
    pub manifold_jacobian_v: ComputeBlock,
    /// Full state-derivative JVP over solver Y followed by parameters.
    pub compact_full_jacobian_v: Option<std::sync::Arc<ComputeBlock>>,
    /// Scalar-only derivative JVP, used when there is no compact owner.
    pub full_jacobian_v: ScalarProgramBlock,
}

#[derive(Clone, Debug, Default)]
pub struct InitializationSolveArtifacts {
    /// Constructor-derived metadata; canonical Solve replay reconstructs it.
    pub structural: InitializationStructuralArtifacts,
    pub residual_jacobian_v: ComputeBlock,
    /// Forward-mode JVP of the initialization update rows over
    /// `[solver-y | parameter]` seeds, row-aligned with `update_rhs`. It carries
    /// a seed through the bindings of the settled initialization view; `None`
    /// when a row has no derivative lowering.
    pub update_jacobian_v: Option<ScalarProgramBlock>,
}

/// What the MLS §8.6 initialization projection does with one residual row.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub enum InitializationRowRole {
    /// A projection block solves this row for the coordinate `row_targets` names.
    Solved,
    /// The row is solved for an initialization unknown after reconstructing the
    /// simultaneous continuous algebraic/output coordinates. Its Jacobian is
    /// the total derivative of that settled residual, not the partial derivative
    /// of the stored algebraic seed.
    SolvedThroughAlgebraicRefresh,
    /// Every coordinate the row reads is determined by something other than this
    /// row — a `fixed = true` start, a pin, a binding, or another block — so the
    /// row is a consistency check between values the rest of the system fixed.
    /// MLS §8.6 permits such a row; a failure of one is a contradiction between
    /// declarations, not an unsolved coordinate.
    #[default]
    SurplusCheck,
    /// A consistency check over a reconstructed continuous algebraic/output.
    /// It is not assigned a projection unknown, but must observe the same
    /// settled continuous system as algebraically coupled solved rows.
    SurplusAlgebraicCheck,
    /// The row reads a coordinate the projection does not own, so nothing solved
    /// it and the residual is a check over a value the row cannot control.
    UnownedCoordinate(InitializationCoordinateKind),
}

/// Which coordinate kind kept a residual row out of the planned unknown space.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub enum InitializationCoordinateKind {
    /// A continuous algebraic or output coordinate. The initialization residual
    /// is certified against a reconstructed value, but the reduced
    /// initialization projection does not yet own the coordinate or its total
    /// derivative through the continuous system.
    Algebraic,
    /// A discrete-time coordinate or its `pre` value.
    Discrete,
    /// A coordinate the lowering cannot read per scalar: an array state, a
    /// multi-scalar row, or a structured family point.
    Unreadable,
    /// A coordinate the projection could own, but whose component the planner
    /// could not make square.
    Unmatched,
    /// Any other coordinate outside the planned space: a delay, a `previous`,
    /// a relation memory, or a terminal.
    Other,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub enum EventIterationValueKind {
    Real,
    Integer,
    Boolean,
    /// Positive integral ordinal. The DAE currently erases the declared upper
    /// literal bound; restoring that bound is a tracked upstream obligation.
    Enumeration,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub enum EventIterationOwner {
    Hold,
    /// An initialization action produces this entire Boolean value.
    MatrixReceipt {
        action_index: usize,
    },
    ScalarRows {
        start_row: usize,
    },
    StructuredUpdate {
        update_index: usize,
    },
    GuardedAssignment {
        program_index: usize,
        target_range_index: usize,
    },
    EventTransaction {
        program_index: usize,
        target_index: usize,
    },
    Partitioned {
        first_partition: usize,
        partition_count: usize,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Deserialize, Serialize)]
pub struct EventIterationPartition {
    pub scalar_start: usize,
    pub scalar_count: usize,
    pub owner: EventIterationOwner,
}

#[derive(Clone, Copy, Debug, PartialEq, Deserialize, Serialize)]
pub struct EventIterationRun {
    /// Canonical typed variable-storage owner.
    pub variable: usize,
    pub pre_binding_start: usize,
    pub owner: EventIterationOwner,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct EventIterationPlan {
    pub runs: Vec<EventIterationRun>,
    pub partitions: Vec<EventIterationPartition>,
    /// How every executor walks the iteration (SPEC_0044 ME-EVENT-006).
    #[serde(default)]
    pub schedule: EventIterationSchedule,
}

impl EventIterationPlan {
    /// A plan over `runs` walked by the standard schedule.
    pub fn new(runs: Vec<EventIterationRun>) -> Self {
        Self {
            runs,
            partitions: Vec::new(),
            schedule: EventIterationSchedule::standard(),
        }
    }

    pub fn new_partitioned(
        runs: Vec<EventIterationRun>,
        partitions: Vec<EventIterationPartition>,
    ) -> Self {
        Self {
            runs,
            partitions,
            schedule: EventIterationSchedule::standard(),
        }
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct DiscreteSolveSystem {
    /// Compact compiler-owned Appendix-B iteration catalog.
    pub event_iteration_plan: EventIterationPlan,
    pub runtime_assignment_rhs: ScalarProgramBlock,
    pub runtime_assignment_targets: Vec<ScalarSlot>,
    /// Compiler certificate for whether each runtime assignment evaluates a
    /// relation (directly or through another runtime assignment).
    pub runtime_assignment_roles: Vec<RuntimeAssignmentRole>,
    /// Relation-free root-driven assignments that remain valid after event
    /// `pre` history has committed.
    pub post_commit_assignment_rhs: ScalarProgramBlock,
    pub post_commit_assignment_targets: Vec<ScalarSlot>,
    /// Runtime-row owner copied by each post-commit row. Shape validation
    /// proves the copy is exact and the owner is relation-free.
    pub post_commit_assignment_runtime_rows: Vec<usize>,
    pub rhs: ScalarProgramBlock,
    pub update_targets: Vec<ScalarSlot>,
    pub row_roles: Vec<DiscreteRowRole>,
    pub pre_modes: Vec<DiscreteEventPreMode>,
    pub observation_refresh: Vec<bool>,
    /// Construction certificate: at least one selected scalar observation
    /// row reads Y storage and therefore must be rechecked after continuous
    /// algebraic projection. False proves that one discrete refresh followed
    /// by one projection is the complete public fixed point.
    #[serde(default)]
    pub observation_refresh_reads_y: bool,
    /// Compiler-derived effect of changing each scalar update target on an
    /// integrator's continuous multistep history.
    ///
    /// This vector is row-aligned with `rhs`. A runtime may join the effect
    /// with exact update changes, but must not recover it from row position or
    /// model identity.
    pub integrator_history_effects: Vec<IntegratorHistoryEffect>,
    /// Periodic activation owner for each discrete row.
    ///
    /// `None` denotes an ordinary event-iteration row. A clock-owned row is
    /// evaluated only when the referenced exact lattice ticks.
    pub clock_owners: Vec<Option<PeriodicClockId>>,
    /// Correlated guarded updates retain one compact result program and one
    /// ordered target-range catalog. Scalar coordinate rows are derived only
    /// by evaluator/backend adapters.
    pub guarded_assignments: Vec<GuardedAssignmentProgram>,
    /// Model-level event algorithms remain one ordered typed transaction
    /// across mixed discrete Real and discrete-valued storage.
    pub event_transactions: Vec<EventTransactionProgram>,
    /// Compact B.1c maps. Scalar owners remain in `rhs`; a structured owner is
    /// represented exactly once here and is scalarized only by evaluation or
    /// backend adapter APIs.
    #[serde(default)]
    pub structured_rhs: ComputeBlock,
    #[serde(default)]
    pub structured_updates: Vec<StructuredDiscreteUpdate>,
    /// SPEC_0040 SOLVE-C57 (implementing toward SPEC_0046 SDO-001/SDO-002):
    /// the construction-issued same-tick execution order for every clock-owned
    /// discrete producer.
    ///
    /// Rank is the vector position — an issued value. The runtime executes the
    /// steps in this order against private work state so an ordinary
    /// same-instant read observes this tick's value while `pre`/`previous`/
    /// `sample(u)` reads keep their history lanes; the complete final target
    /// tuple still commits atomically after the last step. Equation-shaped
    /// producers owned by a DAE-C21/SOLVE-C55 event transaction are excluded;
    /// the complete transaction replaces them as one opaque outer-producer
    /// step. A runtime must never reconstruct this order from targets,
    /// names, spans, provenance, or program shape.
    #[serde(default)]
    pub clock_partition_order: Vec<ClockPartitionStep>,
    /// Exact causal definitions of the algebraic intermediates that sit on a
    /// same-tick path between two ordered producers (for example an alias
    /// chain `slow = fastAlias; fastAlias = fast`). Each output row refreshes
    /// one scalar coordinate into private work state only — intermediates
    /// become visible to later producers without committing unrelated targets.
    #[serde(default)]
    pub clock_partition_intermediates: ScalarProgramBlock,
    /// Work-state storage slot for each `clock_partition_intermediates` output
    /// row (row-aligned).
    #[serde(default)]
    pub clock_partition_intermediate_targets: Vec<ScalarSlot>,
    /// Exact consumer clock domains for each intermediate output row.
    ///
    /// A row is refreshed iff at least one domain in its non-empty set ticks.
    /// The structural same-tick proof issues these sets; execution only
    /// replays them and never reconstructs dependency liveness.
    #[serde(default)]
    pub clock_partition_intermediate_clocks: Vec<Vec<PeriodicClockId>>,
}

/// One issued step of the SOLVE-C57 clock-partition same-tick schedule.
///
/// Each variant names one complete producer (or one intermediate-definition
/// refresh row) by its typed index; membership and order are decided once at
/// construction and never repaired at runtime.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum ClockPartitionStep {
    /// One clock-owned producer stored as contiguous output rows of
    /// [`DiscreteSolveSystem::rhs`] (all rows of one producer program).
    ScalarRows { start_row: usize, count: usize },
    /// One clock-owned [`DiscreteSolveSystem::guarded_assignments`] owner.
    GuardedAssignment { program_index: usize },
    /// One clock-owned [`DiscreteSolveSystem::structured_updates`] owner.
    StructuredUpdate { update_index: usize },
    /// One complete clock-owned [`EventTransactionProgram`] outer producer.
    /// Its source-ordered statement body remains opaque to this schedule; only
    /// its complete final tuple becomes visible to later steps.
    EventTransaction { program_index: usize },
    /// Refresh one [`DiscreteSolveSystem::clock_partition_intermediates`] row
    /// into private work state (never committed by the discrete pass).
    Intermediate { row: usize },
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub enum RuntimeAssignmentRole {
    /// The row consumes already-selected values without evaluating a relation.
    RelationFree,
    /// The row evaluates a relation, depends on such a row, or writes relation memory.
    #[default]
    RelationEvaluating,
}

/// Compact target projection and row policy for one structured B.1c map node.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct StructuredDiscreteUpdate {
    /// Absolute index into [`DiscreteSolveSystem::structured_rhs`] nodes.
    pub node_index: usize,
    pub target: StructuredDiscreteTargetMap,
    pub role: DiscreteRowRole,
    pub pre_mode: DiscreteEventPreMode,
    pub observation_refresh: bool,
    pub integrator_history_effect: IntegratorHistoryEffect,
    pub clock_owner: Option<PeriodicClockId>,
}

/// One compact affine projection from map points to consecutive Y/P storage.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct StructuredDiscreteTargetMap {
    pub base: ScalarSlot,
    pub map: TensorOutputMap,
}

impl DiscreteSolveSystem {
    /// Borrow the periodic clocks of one event-iteration run, sorted and
    /// distinct; empty for a run that iterates with the event (SPEC_0044
    /// ME-EVENT-006). A guarded `when`/`elsewhen` over different periodic
    /// clocks is owned by each. Clock-owned runs advance their `previous()`
    /// history on their tick when the event commits and take no part in the
    /// pass-to-pass fixed point.
    pub fn event_iteration_run_clocks(
        &self,
        run: &EventIterationRun,
    ) -> Result<&[PeriodicClockId], &'static str> {
        match run.owner {
            EventIterationOwner::Partitioned {
                first_partition,
                partition_count,
            } => self.partitioned_event_iteration_clock(first_partition, partition_count),
            owner => self.event_iteration_leaf_clock(owner),
        }
    }

    fn partitioned_event_iteration_clock(
        &self,
        first_partition: usize,
        partition_count: usize,
    ) -> Result<&[PeriodicClockId], &'static str> {
        if partition_count == 0 {
            return Err("event-iteration partition owner is empty");
        }
        let end = first_partition
            .checked_add(partition_count)
            .ok_or("event-iteration partition range overflowed")?;
        let partitions = self
            .event_iteration_plan
            .partitions
            .get(first_partition..end)
            .ok_or("event-iteration partition range is out of bounds")?;
        let clock = self.event_iteration_leaf_clock(partitions[0].owner)?;
        for partition in &partitions[1..] {
            if self.event_iteration_leaf_clock(partition.owner)? != clock {
                return Err("event-iteration partition owners disagree on their typed clock");
            }
        }
        Ok(clock)
    }

    fn event_iteration_leaf_clock(
        &self,
        owner: EventIterationOwner,
    ) -> Result<&[PeriodicClockId], &'static str> {
        match owner {
            EventIterationOwner::Hold | EventIterationOwner::MatrixReceipt { .. } => Ok(&[]),
            EventIterationOwner::ScalarRows { start_row } => self
                .clock_owners
                .get(start_row)
                .map(Option::as_slice)
                .ok_or("event-iteration scalar owner clock is out of bounds"),
            EventIterationOwner::StructuredUpdate { update_index } => self
                .structured_updates
                .get(update_index)
                .map(|update| update.clock_owner.as_slice())
                .ok_or("event-iteration structured owner clock is out of bounds"),
            EventIterationOwner::GuardedAssignment { program_index, .. } => self
                .guarded_assignments
                .get(program_index)
                .map(|program| program.clock_owners())
                .ok_or("event-iteration guarded owner clock is out of bounds"),
            EventIterationOwner::EventTransaction {
                program_index,
                target_index,
            } => self
                .event_transactions
                .get(program_index)
                .and_then(|transaction| transaction.targets().get(target_index))
                .map(|target| target.clock_owners())
                .ok_or("event-iteration transaction owner clock is out of bounds"),
            EventIterationOwner::Partitioned { .. } => {
                Err("event-iteration partitions cannot contain partitioned owners")
            }
        }
    }

    /// Checked scalar adapter view for one compact structured update.
    ///
    /// Each pair is `(target slot, structured_rhs output lane)`. Backends use
    /// this at their scalar boundary; the Solve IR retains only the compact map.
    pub fn structured_assignments(
        &self,
        update_index: usize,
    ) -> Result<Vec<(ScalarSlot, usize)>, SolveProblemShapeContractError> {
        let update = self.structured_updates.get(update_index).ok_or(
            SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: usize::MAX,
                detail: "update index is out of bounds",
                span: None,
            },
        )?;
        let node = self.structured_rhs.nodes.get(update.node_index).ok_or(
            SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "compute node index is out of bounds",
                span: None,
            },
        )?;
        let ComputeNode::Map {
            domain,
            output_map,
            span,
            ..
        } = node
        else {
            return Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "compute node is not a Map",
                span: None,
            });
        };
        let sources = output_map.output_indices(domain).map_err(|_| {
            SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "compute output projection is invalid",
                span: Some(*span),
            }
        })?;
        let targets = update.target.map.output_indices(domain).map_err(|_| {
            SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "target projection is invalid",
                span: Some(*span),
            }
        })?;
        if sources.len() != targets.len() {
            return Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                update_index,
                node_index: update.node_index,
                detail: "compute and target projections have different cardinality",
                span: Some(*span),
            });
        }
        targets
            .into_iter()
            .zip(sources)
            .map(|(offset, source)| {
                offset_scalar_slot(update.target.base, offset)
                    .map(|target| (target, source))
                    .ok_or(SolveProblemShapeContractError::StructuredDiscreteUpdate {
                        update_index,
                        node_index: update.node_index,
                        detail: "target base is not Y/P storage or its offset overflows",
                        span: Some(*span),
                    })
            })
            .collect()
    }
}

fn offset_scalar_slot(base: ScalarSlot, offset: usize) -> Option<ScalarSlot> {
    match base {
        ScalarSlot::Y { index, .. } => index.checked_add(offset).map(scalar_slot_y),
        ScalarSlot::P { index, .. } => index.checked_add(offset).map(scalar_slot_p),
        ScalarSlot::Time | ScalarSlot::Constant(_) => None,
    }
}

/// MLS §8.5: an event at a static instant (`scheduled_time_events`) reads the
/// current event-iteration values, and its time relation is observed at the
/// instant's right limit.
pub const SCHEDULED_INSTANT_PRE_MODE: DiscreteEventPreMode = DiscreteEventPreMode::FollowCurrent;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct SolveEventPartition {
    pub root_conditions: ScalarProgramBlock,
    pub root_relation_memory_targets: Vec<Option<ScalarSlot>>,
    pub root_zero_domains: Vec<RootZeroDomain>,
    /// Compiler certificate describing which root memories may participate in
    /// post-commit algebraic coupling.
    pub root_relation_refresh_roles: Vec<RootRelationRefreshRole>,
    /// The roots with relation memory whose side is fixed for a whole event
    /// pass, in root order (`SolveProblem::derive_pass_fixed_relation_roots`).
    /// Worked out once at lowering and checked against the derivation when
    /// a problem is validated; the mode search leaves them out (SPEC_0044
    /// ME-EVENT-008).
    pub pass_fixed_relation_roots: Vec<usize>,
    /// Hidden P slots that retain the previous value of each DAE condition.
    ///
    /// Event-action programs read these slots to distinguish a rising edge
    /// from a condition that merely remains true across an unrelated event.
    pub condition_memory_parameter_indices: Vec<usize>,
    pub scheduled_root_conditions: Vec<ScheduledRootCondition>,
    pub scheduled_time_events: Vec<f64>,
    pub dynamic_time_event_names: Vec<String>,
    pub dynamic_time_event_rhs: ScalarProgramBlock,
    pub action_conditions: ScalarProgramBlock,
    pub actions: Vec<SolveEventAction>,
    pub has_terminal_event: bool,
    pub delays: SolveDelayPartition,
}

impl SolveEventPartition {
    /// The roots a [`EventPassStep::FrozenRelationRefresh`] encodes, in root
    /// order: every root with relation memory whose refresh role is not
    /// [`RootRelationRefreshRole::AlgebraicDependent`]. They read no projected
    /// coordinate, so their side is exact under the current `pre` and
    /// parameters (SPEC_0044 ME-EVENT-006). Executors walk this list; none
    /// decides membership itself.
    pub fn frozen_refresh_roots(&self) -> Vec<usize> {
        self.root_relation_memory_targets
            .iter()
            .enumerate()
            .filter(|(root, target)| {
                target.is_some()
                    && self.root_relation_refresh_roles.get(*root)
                        != Some(&RootRelationRefreshRole::AlgebraicDependent)
            })
            .map(|(root, _)| root)
            .collect()
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub enum RootRelationRefreshRole {
    #[default]
    Frozen,
    AlgebraicDependent,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct SolveDelayPartition {
    /// Current-value expressions whose accepted values populate history.
    pub source_rhs: ScalarProgramBlock,
    /// Delay amount evaluated at the query time.
    pub delay_time_rhs: ScalarProgramBlock,
    /// Maximum retained history horizon. When source `delayMax` is omitted,
    /// this row is identical to the corresponding delay-time row.
    pub delay_max_rhs: ScalarProgramBlock,
    /// Runtime-managed P slot receiving the delayed value for each row.
    pub value_parameter_indices: Vec<usize>,
    /// Whether the source uses piecewise-constant history rather than linear
    /// interpolation between accepted points.
    pub source_is_discrete: Vec<bool>,
}

impl SolveDelayPartition {
    /// Whether a channel's source, delay time or maximum delay reads a solver
    /// coordinate in `state_count..y_len`: an algebraic or output the
    /// continuous equations determine. While initializing, a delayed value is
    /// its source (MLS 3.6 §3.7.2) at the coordinate the continuous equations
    /// settle (§8.6), so such a read needs the algebraic refresh first rather
    /// than the stored seed.
    #[must_use]
    pub fn reads_solver_slots_from(&self, state_count: usize, y_len: usize) -> bool {
        let slots = (state_count..y_len).collect::<std::collections::BTreeSet<_>>();
        !slots.is_empty()
            && [&self.source_rhs, &self.delay_time_rhs, &self.delay_max_rhs]
                .into_iter()
                .flat_map(|block| block.programs().iter().flatten())
                .any(|op| op.reads_y_index_in(&slots))
    }
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub enum RootZeroDomain {
    Positive,
    NonPositive,
    #[default]
    Previous,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ScheduledRootCondition {
    pub root_index: usize,
    pub period_seconds: f64,
    pub phase_seconds: f64,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct SolveEventAction {
    pub kind: SolveEventActionKind,
    pub message: SolveEventMessage,
    pub span: rumoca_core::Span,
    pub origin: String,
    /// Exact periodic owner for a clock-scoped action.
    ///
    /// `None` denotes an ordinary state/event action. A clock-owned action is
    /// eligible only when this schedule ticks; the condition program retains
    /// its activation lane as a local semantic guard.
    #[serde(default)]
    pub clock_owner: Option<PeriodicClockId>,
    /// Wire recipe for the checked projection of one source invocation.
    /// A detached recipe grants no authority; the observer borrows its exact
    /// model table, source program and ordered action inventory together.
    #[serde(default)]
    pub assertion_projection: Option<SolveAssertionActionProjection>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct SolveAssertionActionProjection {
    site: crate::SolvePureCallSite,
    predicate_output: usize,
}

impl SolveAssertionActionProjection {
    pub fn new(site: crate::SolvePureCallSite, predicate_output: usize) -> Option<Self> {
        site.outputs().get(predicate_output)?.assertion_level()?;
        Some(Self {
            site,
            predicate_output,
        })
    }

    #[must_use]
    pub const fn site(&self) -> &crate::SolvePureCallSite {
        &self.site
    }

    #[must_use]
    pub const fn predicate_output(&self) -> usize {
        self.predicate_output
    }
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct SolveEventMessage {
    pub parts: Vec<SolveEventMessagePart>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub enum SolveEventMessagePart {
    Text(String),
    Conversion {
        value: Vec<LinearOp>,
        source: SolveStringConversionSource,
        format: SolveStringConversionFormat,
    },
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum SolveStringConversionSource {
    Real,
    Integer,
    Boolean,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub enum SolveStringConversionFormat {
    Options {
        minimum_length: Option<Vec<LinearOp>>,
        left_justified: Option<Vec<LinearOp>>,
        significant_digits: Option<Vec<LinearOp>>,
    },
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub enum SolveEventActionKind {
    /// An error-level assertion: a true action condition aborts the run.
    Assert,
    Terminate,
    /// A warning-level assertion (MLS §8.3.7): a true action condition is
    /// reported and never aborts the run, creates an event, or influences
    /// step control. It owns no root program.
    Warning,
    /// A model message (MLS 3.7 §12.9 `ModelicaInternal_print` to the
    /// terminal): each settled event at which the action condition is true
    /// reports the message once. It never aborts the run, creates an event,
    /// or influences step control, and owns no root program.
    Print,
    /// Commit the Modelica matrix and then report the optional success message.
    Matrix(Box<SolveMatrixOutput>),
}

impl SolveEventActionKind {
    pub fn publishes_output(&self) -> bool {
        matches!(self, Self::Print | Self::Matrix(_))
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct SolveClockPartition {
    pub periodic_event_schedules: Vec<PeriodicEventSchedule>,
    /// Hidden Boolean-as-Real P slot for each typed periodic clock.
    ///
    /// The runtime derives each value from the schedule at the current event
    /// instant. These lanes make clock leaves computable inside mixed
    /// condition DAGs without creating another clock or row owner.
    pub activation_parameter_indices: Vec<usize>,
}

impl SolveClockPartition {
    pub fn periodic_clock_id(&self, index: usize) -> Option<PeriodicClockId> {
        self.periodic_event_schedules
            .get(index)
            .and_then(|_| u32::try_from(index).ok())
            .map(PeriodicClockId)
    }

    pub fn periodic_schedule(&self, clock: PeriodicClockId) -> Option<&PeriodicEventSchedule> {
        self.periodic_event_schedules.get(clock.index())
    }
}

/// Typed identity of one periodic schedule in a [`SolveClockPartition`].
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(transparent)]
pub struct PeriodicClockId(u32);

impl PeriodicClockId {
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub enum DiscreteEventPreMode {
    /// Use the value from the start of the current clock/event tick.
    EventEntry,
    /// Hold `pre(..)` fixed for one event-iteration pass.
    Fixed,
    /// Read the current event-iteration fixed-point state.
    #[default]
    FollowCurrent,
}

/// Whether changing one typed discrete owner can invalidate continuous
/// integrator history.
///
/// `Preserve` is positive compiler evidence. The fail-closed default is
/// `Restart`, used whenever lowering cannot prove the dependency absent.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum IntegratorHistoryEffect {
    Preserve,
    #[default]
    Restart,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum DiscreteRowRole {
    /// A B.1c equation that participates in initialization and event iteration.
    Equation,
    /// An assignment that executes only on its owning event edge.
    EventAction,
    /// Runtime memory for detecting a condition edge.
    ConditionMemory,
    /// The numeric step of a model-level quotient, held between events.
    /// The checked root index binds its live ratio to the producer; the same
    /// producer initializes its exclusive private parameter slot. On a checked
    /// structured update, it owns the Map's whole private P span and this index
    /// names the first root in the domain-ordered root view. The same prepared
    /// Map, not a duplicated initialization program, initializes that span.
    QuotientMemory { step: UnaryOp, root_index: usize },
    /// Condition memory whose condition reads a periodic clock activation
    /// lane (`clocks.activation_parameter_indices`).
    ///
    /// MLS §3.7.5 makes `sample(start, interval)` true only at its tick
    /// instants, so the left limit a later instant reads is the condition with
    /// every activation lane cleared. A runtime re-evaluates these rows with
    /// the lanes at zero once an event has converged, and seeds them that way
    /// at initialization; inside the tick's own event iteration they follow
    /// the current value like any other buffer.
    PulseConditionMemory,
}

impl DiscreteRowRole {
    /// Whether this row is the edge buffer of a condition, of either kind.
    #[must_use]
    pub const fn is_condition_memory(self) -> bool {
        matches!(self, Self::ConditionMemory | Self::PulseConditionMemory)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct PeriodicEventSchedule {
    lattice: rumoca_core::ClockLattice,
    anchor: rumoca_core::ClockPhaseAnchor,
}

impl PeriodicEventSchedule {
    /// MLS §16.5: a clock tick reads `pre` at the start of the tick, its
    /// instant's left limit, so a time relation that switches at the tick is
    /// still on its pre-event branch there.
    pub const ENTRY_PRE_MODE: DiscreteEventPreMode = DiscreteEventPreMode::EventEntry;

    /// Construct an exact rational schedule from finite second values.
    ///
    /// This is the external-boundary constructor for solver fixtures and
    /// decoded configuration. Compiler lowering should pass its already proven
    /// [`rumoca_core::ClockLattice`] through [`Self::new`].
    pub fn from_seconds(
        period: f64,
        phase: f64,
    ) -> Result<Self, rumoca_core::ClockLatticeErrorKind> {
        Self::new(rumoca_core::ClockLattice::from_seconds(period, phase)?)
    }

    pub fn new(
        lattice: rumoca_core::ClockLattice,
    ) -> Result<Self, rumoca_core::ClockLatticeErrorKind> {
        Self::from_schedule(rumoca_core::PeriodicClockSchedule::absolute(lattice)?)
    }

    pub fn from_schedule(
        schedule: rumoca_core::PeriodicClockSchedule,
    ) -> Result<Self, rumoca_core::ClockLatticeErrorKind> {
        let schedule = match schedule.anchor() {
            rumoca_core::ClockPhaseAnchor::Absolute => {
                rumoca_core::PeriodicClockSchedule::absolute(schedule.lattice())?
            }
            rumoca_core::ClockPhaseAnchor::SimulationStart => {
                rumoca_core::PeriodicClockSchedule::simulation_start_relative(schedule.lattice())?
            }
        };
        Ok(Self {
            lattice: schedule.lattice(),
            anchor: schedule.anchor(),
        })
    }

    /// The authoritative exact rational lattice (MLS §16.3/§16.5).
    pub const fn lattice(&self) -> rumoca_core::ClockLattice {
        self.lattice
    }

    pub const fn anchor(&self) -> rumoca_core::ClockPhaseAnchor {
        self.anchor
    }

    /// Resolve a simulation-start-relative phase for one ME instance.
    pub fn resolved_at(&self, start_time: f64) -> Result<Self, rumoca_core::ClockLatticeErrorKind> {
        let schedule = match self.anchor {
            rumoca_core::ClockPhaseAnchor::Absolute => {
                rumoca_core::PeriodicClockSchedule::absolute(self.lattice)?
            }
            rumoca_core::ClockPhaseAnchor::SimulationStart => {
                rumoca_core::PeriodicClockSchedule::simulation_start_relative(self.lattice)?
            }
        };
        Self::from_schedule(schedule.resolve_at(start_time)?)
    }

    pub fn period_seconds(&self) -> f64 {
        self.lattice.period_seconds()
    }

    pub fn phase_seconds(&self) -> f64 {
        self.lattice.phase_seconds()
    }

    /// Instant of tick `index` in seconds, computed exactly then rounded once.
    ///
    /// A schedule with no rational form or a tick outside the exact integer
    /// representation reports the original lattice error. Authoritative
    /// schedulers must not replace that failure with floating-point arithmetic.
    pub fn exact_tick_time_seconds(
        &self,
        index: impl Into<i128>,
    ) -> Result<f64, rumoca_core::ClockLatticeErrorKind> {
        self.lattice.tick_time_seconds(index)
    }
}

impl Default for PeriodicEventSchedule {
    fn default() -> Self {
        Self::new(
            rumoca_core::ClockLattice::from_interval_counter(1, 1)
                .expect("one-second clock lattice is valid"),
        )
        .expect("one-second periodic schedule is valid")
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PeriodicEventScheduleWire {
    lattice: rumoca_core::ClockLattice,
    #[serde(default)]
    anchor: rumoca_core::ClockPhaseAnchor,
}

impl<'de> Deserialize<'de> for PeriodicEventSchedule {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let wire = PeriodicEventScheduleWire::deserialize(deserializer)?;
        let schedule = match wire.anchor {
            rumoca_core::ClockPhaseAnchor::Absolute => {
                rumoca_core::PeriodicClockSchedule::absolute(wire.lattice)
            }
            rumoca_core::ClockPhaseAnchor::SimulationStart => {
                rumoca_core::PeriodicClockSchedule::simulation_start_relative(wire.lattice)
            }
        }
        .map_err(serde::de::Error::custom)?;
        Self::from_schedule(schedule).map_err(serde::de::Error::custom)
    }
}

/// Source slot for a `__pre__.*` parameter binding.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub enum PreParamSource {
    /// Copy from `y[index]` at event entry.
    Y { index: usize },
    /// Copy from `p[index]` (snapshot) at event entry.
    P { index: usize },
}

/// Maps a `__pre__.*` parameter's P-slot to the source slot it should be
/// snapshot-copied from at event entry. Built by phase-solve-lower from the
/// VarLayout after DAE-IR pre_lowering has run.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PreParamBinding {
    pub dest_p_index: usize,
    pub source: PreParamSource,
    /// Owning periodic clock for MLS §16 `previous()` history.
    ///
    /// `None` denotes ordinary Modelica `pre()` history and is committed after
    /// every event. A scheduled binding is committed only when this clock
    /// ticks, so unrelated roots and other clocks cannot advance its history.
    pub clock_schedule: Option<PeriodicEventSchedule>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SolveVariableMeta {
    pub name: String,
    pub source_span: Span,
    pub role: String,
    pub is_state: bool,
    pub value_type: Option<String>,
    pub variability: Option<String>,
    pub time_domain: Option<String>,
    pub unit: Option<String>,
    pub start: Option<String>,
    pub min: Option<String>,
    pub max: Option<String>,
    pub nominal: Option<String>,
    pub fixed: Option<bool>,
    pub description: Option<String>,
    /// For a scalar of a generated state that a reduced state selection
    /// integrates, the source scalar it equals; `None` for every other
    /// visible scalar, each of which is its own declaration.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub state_coordinate: Option<SolveStateCoordinate>,
    /// For a scalar whose defining equation makes it the angle of a phasor,
    /// or the cosine of that angle, that fact; `None` for every other
    /// visible scalar.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub phasor: Option<SolvePhasor>,
}

/// The phasor one visible scalar is a function of: its defining equation
/// reads `atan2(im, re)`. Its angle is a principal value, meaningful only
/// modulo `2*pi`, and neither the angle nor its cosine is defined where the
/// phasor `(re, im)` is zero.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct SolvePhasor {
    pub function: SolvePhasorFunction,
    /// The phasor's two operands when each is a visible scalar up to sign;
    /// `None` for an angle of operands that are not both visible scalars.
    /// The cosine of an angle is recorded only with its components.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub components: Option<SolvePhasorComponents>,
}

/// The two visible scalars a phasor's angle is `atan2(im, re)` of.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct SolvePhasorComponents {
    pub re: String,
    pub im: String,
}

/// How a scalar depends on the angle of its phasor.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolvePhasorFunction {
    /// The angle itself, on any `2*pi` branch.
    Angle,
    /// The cosine of the angle (a power factor).
    CosineOfAngle,
}

/// The source scalar one generated state coordinate equals: the
/// `derivative_order`-th time derivative of the visible scalar `variable`.
/// Order zero is the declared value itself.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct SolveStateCoordinate {
    pub variable: String,
    pub derivative_order: u32,
}

impl SolveStateCoordinate {
    /// The coordinate named as its source scalar wrapped in `derivative_order`
    /// `der`s, as a state-selection record names a formal derivative.
    pub fn source_name(&self) -> String {
        derivative_name(&self.variable, self.derivative_order as usize)
    }
}

/// `name` wrapped in `order` `der`s: the name of the `order`-th formal time
/// derivative of a source scalar; order zero is the scalar itself.
pub fn derivative_name(name: &str, order: usize) -> String {
    (0..order).fold(name.to_string(), |name, _| format!("der({name})"))
}

/// Solver-facing Solve IR package.
///
/// This is pure data. DAE inspection, scalarization, start evaluation, and
/// mass-matrix extraction happen before this value is constructed.
#[derive(Clone, Debug, Default)]
pub struct SolveModel {
    pub problem: SolveProblem,
    /// Exact pure DAE call frames shared by value, root, action, and visible
    /// projections. Empty minimal fixtures still carry the canonical binary64
    /// arithmetic profile; lowering never reconstructs this table from rows.
    pub pure_calls: SolvePureCallTable,
    pub artifacts: SolveArtifacts,
    pub initial_y: crate::SolveInitialValues,
    /// Positive nominal values aligned with solver `y` slots.
    pub solver_nominals: Vec<f64>,
    pub parameters: crate::SolveInitialValues,
    pub external_tables: ExternalTables,
    pub visible_projection: crate::VisibleProjection,
}
