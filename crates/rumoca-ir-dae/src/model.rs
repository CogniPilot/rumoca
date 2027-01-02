mod construction_checks;
mod root_metadata;
pub use root_metadata::{DaeRootKind, PartialRoot};
mod domains;
mod evaluable;
mod external_functions;
mod function_assigned_reads;
mod function_checks;
mod function_derivatives;
mod function_loop_capability;
mod function_loops;
mod function_reads;
mod function_region_views;
mod function_regions;
mod function_scopes;
pub(crate) mod initial_parameters;
mod model_conditionals;
mod runtime_quotients;
pub(crate) mod scoped_conditionals;
mod storage;
mod value_types;
mod variable_types;
mod variables;
mod view;
mod wire;

pub use function_region_views::{FunctionBranchView, FunctionConditionalBodyView};
use function_regions::FunctionRegion;
pub use function_regions::{FunctionAssignedState, FunctionBranchFinish, FunctionBranchOwner};
use initial_parameters::InitialParameterValueEntry;
pub use model_conditionals::{ModelArm, ModelConditional, ModelConditionalKind};
use std::marker::PhantomData;
pub use variables::Variables;
pub(crate) use variables::{scalar_fixed, uniform_fixed};

use rumoca_core::{
    ComponentReference, ExternalTableData, InlineAnnotation, SourceMap, Span, StateSelect,
    StructuredIndexDomain, TypeId, VarName,
};
use serde::{Deserialize, Serialize};

use crate::clocks::{
    ClockEntry, ClockOperation, ClockOwnershipEntry, ClockOwnershipView, ClockView, Clocks,
};
use crate::conditions::{
    ConditionEntry, ConditionOperation, ConditionView, Conditions, RelationEntry, RelationView,
    RootEntry, RootView, StructuredRootEntry, StructuredRootView,
};
use crate::discrete_values::{
    DiscreteBranchActivationEntry, DiscreteValueBranchEntry, DiscreteValueOwnerEntry,
    DiscreteValueOwnerView, DiscreteValueTopology, build_discrete_value_topology,
};
use crate::equations::{
    ContinuousEquations, DiscreteEquations, DiscreteRealActivation, DiscreteRealEquationEntry,
    DiscreteRealEquationView, EquationOwnerEntry, EquationOwnerKind, InitialDiscreteValueEntry,
    InitialDiscreteValueView, InitializationEquations, ResidualEquationEntry, ResidualShape,
    StructuredFamilyEntry,
};
use crate::events::{
    AssertionLevel, EventActionEntry, EventActionKind, EventActionOperation, EventActionView,
    Events, TimeEventEntry, TimeEventKind, TimeEventOperation, TimeEventView,
};
use crate::expression::{
    BinaryOperator, Coordinate, CoordinateInput, ExprNode, ExpressionArenaStorage,
    ExpressionVariability, Expressions, FrozenExpressionArenaStorage, ValueType, source_text,
};
use crate::temporal::{
    DelayEntry, DelayKind, DelayOperation, DelayView, PositiveParameterEntry,
    PositiveParameterView, PreviousEntry, PreviousView, Temporal, TerminalEntry, TerminalView,
};
use crate::{
    AlgebraicId, ClockId, ClockOwnershipId, ConditionId, ContinuousEquationId, ContinuousFamilyId,
    DaeConstructionError, DaeGeneration, DaeLiteral, DaeProvenance, DelayId, DiscreteRealId,
    DiscreteValueId, DiscreteValueOwnerId, DomainBinderId, DomainId, EventActionId, ExprId,
    FunctionConditionalId, FunctionDefinitionId, FunctionDerivativeId, FunctionFoldId, FunctionId,
    FunctionParameterId, FunctionValueId, InitializationEquationId, InitializationFamilyId,
    InputId, ModelEventTransactionId, ModelEventTransactions, ParameterId, PreviousId, RelationId,
    RootId, ScalarType, StateId, StructuredRootId, TerminalId, TimeEventId, ValueTypeId,
    VariableId,
};

pub(crate) use construction_checks::{
    check_provenance, check_type_capacity, checked_u32, duplicate, function_definition_rhs,
    incomplete, invalid_arity, unknown,
};

/// The one supported DAE wire version.
///
/// Wire records name their own columns, but ordinal-tagged encodings identify
/// enum variants positionally, so adding, removing, or reordering a wire
/// variant changes the decodable shape. Every such change bumps this constant,
/// and decode then rejects the superseded number instead of reading it.
///
/// 14 inserts `ConditionNodeWire::Always` at ordinal 1 and appends
/// `ConditionNodeWire::AnyRise`. The insertion shifts every later condition
/// ordinal, so a v13 payload decodes to the wrong variant rather than failing —
/// which is exactly the case this constant exists to reject.
///
/// 15 appends `CoordinateWire::PreState` and `CoordinateWire::PreAlgebraic`.
/// They sit at the tail deliberately: decode reads the whole payload before it
/// checks this number, so appended ordinals keep every earlier variant stable
/// and an old blob fails cleanly on the version instead of mis-decoding
/// mid-stream.
///
/// 16 extends periodic clock records with their typed phase anchor. This keeps
/// a schedule based on the simulation start instant distinct from an absolute
/// translation-time phase throughout checked DAE serialization.
///
/// 17 appends `PureBuiltin::Identity`. Appending preserves every prior enum
/// ordinal so superseded payloads decode structurally before the version gate
/// rejects them.
///
/// 18 appends `PureBuiltin::Vector` at ordinal 38. Its result shape remains
/// absent from the wire and is re-derived from the compact operand by checked
/// replay.
///
/// 19 appends `PureBuiltin::Transpose` at ordinal 39. Checked replay derives
/// its result by swapping only the first two operand axes.
///
/// 20 appends `PureBuiltin::Diagonal` at ordinal 40. Checked replay derives
/// both matrix extents from the compact vector operand.
///
/// 21 appends `PureBuiltin::OuterProduct` at ordinal 41. Checked replay derives
/// the matrix extents from the two compact vector operands in source order.
///
/// 22 adds the optional structured B.1c owner operation. Checked replay derives
/// scalar coverage from the referenced domain, view, targets, and branch values.
///
/// 23 appends `PureBuiltin::Skew` at ordinal 42. Checked replay derives the
/// fixed Real `[3, 3]` result from its compact Real 3-vector operand.
///
/// 24 appends `DaeGeneration::RuntimeDiscontinuity`. Runtime quotient owners
/// use this provenance for their generated continuous root surfaces.
///
/// 25 appends the checked cross-clock value-transfer expression node.
///
/// 27 adds compact structured root families. Checked replay derives their
/// scalar coverage from the referenced domain and binder-scoped relation.
///
/// 28 retains atomic function assignment groups, including multi-result calls
/// and conditional joins, as one checked statement owner during wire replay.
///
/// 29 retains the checked ordered branch correlation of an atomic function
/// conditional assignment group. The joined expressions remain the value
/// view, while code-generating projections no longer have to recover common
/// control flow from independently projected expressions.
///
/// 30 gives every exact pure function call occurrence one construction-issued
/// owner shared by all result projections. The owner holds one packed argument
/// range; checked replay rejects forward, foreign, or mismatched projections.
///
/// 31 adds checked model-event transactions. Each transaction preserves one
/// ordered algorithm activation across its mixed discrete Real and discrete
/// value projections, so wire replay cannot split one source execution into
/// independently executable output programs.
///
/// 32 gives every dynamic quotient one construction-recorded runtime owner.
/// A model owner's generated indicator batch, relation, activation
/// definition, and root are absent from the wire: an owner-marked quotient
/// operation and three positional stream markers carry only semantic inputs,
/// and replay regenerates every produced identity through the staged token,
/// verifying source-ordinal density with the exact owner widths (expression
/// nodes 7, packed operands 3; function owners 1 and 2).
///
/// 33 records each compact function fold's iteration-local values separately
/// from its carried targets. Replay clears those locals on entry and restores
/// the enclosing reaching definitions on exit, so a superseded payload cannot
/// reinterpret nonescaping scratch as loop-carried state.
/// 34 preserves checked first-derivative function links and their input roles.
/// 35 binds higher-order derivatives to their checked predecessor link.
/// 36 retains checked non-Real parameter definitions at initialization.
/// 37 appends the checked aggregate auxiliary `LinearSolve` pure function.
/// 38 preserves source-call ownership for supplied derivative invocations.
/// 39 records checked evaluability of `final` and `Evaluate=true` parameters.
/// 40 carries each function's MLS §18.3 inline request on the wire.
/// 41 adds the MLS §16.5.2 shifted event clock kind.
/// 42 records each variable's declared `input`/`output` prefix beside its
/// exported causality.
/// 43 marks a B.1c owner whose targets are unread observations of a
/// continuous-time definition, evaluated at every output point.
/// 44 adds an optional continuation predicate to compact function folds: a
/// bounded `while` loop is one fold that ends at its first false predicate,
/// which may read the pass's own binders (a run-time `for` bound).
/// 45 requires source/generated provenance on every structured domain binder.
/// 46 replays compact quotient boundaries through structured owner markers.
/// 47 replays issued model conditional arm contexts and guarded quotient owners.
/// 48 retains ordered function branch statements and reissues conditional
/// output projections from their checked source owner during wire replay.
/// 49 adds constructor-issued executed-path assignedness actions before
/// partial value projections, without any operand for an unwritten path.
/// 50 removes the superseded value-only conditional assignment-group wire;
/// ordered conditional statements are the only function-branch owners.
/// 52 retains constructor-checked whole or scalar B.1c target selections.
/// 53 retains function branch expression boundaries for checked lexical replay.
/// 54 lets a field of a returned record carry its executed-path assigned
/// state to the read (MLS §12.4.4): a function lists the parameters that may
/// arrive absent, an assignedness action states whether it is carried rather
/// than checked, and `pass_assigned` forwards a state to a call argument.
/// 55 retains each variable's declared `displayUnit` attribute.
/// 56 records a root class declared `partial` (MLS §4.6), with the span of its
/// name when the source has one; Solve lowering refuses it as a simulation model.
/// 57 names a declaration by its content-derived identity, the same in every
/// session, and an equation's occurrence by its declaring class instead of a
/// scope id.
/// 58 carries each variable's declared physical attributes (flow/stream
/// prefixes, `quantity`, declared type name).
/// 59 records how confident each variable's `start` is as a guess (MLS §8.6.2),
/// which decides the states an under-determined initialization leaves at their
/// start; a dump without it would initialize differently.
/// 60 adds the positional `runtime_axes` column to value types. Fixed shapes
/// encode `None`. Runtime descriptors carry their declared axis constraints.
/// 61 carries the binary scale of each exact periodic sample interval.
/// 62 preserves the target of a directed discrete Real when-assignment.
/// 63 distinguishes logical operands from explicit conditional arms.
/// 64 carries the complete native table inventory and its time coordinates.
/// 65 appends a when action for a call whose results are discarded.
/// 66 retains the canonical enumeration declaration of an external return.
/// 67 retains ordered procedure statements inside function bodies.
/// 68 preserves event calls of functions declaring no results.
/// 69 carries parameter-bound time table activation and origin expressions.
pub const DAE_SCHEMA_VERSION: u16 = 70;

pub use domains::Domains;
pub(crate) use domains::insert_domain;
use external_functions::build_external_body;
pub use external_functions::{
    ExternalArgument, ExternalFunctionBody, ExternalLanguage, ExternalLinkage, FunctionPurity,
    IoInterface,
};
pub(crate) use external_functions::{ExternalArgumentEntry, ExternalBodyEntry, NativeBodyBinding};
use function_checks::*;
use function_derivatives::FunctionDerivativeEntry;
pub use function_derivatives::FunctionDerivativeView;
pub(crate) use function_reads::{
    FunctionReadFact, FunctionReadMergeError, FunctionReadSet, FunctionReadSets,
};
pub use function_scopes::{FunctionScopeRelation, FunctionScopeView};
pub use runtime_quotients::QuotientReplayToken;
pub use value_types::ValueTypes;
use variable_types::VariableTypeCapability;

pub use view::{
    ConditionalExpressionOperands, ContinuousOwnerView, CoordinateView, DaeView, DomainView,
    ExpressionKind, ExpressionOperands, ExpressionOperation, ExpressionView, ExternalArgumentView,
    ExternalFunctionView, FunctionDefinitionValues, FunctionDefinitionView, FunctionFoldView,
    FunctionParameterView, FunctionStatementView, FunctionStatements, FunctionValueView,
    FunctionView, InitializationOwnerView, ModelConditionalView, NativeBodyView, RangeBoundView,
    RangeView, RecordFieldLayout, ResidualEquationView, RuntimeQuotientOwnerKind,
    RuntimeQuotientOwnerView, StringConversionFormatView, StructuredFamilyView, SubscriptView,
    SubscriptsView, UnitInterval, ValueTypeOperands, VariableIdentity, VariableView,
};

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct VariableEntry {
    pub(crate) name: VarName,
    pub(crate) role: VariableRole,
    variability: ExpressionVariability,
    pub(crate) value_type: u32,
    pub(crate) declaration: DaeProvenance,
    pub(crate) attributes: Option<VariableAttributesWire>,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct VariableAttributesWire {
    component_ref: Option<ComponentReference>,
    binding: Option<u32>,
    table_clock: Option<rumoca_core::table_runtime::TableClock<u32>>,
    start: Option<u32>,
    start_confidence: Vec<Option<rumoca_core::StartConfidence>>,
    fixed: Option<Vec<bool>>,
    min: Option<u32>,
    max: Option<u32>,
    nominal: Option<u32>,
    unit: Option<String>,
    display_unit: Option<String>,
    state_select: StateSelect,
    description: Option<String>,
    enumeration: Option<rumoca_core::EnumerationDeclaration>,
    physical: PhysicalAttributes,
    pub(crate) causality: VariableCausality,
    declared_causality: DeclaredCausality,
    is_tunable: bool,
    is_held: bool,
    evaluable: bool,
    origin: VariableOrigin,
}

impl VariableEntry {
    pub(crate) const fn declaration(&self) -> DaeProvenance {
        self.declaration
    }

    pub(crate) const fn attributes_missing(&self) -> bool {
        self.attributes.is_none()
    }

    pub(crate) fn is_discrete_value_input(&self) -> bool {
        self.role == VariableRole::DiscreteValue
            && self
                .attributes
                .as_ref()
                .is_some_and(|attributes| attributes.causality == VariableCausality::Input)
    }

    pub(crate) fn requires_discrete_value_owner(&self) -> bool {
        self.role == VariableRole::DiscreteValue
            && self.attributes.is_some()
            && !self.is_discrete_value_input()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum VariableRole {
    Parameter,
    Constant,
    Input,
    State,
    Algebraic,
    Output,
    DiscreteReal,
    DiscreteValue,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InputVariability {
    Discrete,
    Continuous,
}

impl InputVariability {
    const fn expression_variability(self) -> ExpressionVariability {
        match self {
            Self::Discrete => ExpressionVariability::Discrete,
            Self::Continuous => ExpressionVariability::Continuous,
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum VariableCausality {
    Input,
    Output,
    Parameter,
    CalculatedParameter,
    Independent,
    #[default]
    Local,
}

/// The `input`/`output` prefix of a declaration (MLS §4.4.2.2), independent
/// of where the declaration sits in the instance hierarchy.
///
/// [`VariableCausality`] is the exported causality, which is `Input` or
/// `Output` only for a public top-level interface, including inherited record
/// fields; an internal component's `output` is exported `Local` and keeps its
/// prefix here (SPEC_0040 DAE-C24).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DeclaredCausality {
    #[default]
    None,
    Input,
    Output,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum VariableOrigin {
    #[default]
    Source,
    Generated,
    InitializationInput(rumoca_core::initialization_input::InitializationInput),
}

/// Declared physical attributes of a variable: the connector prefixes
/// (MLS §9.3: `flow`, `stream`), the `quantity` attribute (MLS §4.9.1), and
/// the name of the declared type before short-class aliases are resolved
/// (e.g. `Modelica.Units.SI.Force`).
///
/// Descriptive metadata for consumers such as energy or passivity analysis;
/// no checked owner reads it.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct PhysicalAttributes {
    pub flow: bool,
    pub stream: bool,
    pub quantity: Option<String>,
    pub type_name: Option<String>,
}

#[derive(Debug, Clone, Default)]
pub struct VariableAttributes<'dae> {
    pub component_ref: Option<ComponentReference>,
    pub binding: Option<ExprId<'dae>>,
    /// Constructor timing operands of a parameterized native time table.
    pub table_clock: Option<rumoca_core::table_runtime::TableClock<ExprId<'dae>>>,
    pub start: Option<ExprId<'dae>>,
    /// How confident the `start` is as a guess (MLS §8.6.2), scalarized as
    /// `fixed` is: empty when nothing writes a start, so a default stands in
    /// for one; a single value broadcasts over every element; otherwise one
    /// value per element, which a generated coordinate vector needs because
    /// each of its elements carries the start of a different declaration.
    pub start_confidence: Vec<Option<rumoca_core::StartConfidence>>,
    pub fixed: Option<Vec<bool>>,
    pub min: Option<ExprId<'dae>>,
    pub max: Option<ExprId<'dae>>,
    pub nominal: Option<ExprId<'dae>>,
    pub unit: Option<String>,
    /// The declared `displayUnit` attribute (MLS §4.9.3.1): the unit a tool
    /// presents the value in, distinct from the `unit` it is computed in.
    pub display_unit: Option<String>,
    pub state_select: StateSelect,
    pub description: Option<String>,
    /// Declared physical attributes of the source declaration.
    pub physical: PhysicalAttributes,
    /// The declaration of the enumeration type of an enumeration variable
    /// (MLS §4.9.5), so a consumer that exposes the variable names its
    /// literals.
    pub enumeration: Option<rumoca_core::EnumerationDeclaration>,
    pub causality: VariableCausality,
    /// The source `input`/`output` prefix. An exported `Input` or `Output`
    /// causality requires the same declared causality (SPEC_0040 DAE-C24).
    pub declared_causality: DeclaredCausality,
    pub is_tunable: bool,
    pub is_held: bool,
    /// A `final` or `Evaluate=true` parameter or constant whose declaration
    /// binding is evaluable (MLS §4.5, §18.6; SPEC_0040 STRUCT-T10).
    pub evaluable: bool,
    pub origin: VariableOrigin,
}

/// Linear authority to attach forward-referencing variable attributes.
///
/// The token is branded, non-cloneable, and consumed by [`Variables::define`].
pub struct VariableReservation<'dae> {
    variable: VariableId<'dae>,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionEntry {
    construction_start: u32,
    construction_end: u32,
    name: VarName,
    parameters: Vec<u32>,
    results: Vec<u32>,
    parameter_values: Vec<FunctionParameterEntry>,
    pub(crate) values: Vec<FunctionValueEntry>,
    output_values: Vec<u32>,
    pub(crate) definitions: Vec<FunctionDefinitionEntry>,
    /// Region that owned each definition when construction issued it.
    ///
    /// Element `n` answers for `definitions[n]`: `None` when the definition was
    /// issued by the function's top-level body, and `Some(scope)` for the
    /// lexically innermost open region. The vector always advances
    /// with `definitions`, so a definition identity and its issuing scope are
    /// one construction fact and cannot drift apart.
    pub(crate) definition_scopes: Vec<Option<u32>>,
    scopes: Vec<FunctionScopeEntry>,
    branches: Vec<FunctionBranchEntry>,
    conditionals: Vec<ScopedFunctionConditionalEntry>,
    unfilled_branches: usize,
    pub(crate) folds: Vec<u32>,
    declaration: DaeProvenance,
    inline: InlineAnnotation,
    /// Parameter ordinals that may arrive without a value (MLS §12.4.4 read
    /// at the use): strictly increasing. A read of such a parameter is the
    /// checked read; only `PassAssigned` forwards its state unchecked.
    pub(crate) absent_parameters: Vec<u32>,
    /// Definitions issued by a carried assigned-state action, increasing:
    /// each holds a value or its absence.
    pub(crate) carried_definitions: Vec<u32>,
    derivatives: Vec<FunctionDerivativeEntry>,
    definition: Option<FunctionBodyEntry>,
    build: Option<FunctionBuildState>,
}

/// The one checked body a finalized function owns.
///
/// A function is either a Modelica algorithm body proven by assignment and
/// fold transitions, or an MLS §12.9 external interface. There is no third,
/// bodyless state a finalized `Dae` can hold.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum FunctionBodyEntry {
    Modelica(FunctionDefinitionWire),
    External(ExternalBodyEntry),
}

impl FunctionBodyEntry {
    fn modelica(&self) -> Option<&FunctionDefinitionWire> {
        match self {
            Self::Modelica(definition) => Some(definition),
            Self::External(_) => None,
        }
    }

    pub(crate) fn external(&self) -> Option<&ExternalBodyEntry> {
        match self {
            Self::Modelica(_) => None,
            Self::External(external) => Some(external),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
struct FunctionBuildState {
    current_values: Vec<FunctionValueState>,
    statements: Vec<FunctionStatementWire>,
    carried_targets: rustc_hash::FxHashSet<u32>,
    iteration_local_targets: rustc_hash::FxHashSet<u32>,
    /// Lexically innermost open loop, or `None` at the function's top level.
    ///
    /// Every definition insertion reads this one field, so the issuing scope is
    /// recorded by the same act that issues the definition identity.
    active_fold: Option<u32>,
    active_scope: Option<u32>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FunctionValueState {
    Unassigned,
    Assigned(u32),
    Conditional { owner: u32, value: u32 },
}

impl FunctionValueState {
    const fn definition(self) -> Option<u32> {
        match self {
            Self::Assigned(definition) => Some(definition),
            Self::Unassigned | Self::Conditional { .. } => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
struct FunctionScopeEntry {
    parent: Option<u32>,
}

#[derive(Debug, Clone, PartialEq)]
struct FunctionBranchEntry {
    scope: u32,
    expressions: std::ops::Range<u32>,
    incoming: Vec<FunctionValueState>,
    outgoing: Vec<FunctionValueState>,
    statements: Vec<FunctionStatementWire>,
    declaration: DaeProvenance,
}

#[derive(Debug, Clone, PartialEq)]
struct ScopedFunctionConditionalEntry {
    outputs: std::ops::Range<usize>,
    conditions: Vec<u32>,
    branches: Vec<u32>,
    fallback: u32,
    outgoing: Vec<FunctionValueState>,
    domain: Option<u32>,
    declaration: DaeProvenance,
}

struct FunctionLoopParent<'dae> {
    domain: Option<DomainId<'dae>>,
    current_values: Vec<FunctionValueState>,
    statements: Vec<FunctionStatementWire>,
    carried_targets: rustc_hash::FxHashSet<u32>,
    iteration_local_targets: rustc_hash::FxHashSet<u32>,
    active_fold: Option<u32>,
    active_scope: Option<u32>,
}

#[derive(Debug, Clone, PartialEq)]
struct FunctionParameterEntry {
    name: VarName,
    value_type: u32,
    declaration: DaeProvenance,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum FunctionValueRole {
    Output,
    Local,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionValueEntry {
    name: VarName,
    pub(crate) value_type: u32,
    role: FunctionValueRole,
    declaration: DaeProvenance,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionDefinitionEntry {
    target: u32,
    pub(crate) rhs: u32,
    provenance: DaeProvenance,
}

#[derive(Debug, Clone, PartialEq)]
enum FunctionStatementWire {
    /// The executed-path state of a partial value becomes a definition.
    /// Checked (`carried == false`): the path must have assigned it. Carried:
    /// the definition holds the value or its absence, for a field of the
    /// record a function returns (MLS §12.4.4, read at the use).
    RequireAssigned {
        owner: u32,
        target: u32,
        definition: u32,
        carried: bool,
    },
    Assignment {
        definition: u32,
    },
    AssignmentGroup {
        definitions: Vec<u32>,
    },
    Procedure {
        function: u32,
        arguments: Vec<u32>,
        provenance: DaeProvenance,
    },
    Assertion {
        condition: u32,
        message: u32,
        level: AssertionLevel,
        provenance: DaeProvenance,
    },
    For {
        fold: u32,
        statements: Vec<FunctionStatementWire>,
        provenance: DaeProvenance,
    },
    ScopedConditional {
        owner: u32,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionDefinitionWire {
    statements: Vec<FunctionStatementWire>,
    results: Vec<u32>,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionFoldEntry {
    pub(crate) function: u32,
    pub(crate) ordinal: u32,
    scope: u32,
    /// Owner-local ordinal of the loop this one is lexically nested inside.
    pub(crate) parent: Option<u32>,
    pub(crate) domain: u32,
    pub(crate) targets: Vec<u32>,
    /// Function locals defined afresh inside each iteration. They belong to
    /// the transition region but are neither initialized from nor returned in
    /// the carried tuple.
    pub(crate) iteration_locals: Vec<u32>,
    pub(crate) parameter_definitions: Vec<u32>,
    pub(crate) initial_definitions: Vec<u32>,
    pub(crate) update_definitions: Vec<u32>,
    pub(crate) output_definitions: Vec<u32>,
    /// A Boolean expression of the loop body scope, evaluated on the carried
    /// state at the start of each iteration; the first false value ends the
    /// fold with that state (a bounded `while`, MLS §11.2.3).
    pub(crate) continuation: Option<u32>,
    pub(crate) provenance: DaeProvenance,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
struct DomainEntry {
    parent: Option<u32>,
    domain: StructuredIndexDomain,
    #[serde(skip_serializing)]
    extents: Box<[u32]>,
    #[serde(skip_serializing)]
    scalar_count: u32,
    provenance: DaeProvenance,
}

#[derive(Debug, Default)]
pub(crate) struct Storage {
    pub(crate) model_conditionals: Vec<model_conditionals::ModelConditionalEntry>,
    pub(crate) model_arms: Vec<model_conditionals::ModelArmEntry>,
    pub(crate) active_model_arm: Option<u32>,
    pub(crate) active_model_ancestors: rustc_hash::FxHashSet<u32>,
    pub(crate) closing_model_conditional: Option<u32>,
    pub(crate) owned_quotient_surface: Option<DaeProvenance>,
    pub(crate) active_function_boundary: bool,
    pub(crate) predefined_string_declaration: Option<rumoca_core::DefId>,
    pub(crate) value_types: Vec<ValueType>,
    flat_type_ids: Vec<Option<TypeId>>,
    value_type_provenance: Vec<DaeProvenance>,
    flat_type_lookup: rustc_hash::FxHashMap<TypeId, u32>,
    structural_type_lookup: rustc_hash::FxHashMap<ValueType, u32>,
    pub(crate) variables: Vec<VariableEntry>,
    /// Arena index of each reserved variable by name, so the duplicate-name
    /// check of a reservation is one lookup; internal only, never iterated.
    variable_by_name: rustc_hash::FxHashMap<VarName, u32>,
    pub(crate) functions: Vec<FunctionEntry>,
    pub(crate) function_folds: Vec<FunctionFoldEntry>,
    domains: Vec<DomainEntry>,
    pub(crate) expressions: ExpressionArenaStorage,
    pub(crate) continuous_equations: Vec<ResidualEquationEntry>,
    pub(crate) initialization_equations: Vec<ResidualEquationEntry>,
    pub(crate) initial_discrete_values: Vec<InitialDiscreteValueEntry>,
    pub(crate) initial_discrete_value_by_variable: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) initial_parameter_values: Vec<InitialParameterValueEntry>,
    pub(crate) initial_parameter_value_by_variable: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) discrete_real_equations: Vec<DiscreteRealEquationEntry>,
    pub(crate) discrete_value_owners: Vec<DiscreteValueOwnerEntry>,
    pub(crate) discrete_value_targets: Vec<crate::discrete_values::DiscreteValueTargetEntry>,
    pub(crate) discrete_value_branches: Vec<DiscreteValueBranchEntry>,
    pub(crate) discrete_value_branch_values: Vec<u32>,
    pub(crate) discrete_value_branch_value_provenance: Vec<DaeProvenance>,
    pub(crate) model_event_transactions:
        Vec<crate::model_event_transactions::ModelEventTransactionEntry>,
    pub(crate) model_event_transaction_by_variable: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) continuous_families: Vec<StructuredFamilyEntry>,
    pub(crate) initialization_families: Vec<StructuredFamilyEntry>,
    pub(crate) continuous_equation_owners: Vec<EquationOwnerEntry>,
    pub(crate) initialization_equation_owners: Vec<EquationOwnerEntry>,
    pub(crate) equation_family_bodies: Vec<u32>,
    pub(crate) relations: Vec<RelationEntry>,
    pub(crate) conditions: Vec<ConditionEntry>,
    pub(crate) roots: Vec<RootEntry>,
    pub(crate) runtime_quotient_owners: Vec<runtime_quotients::RuntimeQuotientOwnerEntry>,
    pub(crate) runtime_quotient_owner_by_expression: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) pending_quotient_replays: Vec<Option<DaeProvenance>>,
    pub(crate) structured_roots: Vec<StructuredRootEntry>,
    pub(crate) time_events: Vec<TimeEventEntry>,
    pub(crate) event_actions: Vec<EventActionEntry>,
    pub(crate) clocks: Vec<ClockEntry>,
    pub(crate) clock_ownerships: Vec<ClockOwnershipEntry>,
    pub(crate) clock_ownership_by_variable: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) previous_values: Vec<PreviousEntry>,
    pub(crate) previous_by_variable: rustc_hash::FxHashMap<u32, u32>,
    pub(crate) terminals: Vec<TerminalEntry>,
    pub(crate) delays: Vec<DelayEntry>,
    pub(crate) function_read_sets: FunctionReadSets,
    unfilled_variables: usize,
    unfilled_functions: usize,
    unfilled_function_folds: usize,
    pub(crate) unfilled_conditions: usize,
    pub(crate) required_discrete_value_count: usize,
    pub(crate) first_required_discrete_value: Option<(u32, DaeProvenance)>,
    pub(crate) discrete_value_topology_complete: bool,
}

#[derive(Debug, PartialEq)]
struct FrozenStorage {
    model_conditionals: Box<[model_conditionals::ClosedModelConditional]>,
    model_arms: Box<[model_conditionals::ModelArmEntry]>,
    predefined_string_declaration: Option<rumoca_core::DefId>,
    value_types: Box<[ValueType]>,
    flat_type_ids: Box<[Option<TypeId>]>,
    value_type_provenance: Box<[DaeProvenance]>,
    /// Packed scalar width of every value type, derived once at freeze.
    packed_value_counts: Box<[Option<usize>]>,
    /// Per record type, the running sum of its field packed widths (one entry
    /// past the last field), derived once at freeze; `None` for a non-record or
    /// a record whose layout does not fit.
    record_field_prefixes: Box<[Option<Box<[usize]>>]>,
    variables: Box<[VariableEntry]>,
    functions: Box<[FunctionEntry]>,
    function_folds: Box<[FunctionFoldEntry]>,
    domains: Box<[DomainEntry]>,
    expressions: FrozenExpressionArenaStorage,
    continuous_equations: Box<[ResidualEquationEntry]>,
    initialization_equations: Box<[ResidualEquationEntry]>,
    initial_discrete_values: Box<[InitialDiscreteValueEntry]>,
    initial_parameter_values: Box<[InitialParameterValueEntry]>,
    discrete_real_equations: Box<[DiscreteRealEquationEntry]>,
    discrete_value_owners: Box<[DiscreteValueOwnerEntry]>,
    discrete_value_targets: Box<[crate::discrete_values::DiscreteValueTargetEntry]>,
    discrete_value_branches: Box<[DiscreteValueBranchEntry]>,
    discrete_value_branch_values: Box<[u32]>,
    discrete_value_branch_value_provenance: Box<[DaeProvenance]>,
    model_event_transactions: Box<[crate::model_event_transactions::ModelEventTransactionEntry]>,
    continuous_families: Box<[StructuredFamilyEntry]>,
    initialization_families: Box<[StructuredFamilyEntry]>,
    continuous_equation_owners: Box<[EquationOwnerEntry]>,
    initialization_equation_owners: Box<[EquationOwnerEntry]>,
    equation_family_bodies: Box<[u32]>,
    relations: Box<[RelationEntry]>,
    conditions: Box<[ConditionEntry]>,
    roots: Box<[RootEntry]>,
    runtime_quotient_owners: Box<[runtime_quotients::RuntimeQuotientOwnerEntry]>,
    structured_roots: Box<[StructuredRootEntry]>,
    time_events: Box<[TimeEventEntry]>,
    event_actions: Box<[EventActionEntry]>,
    clocks: Box<[ClockEntry]>,
    clock_ownerships: Box<[ClockOwnershipEntry]>,
    previous_values: Box<[PreviousEntry]>,
    terminals: Box<[TerminalEntry]>,
    delays: Box<[DelayEntry]>,
}

/// Immutable, valid-by-construction current-schema DAE.
///
/// ```compile_fail
/// fn clear_partial(root: rumoca_ir_dae::Dae) {
///     let _ = root.with_partial_root(None);
/// }
/// ```
/// ```compile_fail
/// fn replace_tables(root: rumoca_ir_dae::Dae) {
///     let _ = root.with_external_tables(Vec::new());
/// }
/// ```
#[derive(Debug, Serialize)]
pub struct Dae {
    schema_version: u16,
    source_map: SourceMap,
    storage: FrozenStorage,
    /// DAE-owned derived metric: discrete coordinate scalars referenced by the
    /// finalized checked expression graph.
    #[serde(skip)]
    active_discrete_scalar_count: usize,
    /// Loaded native table descriptors (MLS §12.9.7 ExternalObject handles) that
    /// the constructor fold produced, keyed by the opaque integer id each handle
    /// parameter binds to. The solver interpolates these with its native table
    /// operators instead of calling foreign C code.
    external_tables: Vec<ExternalTableData>,
    /// Set when the root class is declared `partial` (MLS §4.6). The class
    /// compiles and is classified, but it is not a simulation model, so Solve
    /// lowering refuses it (`EL008`).
    root_kind: DaeRootKind,
}

impl Dae {
    /// Construct a DAE through a fresh, generative ownership brand.
    ///
    /// The higher-ranked closure prevents any arena ID from escaping. Semantic
    /// owner closures borrow this one aggregate sequentially.
    pub fn construct<F>(source_map: SourceMap, build: F) -> Result<Self, DaeConstructionError>
    where
        F: for<'dae> FnOnce(&mut DaeConstruction<'dae>) -> Result<(), DaeConstructionError>,
    {
        Self::construct_with_metadata(
            source_map,
            DaeRootKind::Complete { span: None },
            Vec::new(),
            build,
        )
    }

    /// Build the metadata and aggregate together; successful roots never expose
    /// metadata replacement. The declaration kind is an explicit source-owner
    /// input, not inferred from variable names or numerical balance.
    pub fn construct_with_metadata<F>(
        source_map: SourceMap,
        root_kind: DaeRootKind,
        external_tables: Vec<ExternalTableData>,
        build: F,
    ) -> Result<Self, DaeConstructionError>
    where
        F: for<'dae> FnOnce(&mut DaeConstruction<'dae>) -> Result<(), DaeConstructionError>,
    {
        root_metadata::check(&source_map, root_kind, &external_tables)?;
        let mut storage = Storage::default();
        {
            let mut construction = DaeConstruction {
                source_map: &source_map,
                storage: &mut storage,
                marker: PhantomData,
            };
            build(&mut construction)?;
        }
        let model_conditionals = storage.finish_construction()?;
        let storage = storage.freeze(model_conditionals);
        let active_discrete_scalar_count = active_discrete_scalar_count(&storage);
        Ok(Self {
            schema_version: DAE_SCHEMA_VERSION,
            source_map,
            storage,
            active_discrete_scalar_count,
            external_tables,
            root_kind,
        })
    }

    /// The declaration kind issued with this checked root.
    pub fn root_kind(&self) -> DaeRootKind {
        self.root_kind
    }

    /// The root class, when it is declared `partial` and so is not a simulation model.
    pub fn partial_root(&self) -> Option<PartialRoot> {
        match self.root_kind {
            DaeRootKind::Partial(root) => Some(root),
            DaeRootKind::Complete { .. } => None,
        }
    }

    /// The loaded native table descriptors carried by this DAE.
    pub fn external_tables(&self) -> &[ExternalTableData] {
        &self.external_tables
    }

    pub const fn schema_version(&self) -> u16 {
        self.schema_version
    }

    pub fn source_map(&self) -> &SourceMap {
        &self.source_map
    }

    /// Number of scalar discrete coordinates used by the finalized DAE graph.
    pub const fn active_discrete_scalar_count(&self) -> usize {
        self.active_discrete_scalar_count
    }

    pub fn source_text(&self, provenance: DaeProvenance) -> Option<&str> {
        source_text(&self.source_map, provenance)
    }

    /// Inspect the finalized DAE through a fresh brand.
    pub fn inspect<R>(&self, inspect: impl for<'dae> FnOnce(DaeView<'dae>) -> R) -> R {
        inspect(DaeView {
            dae: self,
            marker: PhantomData,
        })
    }
}

fn active_discrete_scalar_count(storage: &FrozenStorage) -> usize {
    let active = storage
        .expressions
        .nodes
        .iter()
        .filter_map(|node| match node {
            ExprNode::Coordinate(
                Coordinate::Parameter(variable)
                | Coordinate::Input(variable)
                | Coordinate::State(variable)
                | Coordinate::Derivative(variable)
                | Coordinate::Algebraic(variable)
                | Coordinate::DiscreteReal(variable)
                | Coordinate::DiscreteValue(variable)
                | Coordinate::PreDiscreteReal(variable)
                | Coordinate::PreDiscreteValue(variable)
                | Coordinate::PreState(variable)
                | Coordinate::PreAlgebraic(variable),
            ) => Some(*variable),
            _ => None,
        })
        .collect::<rustc_hash::FxHashSet<_>>();
    active
        .into_iter()
        .filter_map(|variable| storage.variables.get(variable as usize))
        .filter(|variable| {
            matches!(
                variable.role,
                VariableRole::DiscreteReal | VariableRole::DiscreteValue
            )
        })
        .map(|variable| {
            storage.value_types[variable.value_type as usize]
                .scalar_count()
                .expect("final DAE value type has a checked scalar capacity")
        })
        .sum()
}

/// The single mutable aggregate lent to semantic owner closures.
pub struct DaeConstruction<'dae> {
    source_map: &'dae SourceMap,
    storage: &'dae mut Storage,
    marker: PhantomData<&'dae mut &'dae ()>,
}

/// Complete function header supplied to one scoped construction operation.
pub struct FunctionSignature<'dae> {
    name: VarName,
    parameters: Vec<ValueTypeId<'dae>>,
    results: Vec<ValueTypeId<'dae>>,
    declaration: DaeProvenance,
    inline: InlineAnnotation,
    absent_parameters: Vec<u32>,
}

impl<'dae> FunctionSignature<'dae> {
    pub fn new(
        name: VarName,
        parameters: impl IntoIterator<Item = ValueTypeId<'dae>>,
        results: impl IntoIterator<Item = ValueTypeId<'dae>>,
        declaration: DaeProvenance,
    ) -> Self {
        Self {
            name,
            parameters: parameters.into_iter().collect(),
            results: results.into_iter().collect(),
            declaration,
            inline: InlineAnnotation::Unstated,
            absent_parameters: Vec::new(),
        }
    }

    /// Declare the parameters a call may pass without a value: a field of a
    /// record result the executed path never wrote, handed on whole (MLS
    /// §12.4.4, checked where the callee reads it). Ordinals index the
    /// parameter list and must be strictly increasing.
    #[must_use]
    pub fn with_absent_parameters(mut self, ordinals: impl IntoIterator<Item = u32>) -> Self {
        self.absent_parameters = ordinals.into_iter().collect();
        self
    }

    /// Carry the declaration's MLS §18.3 `Inline`/`LateInline` request.
    ///
    /// Absent, the function reads as [`InlineAnnotation::Unstated`], which is
    /// the answer for a declaration that wrote no such annotation and the
    /// conservative answer for a construction that does not model one.
    #[must_use]
    pub fn with_inline(mut self, inline: InlineAnnotation) -> Self {
        self.inline = inline;
        self
    }
}

macro_rules! construction_owner_scopes {
    ($($method:ident => $owner:ident),+ $(,)?) => {
        $(pub fn $method<R>(
            &mut self,
            build: impl FnOnce(&mut $owner<'_, 'dae>) -> Result<R, DaeConstructionError>,
        ) -> Result<R, DaeConstructionError> {
            build(&mut $owner {
                source_map: self.source_map,
                storage: self.storage,
                marker: PhantomData,
            })
        })+
    };
}

impl<'dae> DaeConstruction<'dae> {
    construction_owner_scopes! {
        types => ValueTypes,
        variables => Variables,
        functions => Functions,
        domains => Domains,
        expressions => Expressions,
        continuous => ContinuousEquations,
        initialization => InitializationEquations,
        discrete => DiscreteEquations,
        model_events => ModelEventTransactions,
        conditions => Conditions,
        events => Events,
        clocks => Clocks,
        temporal => Temporal,
    }

    /// Size the fresh construction arenas for a replay of an existing DAE.
    /// Only lengths cross the boundary. Every entry still needs a fresh owner.
    pub fn reserve_replay_capacity(&mut self, source: &Dae) {
        let previous = &source.storage;
        self.storage
            .expressions
            .reserve_replay(&previous.expressions);
        self.storage.variables.reserve(previous.variables.len());
        self.storage
            .variable_by_name
            .reserve(previous.variables.len());
        self.storage
            .continuous_equations
            .reserve(previous.continuous_equations.len());
        self.storage
            .continuous_equation_owners
            .reserve(previous.continuous_equation_owners.len());
    }

    /// Register the Resolve-proven predefined `String` declaration before any
    /// conversion expression is constructed.
    pub fn register_predefined_string(
        &mut self,
        declaration: rumoca_core::DefId,
    ) -> Result<(), DaeConstructionError> {
        match self.storage.predefined_string_declaration {
            Some(expected) if expected != declaration => Err(
                DaeConstructionError::ConflictingPredefinedStringRegistration {
                    expected,
                    found: declaration,
                },
            ),
            Some(_) => Ok(()),
            None => {
                self.storage.predefined_string_declaration = Some(declaration);
                Ok(())
            }
        }
    }

    /// Construct one acyclic function after all of its callees.
    pub fn function<R>(
        &mut self,
        signature: FunctionSignature<'dae>,
        build: impl for<'function> FnOnce(
            &mut DaeConstruction<'dae>,
            FunctionReservation<'function, 'dae>,
        ) -> Result<R, DaeConstructionError>,
    ) -> Result<(FunctionId<'dae>, R), DaeConstructionError> {
        let declaration = signature.declaration;
        let function = self.functions(|functions| functions.insert_header(signature))?;
        let result = self.without_model_arm(|construction| {
            build(
                construction,
                FunctionReservation::new(function, FunctionConstruction::Acyclic),
            )
        })?;
        let construction_end = checked_u32(
            self.storage.expressions.nodes.len(),
            "function construction boundary",
            declaration,
        )?;
        self.storage.functions[function.index() as usize].construction_end = construction_end;
        expect_complete_function(self.storage, function, declaration)?;
        Ok((function, result))
    }

    /// Construct one proven recursive SCC through a single lexical capability.
    pub fn recursive_functions<R>(
        &mut self,
        first: FunctionSignature<'dae>,
        additional: impl IntoIterator<Item = FunctionSignature<'dae>>,
        build: impl for<'group> FnOnce(
            &mut DaeConstruction<'dae>,
            Vec<FunctionReservation<'group, 'dae>>,
        ) -> Result<R, DaeConstructionError>,
    ) -> Result<(Vec<FunctionId<'dae>>, R), DaeConstructionError> {
        let owner = first.declaration;
        let signatures = std::iter::once(first).chain(additional).collect::<Vec<_>>();
        let start = checked_u32(self.storage.functions.len(), "function arena", owner)?;
        let end = start
            .checked_add(u32::try_from(signatures.len()).map_err(|_| {
                DaeConstructionError::CapacityExceeded {
                    arena: "function arena",
                    attempted_index: self.storage.functions.len() + signatures.len(),
                    span: owner.span(),
                }
            })?)
            .ok_or(DaeConstructionError::CapacityExceeded {
                arena: "function arena",
                attempted_index: self.storage.functions.len() + signatures.len(),
                span: owner.span(),
            })?;
        let construction = FunctionConstruction::Recursive { start, end };
        let mut functions = Vec::with_capacity(signatures.len());
        for signature in signatures {
            let function = self.functions(|owner| owner.insert_header(signature))?;
            functions.push(function);
        }
        let reservations = functions
            .iter()
            .copied()
            .map(|function| FunctionReservation::new(function, construction))
            .collect();
        let result = self.without_model_arm(|construction| build(construction, reservations))?;
        let construction_end = checked_u32(
            self.storage.expressions.nodes.len(),
            "function construction boundary",
            owner,
        )?;
        for &function in &functions {
            self.storage.functions[function.index() as usize].construction_end = construction_end;
            expect_complete_function(self.storage, function, owner)?;
        }
        validate_recursive_function_group(self.storage, &functions, owner)?;
        Ok((functions, result))
    }

    pub fn b1c(
        &mut self,
        plan: impl IntoIterator<Item = DiscreteValueId<'dae>>,
        build: impl FnOnce(&mut DiscreteValueTopology<'_, 'dae>) -> Result<(), DaeConstructionError>,
    ) -> Result<(), DaeConstructionError> {
        build_discrete_value_topology(
            self.source_map,
            self.storage,
            plan.into_iter().map(Into::into),
            build,
        )
    }

    pub fn b1c_selected(
        &mut self,
        plan: impl IntoIterator<Item = crate::DiscreteValueTarget<'dae>>,
        build: impl FnOnce(&mut DiscreteValueTopology<'_, 'dae>) -> Result<(), DaeConstructionError>,
    ) -> Result<(), DaeConstructionError> {
        build_discrete_value_topology(self.source_map, self.storage, plan, build)
    }

    pub fn discrete_value_element(
        &mut self,
        variable: DiscreteValueId<'dae>,
        indices: &[i64],
        provenance: DaeProvenance,
    ) -> Result<crate::DiscreteValueTarget<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        crate::discrete_values::select_element(self.storage, variable, indices, provenance)
    }
}

pub struct Functions<'storage, 'dae> {
    source_map: &'storage SourceMap,
    storage: &'storage mut Storage,
    marker: PhantomData<&'dae mut &'dae ()>,
}

#[derive(Clone, Copy)]
enum FunctionConstruction {
    Acyclic,
    Recursive { start: u32, end: u32 },
}

/// Linear lexical authority to define one function.
pub struct FunctionReservation<'function, 'dae> {
    function: FunctionId<'dae>,
    construction: FunctionConstruction,
    marker: PhantomData<&'function mut &'function ()>,
}

impl<'function, 'dae> FunctionReservation<'function, 'dae> {
    const fn new(function: FunctionId<'dae>, construction: FunctionConstruction) -> Self {
        Self {
            function,
            construction,
            marker: PhantomData,
        }
    }

    pub const fn function(&self) -> FunctionId<'dae> {
        self.function
    }
}

/// Non-owning linear capability for one aggregate-owned function body.
pub struct FunctionBody<'dae> {
    function: FunctionId<'dae>,
    construction: FunctionConstruction,
    domain: Option<DomainId<'dae>>,
    scope: Option<u32>,
}

impl<'dae> FunctionBody<'dae> {
    /// Check reads in a comprehension element against its own binder domain,
    /// retaining the enclosing SSA definitions and function identity.
    pub fn with_comprehension_domain<T>(
        &self,
        domain: DomainId<'dae>,
        lower: impl FnOnce(&Self) -> T,
    ) -> T {
        lower(&Self {
            domain: Some(domain),
            ..*self
        })
    }
}

/// Non-owning linear capability for one compact function-loop transition.
pub struct FunctionLoop<'dae> {
    fold: FunctionFoldId<'dae>,
    /// The compact domain this transition iterates.
    ///
    /// A function body carries an optional domain because a body outside every
    /// loop has none. A loop capability is minted from the domain it was begun
    /// with, so it keeps that domain itself rather than reading the body's
    /// option back and asserting that a loop always has one.
    domain: DomainId<'dae>,
    body: FunctionBody<'dae>,
    parents: Vec<EnclosingFunctionLoop<'dae>>,
    states: Vec<FunctionLoopParent<'dae>>,
}

/// A lexically enclosing transition, kept with the domain it iterates.
///
/// Finishing a nested loop returns the capability to its enclosing fold, and
/// the enclosing fold's domain has to return with it. Storing the pair is what
/// keeps [`FunctionLoop::domain`] answering for the active transition without
/// reading the body's option back.
#[derive(Clone, Copy)]
struct EnclosingFunctionLoop<'dae> {
    fold: FunctionFoldId<'dae>,
    domain: DomainId<'dae>,
}

impl FunctionLoop<'_> {
    /// Whether finishing the active fold returns to another lexical fold.
    ///
    /// Wire replay consumes this construction-owned fact instead of inferring
    /// nesting from expression order or statement shape.
    pub(crate) fn has_enclosing_loop(&self) -> bool {
        !self.parents.is_empty()
    }
}

impl<'dae> Functions<'_, 'dae> {
    pub fn value_type(
        &self,
        value: FunctionValueId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<ValueTypeId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        self.storage.function_value_facts(value, provenance)
    }

    fn insert_header(
        &mut self,
        signature: FunctionSignature<'dae>,
    ) -> Result<FunctionId<'dae>, DaeConstructionError> {
        let FunctionSignature {
            name,
            parameters,
            results,
            declaration,
            inline,
            absent_parameters,
        } = signature;
        check_provenance(self.source_map, declaration)?;
        let parameters = parameters
            .into_iter()
            .map(ValueTypeId::index)
            .collect::<Vec<_>>();
        let results = results
            .into_iter()
            .map(ValueTypeId::index)
            .collect::<Vec<_>>();
        for &ty in parameters.iter().chain(&results) {
            self.storage.value_type_at(ty, declaration)?;
        }
        if !absent_parameters.is_sorted_by(|lhs, rhs| lhs < rhs)
            || absent_parameters
                .last()
                .is_some_and(|&last| last as usize >= parameters.len())
        {
            return Err(invalid_arity(
                parameters.len(),
                absent_parameters.len(),
                declaration,
            ));
        }
        let raw = checked_u32(self.storage.functions.len(), "function arena", declaration)?;
        let construction_start = checked_u32(
            self.storage.expressions.nodes.len(),
            "function construction boundary",
            declaration,
        )?;
        self.storage.functions.push(FunctionEntry {
            construction_start,
            construction_end: construction_start,
            name,
            parameters,
            results,
            parameter_values: Vec::new(),
            values: Vec::new(),
            output_values: Vec::new(),
            definitions: Vec::new(),
            definition_scopes: Vec::new(),
            scopes: Vec::new(),
            branches: Vec::new(),
            conditionals: Vec::new(),
            unfilled_branches: 0,
            folds: Vec::new(),
            declaration,
            inline,
            absent_parameters,
            carried_definitions: Vec::new(),
            definition: None,
            derivatives: Vec::new(),
            build: None,
        });
        self.storage.unfilled_functions += 1;
        Ok(FunctionId::from_raw(raw))
    }

    pub fn parameter(
        &mut self,
        reservation: &FunctionReservation<'_, 'dae>,
        name: VarName,
        ordinal: usize,
        provenance: DaeProvenance,
    ) -> Result<FunctionParameterId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let entry = self
            .storage
            .functions
            .get_mut(reservation.function.index() as usize)
            .ok_or_else(|| unknown("function", reservation.function.index(), provenance))?;
        if ordinal != entry.parameter_values.len() || ordinal >= entry.parameters.len() {
            return Err(invalid_arity(
                entry.parameter_values.len(),
                ordinal,
                provenance,
            ));
        }
        ensure_unique_function_name(entry, &name, provenance)?;
        let ordinal = checked_u32(ordinal, "function parameter", provenance)?;
        entry.parameter_values.push(FunctionParameterEntry {
            name,
            value_type: entry.parameters[ordinal as usize],
            declaration: provenance,
        });
        Ok(FunctionParameterId::from_raw(
            reservation.function.index(),
            ordinal,
        ))
    }

    pub fn output(
        &mut self,
        reservation: &FunctionReservation<'_, 'dae>,
        name: VarName,
        ordinal: usize,
        provenance: DaeProvenance,
    ) -> Result<FunctionValueId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let entry = self
            .storage
            .functions
            .get_mut(reservation.function.index() as usize)
            .ok_or_else(|| unknown("function", reservation.function.index(), provenance))?;
        if entry.parameter_values.len() != entry.parameters.len() {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function parameter declaration",
                index: checked_u32(
                    entry.parameter_values.len(),
                    "function parameter ordinal",
                    provenance,
                )?,
                span: provenance.span(),
            });
        }
        if ordinal != entry.output_values.len() || ordinal >= entry.results.len() {
            return Err(invalid_arity(
                entry.output_values.len(),
                ordinal,
                provenance,
            ));
        }
        ensure_unique_function_name(entry, &name, provenance)?;
        let value = checked_u32(entry.values.len(), "function value arena", provenance)?;
        entry.values.push(FunctionValueEntry {
            name,
            value_type: entry.results[ordinal],
            role: FunctionValueRole::Output,
            declaration: provenance,
        });
        entry.output_values.push(value);
        Ok(FunctionValueId::from_raw(
            reservation.function.index(),
            value,
        ))
    }

    pub fn local(
        &mut self,
        reservation: &FunctionReservation<'_, 'dae>,
        name: VarName,
        value_type: ValueTypeId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<FunctionValueId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        self.storage.value_type_at(value_type.index(), provenance)?;
        let entry = self
            .storage
            .functions
            .get_mut(reservation.function.index() as usize)
            .ok_or_else(|| unknown("function", reservation.function.index(), provenance))?;
        if entry.output_values.len() != entry.results.len() {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function output declaration",
                index: checked_u32(
                    entry.output_values.len(),
                    "function output ordinal",
                    provenance,
                )?,
                span: provenance.span(),
            });
        }
        ensure_unique_function_name(entry, &name, provenance)?;
        let value = checked_u32(entry.values.len(), "function value arena", provenance)?;
        entry.values.push(FunctionValueEntry {
            name,
            value_type: value_type.index(),
            role: FunctionValueRole::Local,
            declaration: provenance,
        });
        Ok(FunctionValueId::from_raw(
            reservation.function.index(),
            value,
        ))
    }

    pub fn begin(
        &mut self,
        reservation: FunctionReservation<'_, 'dae>,
        provenance: DaeProvenance,
    ) -> Result<FunctionBody<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let entry = self
            .storage
            .functions
            .get_mut(reservation.function.index() as usize)
            .ok_or_else(|| unknown("function", reservation.function.index(), provenance))?;
        if entry.parameter_values.len() != entry.parameters.len() {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function parameter declaration",
                index: checked_u32(
                    entry.parameter_values.len(),
                    "function parameter ordinal",
                    provenance,
                )?,
                span: provenance.span(),
            });
        }
        if entry.output_values.len() != entry.results.len() {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function output declaration",
                index: checked_u32(
                    entry.output_values.len(),
                    "function output ordinal",
                    provenance,
                )?,
                span: provenance.span(),
            });
        }
        entry.build = Some(FunctionBuildState {
            current_values: vec![FunctionValueState::Unassigned; entry.values.len()],
            statements: Vec::new(),
            carried_targets: rustc_hash::FxHashSet::default(),
            iteration_local_targets: rustc_hash::FxHashSet::default(),
            active_fold: None,
            active_scope: None,
        });
        Ok(FunctionBody {
            function: reservation.function,
            construction: reservation.construction,
            domain: None,
            scope: None,
        })
    }

    pub fn read(
        &mut self,
        body: &FunctionBody<'dae>,
        value: FunctionValueId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let definition = self.current_definition_id(body, value, provenance)?;
        crate::expression::insert_function_value_use(
            self.source_map,
            self.storage,
            value,
            definition,
            body.domain,
            provenance,
        )
    }

    /// Return the current checked denotation of a function value.
    ///
    /// The body capability proves the function and lexical-domain owner. This
    /// query lets aggregate-preserving transforms correlate constructor-created
    /// loop parameters and outputs without exposing mutable function storage.
    pub fn current_definition(
        &self,
        body: &FunctionBody<'dae>,
        value: FunctionValueId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let definition = self.current_definition_id(body, value, provenance)?;
        let rhs = function_definition_rhs(self.storage, value, definition, provenance)?;
        expect_function_body_expression(self.storage, body, rhs, provenance)?;
        Ok(rhs)
    }

    pub fn current_definition_id(
        &self,
        body: &FunctionBody<'dae>,
        value: FunctionValueId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<FunctionDefinitionId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        check_function_value_owner(body.function, value, provenance)?;
        function_value_entry(self.storage, value, provenance)?;
        let definition = function_build_state(self.storage, body)
            .current_values
            .get(value.ordinal() as usize)
            .copied()
            .and_then(FunctionValueState::definition)
            .ok_or(DaeConstructionError::IncompleteDefinition {
                kind: "function value",
                index: value.ordinal(),
                span: provenance.span(),
            })?;
        let definition = FunctionDefinitionId::from_raw(body.function.index(), definition);
        function_definition_rhs(self.storage, value, definition, provenance)?;
        Ok(definition)
    }

    pub fn assign(
        &mut self,
        body: &mut FunctionBody<'dae>,
        target: FunctionValueId<'dae>,
        value: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        check_function_value_owner(body.function, target, provenance)?;
        self.assign_after_owner_checks(body, target, value, provenance)
    }

    /// Commit several function-value assignments atomically against the shared
    /// definition state that precedes them.
    ///
    /// A conditional lowers each target to `if … then <branch> else <fallback>`,
    /// and a target's value may read a sibling target's pre-conditional
    /// definition — mutual back-substitution reads `X[i] := value` while
    /// `value := value - L·X[k]`. Advancing one target's definition before the
    /// others are proven would make those reads stale, and no commit order avoids
    /// it when the reads are mutual. Validating every value against the state
    /// before any definition advances is the order-independent commit: each read
    /// fact still names a current definition, and the definitions advance together
    /// once all are proven.
    pub fn assign_all(
        &mut self,
        body: &mut FunctionBody<'dae>,
        assignments: &[(FunctionValueId<'dae>, ExprId<'dae>)],
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        for (target, value) in assignments {
            check_function_value_owner(body.function, *target, provenance)?;
            check_function_assignment_target(self.storage, body, *target, provenance)?;
            let entry = function_value_entry(self.storage, *target, provenance)?;
            expect_function_body_expression(self.storage, body, *value, provenance)?;
            validate_function_value_reads(self.storage, body, *value, provenance)?;
            let found = self
                .storage
                .expressions
                .value_types
                .get(value.index() as usize)
                .copied()
                .ok_or_else(|| unknown("expression", value.index(), provenance))?;
            self.storage
                .expect_value_type_compatible(entry.value_type, found, provenance)?;
        }
        let mut definitions = Vec::with_capacity(assignments.len());
        for (target, value) in assignments {
            let definition = insert_function_definition(self.storage, *target, *value, provenance)?;
            let build = function_build_state_mut(self.storage, body);
            build.current_values[target.ordinal() as usize] =
                FunctionValueState::Assigned(definition.ordinal());
            definitions.push(definition.ordinal());
        }
        if !definitions.is_empty() {
            function_build_state_mut(self.storage, body)
                .statements
                .push(FunctionStatementWire::AssignmentGroup { definitions });
        }
        Ok(())
    }

    /// Append one default-level MLS §8.3.7 assertion to a Modelica function.
    pub fn assertion(
        &mut self,
        body: &mut FunctionBody<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.assertion_with_level(body, condition, message, AssertionLevel::Error, provenance)
    }

    /// Append one MLS §8.3.7 assertion at its level to a Modelica function.
    ///
    /// The linear body capability binds the action to its exact current region,
    /// including the active compact loop domain when constructed inside a loop.
    /// Both expressions must belong to the exact current function-value state;
    /// the constructor stores no untyped call or rendered-name surrogate.
    pub fn assertion_with_level(
        &mut self,
        body: &mut FunctionBody<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        level: AssertionLevel,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.append_assertion(body, condition, message, level, provenance)
    }

    /// Append one default-level MLS §8.3.7 assertion to every iteration of a
    /// checked compact function loop.
    pub fn assertion_loop(
        &mut self,
        loop_body: &mut FunctionLoop<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.assertion_loop_with_level(
            loop_body,
            condition,
            message,
            AssertionLevel::Error,
            provenance,
        )
    }

    /// Append one MLS §8.3.7 assertion at its level to every iteration of a
    /// checked compact function loop.
    pub fn assertion_loop_with_level(
        &mut self,
        loop_body: &mut FunctionLoop<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        level: AssertionLevel,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        if loop_body.body.domain.is_none() {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function loop domain",
                index: loop_body.fold.ordinal(),
                span: provenance.span(),
            });
        }
        self.append_assertion(&mut loop_body.body, condition, message, level, provenance)
    }

    /// Append a call with no declared results in the active region.
    /// Its argument reads belong to this exact point in statement order.
    pub fn procedure(
        &mut self,
        body: &FunctionBody<'dae>,
        function: FunctionId<'dae>,
        arguments: &[ExprId<'dae>],
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        // Calls through an unfinished recursive group cannot order effects.
        let first_open = match body.construction {
            FunctionConstruction::Acyclic => body.function.index(),
            FunctionConstruction::Recursive { start, .. } => start,
        };
        if function.index() >= first_open {
            return Err(DaeConstructionError::InvalidFunctionDependency {
                function: body.function.index(),
                target: function.index(),
                span: provenance.span(),
            });
        }
        self.storage
            .expect_procedure(function, arguments, provenance)?;
        for &argument in arguments {
            expect_function_body_expression(self.storage, body, argument, provenance)?;
            validate_function_value_reads(self.storage, body, argument, provenance)?;
            if crate::expression::carries_assigned_state(self.storage, argument.index()) {
                return Err(DaeConstructionError::InvalidAssignedStatePass {
                    span: provenance.span(),
                });
            }
        }
        function_build_state_mut(self.storage, body)
            .statements
            .push(FunctionStatementWire::Procedure {
                function: function.index(),
                arguments: arguments.iter().copied().map(ExprId::index).collect(),
                provenance,
            });
        Ok(())
    }

    fn append_assertion(
        &mut self,
        body: &mut FunctionBody<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        level: AssertionLevel,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        expect_function_body_expression(self.storage, body, condition, provenance)?;
        expect_function_body_expression(self.storage, body, message, provenance)?;
        validate_function_value_reads(self.storage, body, condition, provenance)?;
        validate_function_value_reads(self.storage, body, message, provenance)?;
        let condition_type = self.storage.expr_type(condition, provenance)?;
        if !condition_type.is_scalar() {
            return Err(DaeConstructionError::ExpectedScalar {
                span: provenance.span(),
            });
        }
        if condition_type.scalar_type() != ScalarType::Boolean {
            return Err(DaeConstructionError::TypeMismatch {
                expected: ScalarType::Boolean,
                found: condition_type.scalar_type(),
                span: provenance.span(),
            });
        }
        let message_type = self.storage.expr_type(message, provenance)?;
        if !message_type.is_scalar() {
            return Err(DaeConstructionError::ExpectedScalar {
                span: provenance.span(),
            });
        }
        if message_type.scalar_type() != ScalarType::String {
            return Err(DaeConstructionError::TypeMismatch {
                expected: ScalarType::String,
                found: message_type.scalar_type(),
                span: provenance.span(),
            });
        }
        function_build_state_mut(self.storage, body)
            .statements
            .push(FunctionStatementWire::Assertion {
                condition: condition.index(),
                message: message.index(),
                level,
                provenance,
            });
        Ok(())
    }

    fn assign_after_owner_checks(
        &mut self,
        body: &mut FunctionBody<'dae>,
        target: FunctionValueId<'dae>,
        value: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_function_assignment_target(self.storage, body, target, provenance)?;
        let entry = function_value_entry(self.storage, target, provenance)?;
        expect_function_body_expression(self.storage, body, value, provenance)?;
        validate_function_value_reads(self.storage, body, value, provenance)?;
        let found = self
            .storage
            .expressions
            .value_types
            .get(value.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", value.index(), provenance))?;
        self.storage
            .expect_value_type_compatible(entry.value_type, found, provenance)?;
        let definition = insert_function_definition(self.storage, target, value, provenance)?;
        let build = function_build_state_mut(self.storage, body);
        build.current_values[target.ordinal() as usize] =
            FunctionValueState::Assigned(definition.ordinal());
        build.statements.push(FunctionStatementWire::Assignment {
            definition: definition.ordinal(),
        });
        Ok(())
    }

    pub fn define(
        &mut self,
        body: FunctionBody<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let function = body.function;
        if self.storage.functions[function.index() as usize].unfilled_branches != 0 {
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function branch attachment",
                index: function.index(),
                span: provenance.span(),
            });
        }
        validate_function_dependencies(self.storage, &body, provenance)?;
        let output_values = self.storage.functions[function.index() as usize]
            .output_values
            .clone();
        let build = function_build_state(self.storage, &body);
        // Checked assignment and loop transitions are the only writers of
        // current values; finalization only has to prove every output is set.
        let results = output_values
            .iter()
            .map(|value| {
                build.current_values[*value as usize].definition().ok_or(
                    DaeConstructionError::IncompleteDefinition {
                        kind: "function output",
                        index: *value,
                        span: provenance.span(),
                    },
                )
            })
            .collect::<Result<Vec<_>, _>>()?;
        let Some(entry) = self.storage.functions.get_mut(function.index() as usize) else {
            return Err(unknown("function", function.index(), provenance));
        };
        if entry.definition.is_some() {
            return Err(duplicate("function", function.index(), provenance));
        }
        let build = entry
            .build
            .take()
            .expect("checked function body remains aggregate-owned until definition");
        entry.definition = Some(FunctionBodyEntry::Modelica(FunctionDefinitionWire {
            statements: build.statements,
            results,
        }));
        self.storage.unfilled_functions -= 1;
        Ok(())
    }

    /// Define one reserved function through its MLS §12.9 external interface.
    ///
    /// The reservation is consumed exactly like a Modelica body definition, so
    /// a function receives one body and never both. Purity, language, symbol,
    /// ordered ABI arguments, produced outputs, and link facts are all checked
    /// here; nothing about the interface is inferred from a rendered name.
    pub fn define_external(
        &mut self,
        reservation: FunctionReservation<'_, 'dae>,
        external: ExternalFunctionBody<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let function = reservation.function;
        let entry = build_external_body(
            self.storage,
            function,
            reservation.construction,
            external,
            provenance,
        )?;
        let Some(stored) = self.storage.functions.get_mut(function.index() as usize) else {
            return Err(unknown("function", function.index(), provenance));
        };
        stored.definition = Some(FunctionBodyEntry::External(entry));
        self.storage.unfilled_functions -= 1;
        Ok(())
    }
}

/// Spread one evaluated value over `scalar_count` scalars.
///
/// A scalar attribute of a type applies to every element of an array of that
/// type (MLS §4.9, §10.1), so one value covers the whole array, including the
/// empty element set of a zero-size array (MLS §10.3.1). Any other length is
/// left for the caller's shape check.
pub fn broadcast_scalar_values<T: Clone>(values: &mut Vec<T>, scalar_count: usize) {
    if values.len() == 1 && scalar_count != 1 {
        let value = values[0].clone();
        values.clear();
        values.resize(scalar_count, value);
    }
}
