mod affine_derivative;
mod arrays;
mod builtins;
mod call_scoped_actions;
mod centered_logistic;
mod conditional_capture_source;
pub(in crate::lower) use call_scoped_actions::action_kind;
mod affine_derivative_systems;
mod conditional_emission;
mod conditions;
mod constants;
pub(in crate::lower) use affine_derivative_systems::{
    AffineDerivativeSystem, AffineDerivativeSystems, AffineDerivativeUnknown,
};
mod contiguous_ranges;
mod coordinates;
pub(in crate::lower) use coordinates::integer_is_exact_binary64;
mod current_definitions;
use current_definitions::ActiveDefinition;
mod issued_constants;
pub(in crate::lower) use current_definitions::DefinitionOwner;
mod family_calls;
mod functions;
mod integer_quotient;
mod literal_values;
mod logical_relations;
mod operators;
mod ordered_conditional;
mod quotient_activation;
mod quotient_memory;
mod region_catalog;
mod register_folding;
mod register_ledger;
pub(super) use register_ledger::MetadataBudget;
pub(in crate::lower) mod multi_output_conditional;
mod relation_initialization;
mod selected_arm;
mod selector;

use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;
use std::sync::Arc;

use super::*;
pub(super) use affine_derivative::AffineScalarDerivative;
use conditional_capture_source::FunctionConditionalCaptureSource;

/// The operands of one checked array-update expression.
///
/// `subscripts` select where in `base` the `value` is patched, so the three
/// are meaningful only together: a subscript list read against a different
/// base does not describe the same update.
#[derive(Clone, Copy)]
pub(super) struct ArrayUpdateOperands<'dae> {
    pub(super) base: dae::ExprId<'dae>,
    pub(super) value: dae::ExprId<'dae>,
    pub(super) subscripts: dae::SubscriptsView<'dae>,
}

/// One scalar of one record field, addressed by its two-level coordinate.
///
/// A record-valued aggregate stores a fixed number of scalars per record, so a
/// flat scalar index splits in two: `element` is the record the scalar belongs
/// to, and `scalar` is its offset inside that record's `field`.
#[derive(Clone, Copy)]
pub(super) struct RecordFieldScalar {
    pub(super) field: usize,
    pub(super) element: usize,
    pub(super) scalar: usize,
}

pub(super) struct ScaledDerivativeProgram<'dae> {
    pub(super) numerator: dae::ExprId<'dae>,
    pub(super) numerator_scalar: usize,
    pub(super) coefficient: dae::ExprId<'dae>,
    pub(super) coefficient_scalar: usize,
    pub(super) negate: bool,
    pub(super) span: Span,
}

#[derive(Clone)]
pub(super) struct AffineDerivativeRow<'dae> {
    pub(super) expression: dae::ExprId<'dae>,
    pub(super) scalar: usize,
    pub(super) domain_point: Option<(dae::DomainId<'dae>, Vec<i64>)>,
}
/// Parameter bindings a program must recompute instead of loading from storage.
///
/// The parameter set evaluates a binding once, before the initialization system
/// has solved anything, so a binding that reads an MLS §8.6 initialization
/// unknown only ever held a number derived from that unknown's `start` guess.
/// A row lowered with these substitutions reads the binding itself, so the value
/// it sees is the one the current iterate implies rather than the stale seed.
#[derive(Default)]
pub(super) struct ParameterBindingSubstitutions<'dae> {
    bindings: HashMap<u32, dae::ExprId<'dae>>,
}

/// One whole-input tensor load, identified by what it reads in one semantic
/// context, so every expression naming the same input slice shares it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct TensorLoadKey {
    context: u64,
    input: solve::TensorInputKind,
    input_start: usize,
    count: usize,
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum ScalarContextFrame<'dae> {
    NoEvent {
        parent: u64,
    },
    CurrentDefinitions {
        parent: u64,
    },
    EntryDefinitions {
        parent: u64,
    },
    RelationObservation {
        parent: u64,
    },
    Activation {
        parent: u64,
        condition: ActivationCondition<'dae>,
        expected: bool,
    },
    Function {
        parent: u64,
        call: dae::ExprId<'dae>,
        function: dae::FunctionId<'dae>,
        arguments: Vec<dae::ExprId<'dae>>,
    },
    Domain {
        parent: u64,
        domain: dae::DomainId<'dae>,
        values: Vec<i64>,
    },
    Parameter {
        parent: u64,
        parameter: u32,
    },
    Derivative {
        parent: u64,
        state: u32,
        definition: dae::ExprId<'dae>,
        domain_point: Option<(dae::DomainId<'dae>, Vec<i64>)>,
    },
    DerivativeSeed {
        parent: u64,
        scenario: u32,
    },
}

impl ScalarContextFrame<'_> {
    const fn parent(&self) -> u64 {
        match self {
            Self::CurrentDefinitions { parent }
            | Self::EntryDefinitions { parent }
            | Self::NoEvent { parent }
            | Self::RelationObservation { parent }
            | Self::Activation { parent, .. }
            | Self::Function { parent, .. }
            | Self::Domain { parent, .. }
            | Self::Parameter { parent, .. }
            | Self::Derivative { parent, .. }
            | Self::DerivativeSeed { parent, .. } => *parent,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum ActivationCondition<'dae> {
    Expression(dae::ExprId<'dae>),
    GuardedAssignment {
        clock: Option<dae::ClockId<'dae>>,
        /// Whether `clock` is periodic, so the activation is the guard's level
        /// rather than the rise of the trigger.
        periodic: bool,
        trigger: dae::ConditionId<'dae>,
        guard: dae::ConditionId<'dae>,
        trigger_memory: usize,
    },
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct ActivationGuard<'dae> {
    /// Definitions enclosing this condition, before its arms are entered.
    definition_depth: usize,
    condition: ActivationCondition<'dae>,
    register: Option<solve::Reg>,
    expected: bool,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct FunctionFoldCacheDependency<'dae> {
    fold: dae::FunctionFoldId<'dae>,
    values: Vec<Vec<solve::Reg>>,
    domain_point: Vec<i64>,
    domain_registers: Vec<solve::Reg>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct FunctionFoldOutputCacheKey<'dae> {
    function_context: u64,
    fold: dae::FunctionFoldId<'dae>,
    dependencies: Vec<FunctionFoldCacheDependency<'dae>>,
    /// The branch guards the emitted fold runs under: a fold lowered inside one
    /// selected arm is not available to a sibling arm.
    guards: Vec<(ActivationCondition<'dae>, bool)>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct ActiveCallAssertion<'dae> {
    call: dae::ExprId<'dae>,
    function: dae::FunctionId<'dae>,
    arguments: Vec<dae::ExprId<'dae>>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct FunctionArgumentsFrame<'dae> {
    call: dae::ExprId<'dae>,
    function: dae::FunctionId<'dae>,
    arguments: Vec<dae::ExprId<'dae>>,
    activation_base: usize,
}

#[derive(Clone, PartialEq, Eq)]
pub(in crate::lower) struct DeferredCallAssertion<'dae> {
    condition: dae::ExprId<'dae>,
    fold: Option<dae::FunctionFoldId<'dae>>,
    domain_points: Vec<(dae::DomainId<'dae>, Vec<i64>)>,
    symbolic_domain_points: Vec<(dae::DomainId<'dae>, Vec<solve::Reg>)>,
    function_arguments: Vec<FunctionArgumentsFrame<'dae>>,
    activation_path: Vec<ActivationGuard<'dae>>,
    active_clock: dae::ClockId<'dae>,
    sampled_source: bool,
    current_definitions: Option<current_definitions::DefinitionOwner<'dae>>,
    active_parameters: Vec<u32>,
    active_call_assertions: HashSet<ActiveCallAssertion<'dae>>,
}

impl<'dae> DeferredCallAssertion<'dae> {
    pub(in crate::lower) const fn active_clock(&self) -> dae::ClockId<'dae> {
        self.active_clock
    }

    pub(in crate::lower) fn same_specialization(&self, other: &Self) -> bool {
        self.condition == other.condition
            && self.fold == other.fold
            && self.domain_points == other.domain_points
            && self
                .symbolic_domain_points
                .iter()
                .map(|(domain, registers)| (*domain, registers.len()))
                .eq(other
                    .symbolic_domain_points
                    .iter()
                    .map(|(domain, registers)| (*domain, registers.len())))
            && self.function_arguments == other.function_arguments
            && self
                .activation_path
                .iter()
                .map(|guard| (guard.condition, guard.expected))
                .eq(other
                    .activation_path
                    .iter()
                    .map(|guard| (guard.condition, guard.expected)))
            && self.active_clock == other.active_clock
            && self.sampled_source == other.sampled_source
            && self.current_definitions == other.current_definitions
    }
}

struct DeferredFoldCaptures<'dae> {
    fold_values: Vec<(dae::FunctionFoldId<'dae>, Vec<Vec<solve::Reg>>)>,
    symbolic_domain_points: Vec<(dae::DomainId<'dae>, Vec<solve::Reg>)>,
    packed_expressions: HashMap<dae::ExprId<'dae>, (solve::Reg, usize)>,
    packed_capture_ranges: HashMap<(solve::Reg, usize), usize>,
    sources: Vec<solve::Reg>,
    locals: HashMap<solve::Reg, solve::Reg>,
}

struct DeferredFunctionConditionalCaptures<'dae> {
    owner_function: dae::FunctionId<'dae>,
    owner_context: u64,
    sources: Vec<FunctionConditionalCaptureSource<'dae>>,
    locals: HashMap<FunctionConditionalCaptureSource<'dae>, solve::Reg>,
    /// The first capture slot of each source and the total slot width.
    slots: HashMap<FunctionConditionalCaptureSource<'dae>, usize>,
    width: usize,
    visible: RegionVisiblePoints<'dae>,
    /// The ordered branch scope whose own definitions this region computes
    /// instead of capturing from its owner.
    local_scope: Option<dae::FunctionScopeView<'dae>>,
}

/// The enclosing-fold values an inner fold may read.
#[derive(Default)]
struct FoldScopeReads<'dae> {
    domains: HashSet<dae::DomainId<'dae>>,
    folds: HashSet<dae::FunctionFoldId<'dae>>,
}

/// Symbolic points and carried tuples as registers of one compiler.
struct VisibleScope<'dae> {
    symbolic: Vec<(dae::DomainId<'dae>, Vec<solve::Reg>)>,
    folds: Vec<(dae::FunctionFoldId<'dae>, Vec<Vec<solve::Reg>>)>,
}

/// The enclosing folds' symbolic points and carried tuples a conditional region
/// may read, as capture sources.
#[derive(Default)]
struct RegionVisiblePoints<'dae> {
    symbolic: Vec<(
        dae::DomainId<'dae>,
        Vec<FunctionConditionalCaptureSource<'dae>>,
    )>,
    folds: Vec<(
        dae::FunctionFoldId<'dae>,
        Vec<Vec<FunctionConditionalCaptureSource<'dae>>>,
    )>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct FunctionConditionalOwnerKey<'dae> {
    expression: dae::ExprId<'dae>,
    function_arguments: Vec<FunctionArgumentsFrame<'dae>>,
    activation_path: Vec<(ActivationCondition<'dae>, bool)>,
    domain_points: Vec<(dae::DomainId<'dae>, Vec<i64>)>,
    active_clock: Option<dae::ClockId<'dae>>,
    sampled_source: bool,
    project_current_definitions: bool,
    active_parameters: Vec<u32>,
}

#[derive(Clone)]
struct CachedFunctionConditionalProgram<'dae> {
    program: Arc<solve::FunctionConditionalProgram>,
    capture_sources: Vec<FunctionConditionalCaptureSource<'dae>>,
}

#[derive(Default)]
pub(super) struct FunctionConditionalOwnerRegistry<'dae> {
    owners: HashMap<FunctionConditionalOwnerKey<'dae>, CachedFunctionConditionalProgram<'dae>>,
    next_owner: u64,
}

impl FunctionConditionalOwnerRegistry<'_> {
    fn issue(&mut self) -> Option<solve::FunctionConditionalOwnerId> {
        self.next_owner = self.next_owner.checked_add(1)?;
        solve::FunctionConditionalOwnerId::checked(self.next_owner)
    }
}

struct CachedFunctionFoldProgram {
    program: Arc<solve::FunctionFoldProgram>,
    capture_sources: Vec<solve::Reg>,
}

impl<'dae> ParameterBindingSubstitutions<'dae> {
    pub(super) const fn new(bindings: HashMap<u32, dae::ExprId<'dae>>) -> Self {
        Self { bindings }
    }

    /// The binding to recompute for a parameter, when this parameter is one the
    /// initialization system re-derives rather than reads.
    pub(super) fn binding(&self, parameter: u32) -> Option<dae::ExprId<'dae>> {
        self.bindings.get(&parameter).copied()
    }
}

/// A packed elementwise operation: its context, operation, whether it is a
/// scaled tensor product (whose packing structural incidence gates), and its
/// operands.
type TensorBinaryKey<'dae> = (
    u64,
    solve::BinaryOp,
    bool,
    dae::ExprId<'dae>,
    dae::ExprId<'dae>,
);

#[derive(Clone, Copy, PartialEq, Eq)]
enum ScalarCallUse {
    Primal,
    PrimalAndDirectional,
}

pub(super) struct ScalarCompiler<'layout, 'dae> {
    view: dae::DaeView<'dae>,
    layout: &'layout LoweredLayout<'dae>,
    domain_points: Vec<(dae::DomainId<'dae>, Vec<i64>)>,
    symbolic_domain_points: Vec<(dae::DomainId<'dae>, Vec<solve::Reg>)>,
    function_arguments: Vec<FunctionArgumentsFrame<'dae>>,
    function_fold_values: Vec<(dae::FunctionFoldId<'dae>, Vec<Vec<solve::Reg>>)>,
    deferred_fold_captures: Option<DeferredFoldCaptures<'dae>>,
    deferred_function_conditional_captures: Option<DeferredFunctionConditionalCaptures<'dae>>,
    function_conditional_owners: Option<&'layout RefCell<FunctionConditionalOwnerRegistry<'dae>>>,
    activation_path: Vec<ActivationGuard<'dae>>,
    /// Prefix of `activation_path` already enforced by the owning compact
    /// fold. Nested folds materialize only guards introduced after this point.
    fold_guard_base: usize,
    active_clock: Option<dae::ClockId<'dae>>,
    sampled_source: bool,
    same_tick_definitions: Option<current_definitions::DefinitionOwner<'dae>>,
    project_current_definitions: bool,
    active_definitions: Vec<ActiveDefinition<'dae>>,
    derivative_definitions: Option<&'layout ContinuousRowIndex<'dae>>,
    affine_derivative_systems: Option<&'layout AffineDerivativeSystems<'dae>>,
    derivative_seeds: Option<HashMap<(u32, usize), f64>>,
    affine_derivative_cache: HashMap<usize, (solve::Reg, solve::Reg, usize)>,
    parameter_substitutions: Option<&'layout ParameterBindingSubstitutions<'dae>>,
    active_parameters: Vec<u32>,
    ops: Vec<solve::LinearOp>,
    next_register: solve::Reg,
    /// The exact facts known about registers (a literal value, an exact
    /// Integer value, the operand a register negates), the owner of every
    /// allocated range, and the register budget.
    ledger: register_ledger::RegisterLedger,
    /// The incidence proofs of exactly zero product terms, shared with
    /// structural analysis so both omit the same terms.
    zero_coefficients: rumoca_eval_dae::ZeroCoefficients<'dae>,
    unary_values: HashMap<(u64, solve::UnaryOp, solve::Reg), solve::Reg>,
    expression_cache: rustc_hash::FxHashMap<(u64, dae::ExprId<'dae>, usize), solve::Reg>,
    /// The register holding each current definition scalar this program has
    /// already derived. A current definition is a model-level value, the same
    /// in every frame of one program, so a read from a sibling frame (another
    /// conditional arm, another reader) reuses it instead of deriving it again.
    current_definition_values: rustc_hash::FxHashMap<(u32, usize), solve::Reg>,
    packed_expression_cache: rustc_hash::FxHashMap<(u64, dae::ExprId<'dae>), solve::Reg>,
    typed_pure_call_cache: rustc_hash::FxHashMap<
        (u64, dae::ExprId<'dae>),
        (
            solve::Reg,
            crate::lower::typed_functions::RegisteredCall<'dae>,
        ),
    >,
    matrix_multiply_cache:
        HashMap<(u64, dae::ExprId<'dae>, dae::ExprId<'dae>), (solve::Reg, usize)>,
    tensor_binary_cache: HashMap<TensorBinaryKey<'dae>, (solve::Reg, usize)>,
    /// Packed result of a literal power of an aggregate base, keyed by
    /// (context, base, reciprocal, magnitude); for exponent 0, the one
    /// constant every element reads.
    literal_power_cache: HashMap<(u64, dae::ExprId<'dae>, bool, u64), solve::Reg>,
    tensor_transpose_cache: HashMap<(u64, dae::ExprId<'dae>), (solve::Reg, usize)>,
    tensor_concatenate_cache: HashMap<(u64, dae::ExprId<'dae>), (solve::Reg, usize)>,
    tensor_update_cache: HashMap<(u64, dae::ExprId<'dae>), (solve::Reg, usize)>,
    tensor_generate_cache: HashMap<(u64, dae::ExprId<'dae>), (solve::Reg, usize)>,
    tensor_load_cache: HashMap<TensorLoadKey, solve::Reg>,
    fold_register_pack_cache: HashMap<Vec<solve::Reg>, solve::Reg>,
    record_field_cache: HashMap<(u64, dae::ExprId<'dae>, usize), solve::Reg>,
    function_definition_scalar_cache:
        HashMap<(u64, dae::FunctionDefinitionId<'dae>, usize), solve::Reg>,
    function_definition_aggregate_cache:
        HashMap<(u64, dae::FunctionDefinitionId<'dae>), solve::Reg>,
    function_fold_output_cache: HashMap<FunctionFoldOutputCacheKey<'dae>, Vec<Vec<solve::Reg>>>,
    function_fold_program_cache: HashMap<
        (
            dae::FunctionFoldId<'dae>,
            Option<dae::FunctionFoldId<'dae>>,
            Vec<usize>,
        ),
        CachedFunctionFoldProgram,
    >,
    active_call_assertions: HashSet<ActiveCallAssertion<'dae>>,
    call_action_compilation: bool,
    call_use: ScalarCallUse,
    suppress_function_assertions: bool,
    /// The context identities of every compiler forked from one root: an
    /// identity is allocated once and read by all of them.
    contexts: Rc<RefCell<ContextTable<'dae>>>,
    context_stack: Vec<u64>,
    context_id: u64,
}

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    pub(super) fn new(
        view: dae::DaeView<'dae>,
        layout: &'layout LoweredLayout<'dae>,
        domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
    ) -> Self {
        Self {
            view,
            layout,
            domain_points: domain_point
                .map(|(domain, values)| vec![(domain, values.to_vec())])
                .unwrap_or_default(),
            symbolic_domain_points: Vec::new(),
            function_arguments: Vec::new(),
            function_fold_values: Vec::new(),
            deferred_fold_captures: None,
            deferred_function_conditional_captures: None,
            function_conditional_owners: None,
            activation_path: Vec::new(),
            fold_guard_base: 0,
            active_clock: None,
            sampled_source: false,
            same_tick_definitions: None,
            project_current_definitions: false,
            active_definitions: Vec::new(),
            derivative_definitions: None,
            affine_derivative_systems: None,
            derivative_seeds: None,
            affine_derivative_cache: HashMap::new(),
            parameter_substitutions: None,
            active_parameters: Vec::new(),
            ops: Vec::new(),
            next_register: 0,
            ledger: register_ledger::RegisterLedger::new(),
            zero_coefficients: layout.coefficient_bindings.proofs(),
            unary_values: HashMap::new(),
            expression_cache: rustc_hash::FxHashMap::default(),
            current_definition_values: rustc_hash::FxHashMap::default(),
            packed_expression_cache: rustc_hash::FxHashMap::default(),
            typed_pure_call_cache: rustc_hash::FxHashMap::default(),
            matrix_multiply_cache: HashMap::new(),
            tensor_binary_cache: HashMap::new(),
            literal_power_cache: HashMap::new(),
            tensor_transpose_cache: HashMap::new(),
            tensor_concatenate_cache: HashMap::new(),
            tensor_update_cache: HashMap::new(),
            tensor_generate_cache: HashMap::new(),
            tensor_load_cache: HashMap::new(),
            fold_register_pack_cache: HashMap::new(),
            record_field_cache: HashMap::new(),
            function_definition_scalar_cache: HashMap::new(),
            function_definition_aggregate_cache: HashMap::new(),
            function_fold_output_cache: HashMap::new(),
            function_fold_program_cache: HashMap::new(),
            active_call_assertions: HashSet::new(),
            call_action_compilation: false,
            call_use: ScalarCallUse::PrimalAndDirectional,
            suppress_function_assertions: false,
            contexts: Rc::default(),
            context_stack: Vec::new(),
            context_id: 0,
        }
    }

    /// Discrete updates execute primal values; missing directional support
    /// does not authorize expanding their checked compact call owner.
    pub(super) fn for_discrete(
        view: dae::DaeView<'dae>,
        layout: &'layout LoweredLayout<'dae>,
        domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
    ) -> Self {
        Self {
            call_use: ScalarCallUse::Primal,
            ..Self::new(view, layout, domain_point)
        }
    }

    fn enter_context(&mut self, frame: ScalarContextFrame<'dae>) {
        let id = self.contexts.borrow_mut().intern(frame);
        self.context_stack.push(self.context_id);
        self.context_id = id;
    }

    fn leave_context(&mut self) {
        self.context_id = self
            .context_stack
            .pop()
            .expect("semantic scalar context has a parent");
    }

    fn push_activation(
        &mut self,
        condition: dae::ExprId<'dae>,
        register: solve::Reg,
        expected: bool,
    ) {
        self.push_activation_owner(
            ActivationCondition::Expression(condition),
            register,
            expected,
        );
    }

    fn push_activation_owner(
        &mut self,
        condition: ActivationCondition<'dae>,
        register: solve::Reg,
        expected: bool,
    ) {
        self.enter_context(ScalarContextFrame::Activation {
            parent: self.context_id,
            condition,
            expected,
        });
        self.activation_path.push(ActivationGuard {
            definition_depth: self.active_definitions.len(),
            condition,
            register: Some(register),
            expected,
        });
    }

    fn pop_activation(&mut self) {
        self.activation_path
            .pop()
            .expect("activation path has a guard");
        self.leave_context();
    }

    fn suspend_context(&mut self) -> u64 {
        let suspended = self.context_id;
        self.context_id = self.context_stack.pop().unwrap_or(0);
        suspended
    }

    fn resume_context(&mut self, suspended: u64) {
        self.context_stack.push(self.context_id);
        self.context_id = suspended;
    }

    fn function_fold_cache_key(
        &self,
        fold: dae::FunctionFoldId<'dae>,
    ) -> FunctionFoldOutputCacheKey<'dae> {
        let dependencies = self
            .function_fold_values
            .iter()
            .filter(|(active, _)| self.function_fold_reads_active_fold(fold, *active))
            .map(|(active, values)| {
                let domain = self
                    .view
                    .function_fold(*active)
                    .expect("active function fold resolves")
                    .domain();
                let domain_point = self
                    .domain_points
                    .iter()
                    .rev()
                    .find_map(|(candidate, point)| (*candidate == domain).then(|| point.clone()))
                    .unwrap_or_default();
                let domain_registers = self
                    .symbolic_domain_points
                    .iter()
                    .rev()
                    .find_map(|(candidate, point)| (*candidate == domain).then(|| point.clone()))
                    .unwrap_or_default();
                FunctionFoldCacheDependency {
                    fold: *active,
                    values: values.clone(),
                    domain_point,
                    domain_registers,
                }
            })
            .collect();
        FunctionFoldOutputCacheKey {
            function_context: self.owning_function_context(fold.function()),
            fold,
            dependencies,
            guards: self.activation_path[self.fold_guard_base.min(self.activation_path.len())..]
                .iter()
                .map(|guard| (guard.condition, guard.expected))
                .collect(),
        }
    }

    fn function_fold_reads_active_fold(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        active: dae::FunctionFoldId<'dae>,
    ) -> bool {
        let fold = self
            .view
            .function_fold(fold)
            .expect("checked function fold resolves");
        fold.initial_values()
            .rhs_iter()
            .chain(fold.update_values().rhs_iter())
            .chain(fold.continuation())
            .any(|root| {
                let mut reads_active = false;
                dae::for_each_expression(self.view, root, |_, expression| {
                    reads_active |= matches!(
                        expression.operation(),
                        dae::ExpressionOperation::FunctionFoldParameter {
                            fold: candidate,
                            ..
                        } if candidate == active
                    );
                });
                reads_active
            })
    }

    fn owning_function_context(&self, function: dae::FunctionId<'dae>) -> u64 {
        let mut context = self.context_id;
        while context != 0 {
            let (owns, parent) = self
                .contexts
                .borrow()
                .frame(context, |frame| {
                    let owns = matches!(frame, ScalarContextFrame::Function { function: candidate, .. } if *candidate == function);
                    (owns, frame.parent())
                })
                .expect("non-root scalar context has a frame");
            if owns {
                return context;
            }
            context = parent;
        }
        0
    }

    /// Let this program resolve a derivative coordinate through the continuous
    /// row the structural proof matched to that derivative.
    pub(super) const fn with_derivative_definitions(
        mut self,
        definitions: &'layout ContinuousRowIndex<'dae>,
    ) -> Self {
        self.derivative_definitions = Some(definitions);
        self
    }

    pub(super) const fn with_affine_derivative_systems(
        mut self,
        systems: &'layout AffineDerivativeSystems<'dae>,
    ) -> Self {
        self.affine_derivative_systems = Some(systems);
        self
    }

    pub(super) const fn with_function_conditional_owners(
        mut self,
        owners: &'layout RefCell<FunctionConditionalOwnerRegistry<'dae>>,
    ) -> Self {
        self.function_conditional_owners = Some(owners);
        self
    }

    /// Let this program recompute a calculated parameter from its binding
    /// instead of loading the number the parameter set stored for it.
    pub(super) const fn with_parameter_substitutions(
        mut self,
        substitutions: &'layout ParameterBindingSubstitutions<'dae>,
    ) -> Self {
        self.parameter_substitutions = Some(substitutions);
        self
    }

    pub(super) fn program(
        mut self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let output = self.expression(expression, scalar)?;
        self.emit(solve::LinearOp::StoreOutput { src: output })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    /// Compile several scalar projections into one source-owned program.
    ///
    /// Array and record equations are one semantic owner even when structural
    /// matching pairs each scalar residual independently. Keeping their
    /// projections in one compiler preserves shared function-call and
    /// expression ownership before Solve IR is emitted.
    pub(super) fn program_outputs(
        mut self,
        outputs: impl IntoIterator<Item = (dae::ExprId<'dae>, usize)>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        for (expression, scalar) in outputs {
            let output = self.expression(expression, scalar)?;
            self.emit(solve::LinearOp::StoreOutput { src: output })?;
        }
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    /// Compile complete aggregate expressions before projecting their scalar
    /// outputs. This is the continuous-equation counterpart of the clocked
    /// aggregate entry points below.
    pub(super) fn aggregate_program(
        mut self,
        expressions: impl IntoIterator<Item = dae::ExprId<'dae>>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.aggregate_program_outputs(expressions)
    }

    /// Compile one aggregate expression as one source-owned multi-output
    /// program. Aggregate lowering runs before final scalar output projection,
    /// so calls, folds, and tensor kernels are constructed exactly once.
    pub(super) fn clocked_aggregate_program(
        mut self,
        clock: dae::ClockId<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.active_clock = Some(clock);
        self.aggregate_program_outputs([expression])
    }

    pub(super) fn sampled_aggregate_program(
        mut self,
        clock: dae::ClockId<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.active_clock = Some(clock);
        self.sampled_source = true;
        self.aggregate_program_outputs([expression])
    }

    pub(super) fn clocked_aggregate_programs(
        mut self,
        clock: dae::ClockId<'dae>,
        expressions: impl IntoIterator<Item = dae::ExprId<'dae>>,
        sampled: bool,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.active_clock = Some(clock);
        self.sampled_source = sampled;
        self.aggregate_program_outputs(expressions)
    }

    fn aggregate_program_outputs(
        &mut self,
        expressions: impl IntoIterator<Item = dae::ExprId<'dae>>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        for expression in expressions {
            let start = self.pack_expression(expression)?;
            let count = scalar_count(self.view, expression);
            if count == 1 {
                self.emit(solve::LinearOp::StoreOutput { src: start })?;
            } else {
                self.emit(solve::LinearOp::StoreOutputRange {
                    start,
                    count,
                    stride: 1,
                })?;
            }
        }
        let mut operations = solve::prune_dead_constants(self.finish_operations()?);
        contiguous_ranges::compact_aggregate_loads(&mut operations);
        Ok(operations)
    }

    pub(super) fn clocked_program(
        mut self,
        clock: dae::ClockId<'dae>,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.active_clock = Some(clock);
        let output = self.expression(expression, scalar)?;
        self.emit(solve::LinearOp::StoreOutput { src: output })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    /// Compile the source of MLS §16.5.1 `sample(u)` against event-entry
    /// snapshot lanes. The surrounding row still owns the exact clock; this
    /// flag changes only coordinate reads inside `u` to their left limits.
    pub(super) fn sampled_program(
        mut self,
        clock: dae::ClockId<'dae>,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.active_clock = Some(clock);
        self.sampled_source = true;
        let output = self.expression(expression, scalar)?;
        self.emit(solve::LinearOp::StoreOutput { src: output })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    /// Compile `slot - Σ ±termᵢ` into one residual program.
    ///
    /// The coordinate is read from its storage rather than through an
    /// expression, because the equation being restated is the declaration's own
    /// `v = v.start` — a claim about the coordinate, which the DAE need not
    /// contain an expression for.
    pub(super) fn slot_residual_program(
        mut self,
        slot: solve::ScalarSlot,
        terms: &[(dae::ExprId<'dae>, usize, bool)],
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let coordinate = self.register(span)?;
        match slot {
            solve::ScalarSlot::Y { index, .. } => self.emit(solve::LinearOp::LoadY {
                dst: coordinate,
                index,
            })?,
            solve::ScalarSlot::P { index, .. } => self.emit(solve::LinearOp::LoadP {
                dst: coordinate,
                index,
            })?,
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => {
                return Err(LowerError::contract(
                    "a stated initial value names a coordinate with no runtime storage",
                    span,
                ));
            }
        }
        let mut residual = coordinate;
        for (expression, scalar, negated) in terms.iter().copied() {
            let value = self.expression(expression, scalar)?;
            let operator = if negated {
                dae::BinaryOperator::Add
            } else {
                dae::BinaryOperator::Subtract
            };
            residual = self.binary(operator, residual, value, span)?;
        }
        self.emit(solve::LinearOp::StoreOutput { src: residual })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    /// Compile `slot - start` for one exact scalar initialization equation.
    ///
    /// `None` denotes Real's MLS default start of zero, so the loaded
    /// coordinate is already the residual.
    pub(super) fn slot_start_residual_program(
        mut self,
        slot: solve::ScalarSlot,
        start: Option<(dae::ExprId<'dae>, usize)>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let coordinate = self.register(span)?;
        match slot {
            solve::ScalarSlot::Y { index, .. } => self.emit(solve::LinearOp::LoadY {
                dst: coordinate,
                index,
            })?,
            solve::ScalarSlot::P { index, .. } => self.emit(solve::LinearOp::LoadP {
                dst: coordinate,
                index,
            })?,
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => {
                return Err(LowerError::contract(
                    "a stated initial value names a coordinate with no runtime storage",
                    span,
                ));
            }
        }
        let residual = match start {
            Some((expression, scalar)) => {
                let value = self.expression(expression, scalar)?;
                self.binary(dae::BinaryOperator::Subtract, coordinate, value, span)?
            }
            None => coordinate,
        };
        self.emit(solve::LinearOp::StoreOutput { src: residual })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    pub(super) fn scaled_derivative_program(
        mut self,
        input: ScaledDerivativeProgram<'dae>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut numerator = self.expression(input.numerator, input.numerator_scalar)?;
        if input.negate {
            numerator = self.unary(dae::UnaryOperator::Negate, numerator, input.span)?;
        }
        let coefficient = self.expression(input.coefficient, input.coefficient_scalar)?;
        let output = self.affine_quotient(numerator, coefficient, input.span)?;
        self.emit(solve::LinearOp::StoreOutput { src: output })?;
        Ok(solve::prune_dead_constants(self.finish_operations()?))
    }

    pub(super) fn packed_pair(
        mut self,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
    ) -> Result<(solve::Reg, solve::Reg, solve::Reg, Vec<solve::LinearOp>), LowerError> {
        let lhs_start = self.pack_expression(lhs)?;
        let rhs_start = self.pack_expression(rhs)?;
        Ok((
            lhs_start,
            rhs_start,
            self.next_register,
            self.finish_operations()?,
        ))
    }

    /// Compile an already-proved affine residual block as `A * der(x) = b`.
    ///
    /// For an affine scalar residual `f`, exact coefficients follow from
    /// `A[i,j] = f_i(e_j) - f_i(0)` and `b[i] = -f_i(0)`. The caller proves
    /// affinity before entering this method; distinct seed contexts keep every
    /// expression cache keyed by the derivative valuation that produced it.
    pub(super) fn affine_derivative_system(
        mut self,
        rows: &[AffineDerivativeRow<'dae>],
        unknowns: &[AffineDerivativeUnknown<'dae>],
        span: Span,
    ) -> Result<(solve::Reg, solve::Reg, solve::Reg, Vec<solve::LinearOp>), LowerError> {
        let (matrix_start, rhs_start) = self.affine_derivative_registers(rows, unknowns, span)?;
        Ok((
            matrix_start,
            rhs_start,
            self.next_register,
            self.finish_operations()?,
        ))
    }

    fn affine_derivative_registers(
        &mut self,
        rows: &[AffineDerivativeRow<'dae>],
        unknowns: &[AffineDerivativeUnknown<'dae>],
        span: Span,
    ) -> Result<(solve::Reg, solve::Reg), LowerError> {
        if rows.len() != unknowns.len() || rows.is_empty() {
            return Err(LowerError::contract(
                "affine derivative block must be nonempty and square",
                span,
            ));
        }
        let keys = unknowns
            .iter()
            .map(|unknown| (unknown.state.index(), unknown.scalar))
            .collect::<Vec<_>>();
        let constants = self.derivative_seed_values(rows, &keys, None, 0)?;
        let mut seeded = Vec::with_capacity(unknowns.len());
        for column in 0..unknowns.len() {
            let scenario = u32::try_from(column + 1).map_err(|_| {
                LowerError::contract("affine derivative seed ordinal exceeds u32", span)
            })?;
            seeded.push(self.derivative_seed_values(rows, &keys, Some(column), scenario)?);
        }
        let mut matrix = Vec::with_capacity(rows.len() * unknowns.len());
        for (row, constant) in constants.iter().copied().enumerate() {
            for column in seeded.iter().take(unknowns.len()) {
                matrix.push(self.binary(
                    dae::BinaryOperator::Subtract,
                    column[row],
                    constant,
                    span,
                )?);
            }
        }
        let rhs = constants
            .into_iter()
            .map(|constant| self.unary(dae::UnaryOperator::Negate, constant, span))
            .collect::<Result<Vec<_>, _>>()?;
        let matrix_start = self.pack_registers(&matrix, span)?;
        let rhs_start = self.pack_registers(&rhs, span)?;
        Ok((matrix_start, rhs_start))
    }

    pub(super) fn affine_derivative_component(
        &mut self,
        state: dae::StateId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<Option<solve::Reg>, LowerError> {
        let Some(systems) = self.affine_derivative_systems else {
            return Ok(None);
        };
        let Some((system, component, definition)) = systems.definition(state, scalar) else {
            return Ok(None);
        };
        let definition = definition.clone();
        let (matrix_start, rhs_start, n) = match self.affine_derivative_cache.get(&system).copied()
        {
            Some(cached) => cached,
            None => {
                let (matrix_start, rhs_start) = self.affine_derivative_registers(
                    &definition.rows,
                    &definition.unknowns,
                    definition.span,
                )?;
                let cached = (matrix_start, rhs_start, definition.unknowns.len());
                self.affine_derivative_cache.insert(system, cached);
                cached
            }
        };
        let dst = self.register(span)?;
        self.emit(solve::LinearOp::LinearSolveComponent {
            dst,
            matrix_start,
            rhs_start,
            n,
            component,
        })?;
        Ok(Some(dst))
    }

    fn derivative_seed_values(
        &mut self,
        rows: &[AffineDerivativeRow<'dae>],
        keys: &[(u32, usize)],
        unit: Option<usize>,
        scenario: u32,
    ) -> Result<Vec<solve::Reg>, LowerError> {
        self.derivative_seeds = Some(
            keys.iter()
                .enumerate()
                .map(|(index, key)| (*key, if unit == Some(index) { 1.0 } else { 0.0 }))
                .collect(),
        );
        self.enter_context(ScalarContextFrame::DerivativeSeed {
            parent: self.context_id,
            scenario,
        });
        let values = rows
            .iter()
            .map(|row| self.affine_derivative_row(row))
            .collect::<Result<Vec<_>, _>>();
        self.leave_context();
        self.derivative_seeds = None;
        values
    }

    fn affine_derivative_row(
        &mut self,
        row: &AffineDerivativeRow<'dae>,
    ) -> Result<solve::Reg, LowerError> {
        let Some((domain, values)) = row.domain_point.clone() else {
            return self.expression(row.expression, row.scalar);
        };
        self.enter_context(ScalarContextFrame::Domain {
            parent: self.context_id,
            domain,
            values: values.clone(),
        });
        self.domain_points.push((domain, values));
        let result = self.expression(row.expression, row.scalar);
        self.domain_points.pop();
        self.leave_context();
        result
    }

    pub(super) fn pack_expression(
        &mut self,
        expression: dae::ExprId<'dae>,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, expression);
        if let Some(&start) = self.packed_expression_cache.get(&key) {
            return Ok(start);
        }
        if let Some(start) = self.pack_deferred_expression_capture(expression)? {
            self.packed_expression_cache.insert(key, start);
            return Ok(start);
        }
        let start = self.pack_expression_uncached(expression)?;
        self.packed_expression_cache.insert(key, start);
        Ok(start)
    }

    fn pack_deferred_expression_capture(
        &mut self,
        expression: dae::ExprId<'dae>,
    ) -> Result<Option<solve::Reg>, LowerError> {
        let Some((source, count)) = self
            .deferred_fold_captures
            .as_ref()
            .and_then(|captures| captures.packed_expressions.get(&expression))
            .copied()
        else {
            return Ok(None);
        };
        let span = self.node(expression).provenance().span();
        let mut values = Vec::with_capacity(count);
        for offset in 0..count {
            let offset = u32::try_from(offset).map_err(|_| {
                LowerError::contract("fold tensor capture offset exceeds u32", span)
            })?;
            let source = source.checked_add(offset).ok_or_else(|| {
                LowerError::contract("fold tensor capture register overflows", span)
            })?;
            values.push(self.deferred_fold_capture(source, span)?);
        }
        self.pack_registers(&values, span).map(Some)
    }

    // SPEC_0021: Exception - exhaustive aggregate dispatch over expression operation variants.
    #[allow(clippy::too_many_lines)]
    fn pack_expression_uncached(
        &mut self,
        expression: dae::ExprId<'dae>,
    ) -> Result<solve::Reg, LowerError> {
        let span = self.node(expression).provenance().span();
        if let Some((start, _)) = self.emit_exact_integer_expression(expression)? {
            return Ok(start);
        }
        if crate::lower::typed_functions::ExactExpressionForm::is_real_integer_power(
            self.view, expression,
        ) {
            return self.pack_exact_expression(expression, span);
        }
        match self.node(expression).operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => return self.pack_function_parameter(parameter, span),
            dae::ExpressionOperation::Coordinate(coordinate) => {
                if let Some(start) = self.pack_coordinate(expression, coordinate, span)? {
                    return Ok(start);
                }
            }
            dae::ExpressionOperation::FunctionValue { definition, .. } => {
                return self.pack_function_definition(definition, span);
            }
            dae::ExpressionOperation::FunctionConditionalOutput { definition, .. } => {
                return self.pack_function_conditional_output(definition, span);
            }
            dae::ExpressionOperation::Call {
                function,
                output,
                arguments,
                ..
            } => return self.pack_function_call(expression, function, output, arguments, span),
            dae::ExpressionOperation::Conditional(operands)
                if !self.node(expression).value_type().is_record()
                    && self.node(expression).function_scope().is_some() =>
            {
                return self.pack_lazy_conditional_value(expression, operands, span);
            }
            dae::ExpressionOperation::Conditional(operands)
                if self.select_packed_arm(expression, operands) =>
            {
                let width = scalar_count(self.view, expression);
                return self.selected_arm_conditional(
                    operands,
                    selected_arm::ConditionalResult::Packed(width),
                    span,
                );
            }
            dae::ExpressionOperation::Field { base, field } => {
                return self.pack_record_field(base, field as usize, span);
            }
            dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } if !self.node(expression).value_type().is_record() => {
                return self.pack_array_update(expression, base, value, subscripts, span);
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                if matches!(
                    builtin,
                    dae::PureBuiltin::Zeros
                        | dae::PureBuiltin::Ones
                        | dae::PureBuiltin::Fill
                        | dae::PureBuiltin::Identity
                ) {
                    return self.pack_tensor_generator(expression, builtin, arguments, span);
                }
                if builtin == dae::PureBuiltin::Transpose {
                    return self.pack_transpose(expression, arguments, span);
                }
                if builtin == dae::PureBuiltin::Cross {
                    return self.pack_cross(arguments, span);
                }
                if matches!(
                    builtin,
                    dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2
                ) {
                    return self.pack_promoted_concatenation(expression, builtin, arguments, span);
                }
                if builtin == dae::PureBuiltin::NoEvent {
                    let argument = arguments.get(0).expect("checked noEvent argument");
                    return self.with_no_event(|compiler| compiler.pack_expression(argument));
                }
                let alias = match builtin {
                    dae::PureBuiltin::Smooth => arguments.get(1),
                    dae::PureBuiltin::Vector => arguments.get(0),
                    _ => None,
                };
                if let Some(alias) = alias {
                    return self.pack_expression(alias);
                }
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                if let Some(operand) = self.identity_operand_aggregate(operator, lhs, rhs) {
                    return self.pack_expression(operand);
                }
            }
            _ => {}
        }
        let count = scalar_count(self.view, expression);
        let mut values = Vec::with_capacity(count);
        for scalar in 0..count {
            values.push(self.expression(expression, scalar)?);
        }
        self.pack_registers(&values, span)
    }

    fn pack_fold_registers(
        &mut self,
        values: &[solve::Reg],
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if let Some(&start) = self.fold_register_pack_cache.get(values) {
            return Ok(start);
        }
        let start = self.pack_registers(values, span)?;
        self.fold_register_pack_cache.insert(values.to_vec(), start);
        Ok(start)
    }

    fn pack_registers(
        &mut self,
        values: &[solve::Reg],
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let mut ranges: Vec<functions::FunctionConditionalRegisterRange> = Vec::new();
        for &register in values {
            if let Some(last) = ranges.last_mut()
                && u32::try_from(last.count)
                    .ok()
                    .and_then(|count| last.start.checked_add(count))
                    == Some(register)
            {
                last.count += 1;
            } else {
                ranges.push(functions::FunctionConditionalRegisterRange {
                    start: register,
                    count: 1,
                });
            }
        }
        self.pack_register_ranges(&ranges, span)
    }

    fn expression(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<solve::Reg, LowerError> {
        if let Some(index) = self.buffered_relation_slot(expression) {
            return self.initialization_relation(expression, scalar, index);
        }
        self.unbuffered_expression(expression, scalar)
    }

    fn buffered_relation_slot(&self, expression: dae::ExprId<'dae>) -> Option<usize> {
        let slot = self.layout.buffered_relations.expression_slot(expression)?;
        self.relation_buffering_enabled().then_some(slot)
    }

    fn context_contains(
        &self,
        mut predicate: impl FnMut(&ScalarContextFrame<'dae>) -> bool,
    ) -> bool {
        let mut context = self.context_id;
        while let Some((found, parent)) = self
            .contexts
            .borrow()
            .frame(context, |frame| (predicate(frame), frame.parent()))
        {
            if found {
                return true;
            }
            context = parent;
        }
        false
    }

    fn event_buffering_enabled(&self) -> bool {
        !self.context_contains(|frame| matches!(frame, ScalarContextFrame::NoEvent { .. }))
    }

    fn relation_buffering_enabled(&self) -> bool {
        !self.context_contains(|frame| {
            matches!(
                frame,
                ScalarContextFrame::NoEvent { .. } | ScalarContextFrame::RelationObservation { .. }
            )
        })
    }

    fn relation_observation_enabled(&self) -> bool {
        self.context_contains(|frame| {
            matches!(frame, ScalarContextFrame::RelationObservation { .. })
        })
    }

    fn with_relation_observation<T>(
        &mut self,
        lower: impl FnOnce(&mut Self) -> Result<T, LowerError>,
    ) -> Result<T, LowerError> {
        self.enter_context(ScalarContextFrame::RelationObservation {
            parent: self.context_id,
        });
        let result = lower(self);
        self.leave_context();
        result
    }

    fn with_no_event<T>(
        &mut self,
        lower: impl FnOnce(&mut Self) -> Result<T, LowerError>,
    ) -> Result<T, LowerError> {
        self.enter_context(ScalarContextFrame::NoEvent {
            parent: self.context_id,
        });
        let result = lower(self);
        self.leave_context();
        result
    }

    // SPEC_0021: Exception - exhaustive scalar dispatch over expression operation variants.
    #[allow(clippy::too_many_lines)]
    fn unbuffered_expression(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, expression, scalar);
        if let Some(register) = self.cached_dominating_expression(expression, scalar) {
            return Ok(register);
        }
        if let Some((source, count)) = self
            .deferred_fold_captures
            .as_ref()
            .and_then(|captures| captures.packed_expressions.get(&expression))
            .copied()
            && scalar < count
        {
            let offset = u32::try_from(scalar).map_err(|_| {
                LowerError::contract(
                    "fold expression capture offset exceeds u32",
                    self.node(expression).provenance().span(),
                )
            })?;
            let source = source.checked_add(offset).ok_or_else(|| {
                LowerError::contract(
                    "fold expression capture register overflows",
                    self.node(expression).provenance().span(),
                )
            })?;
            let result =
                self.deferred_fold_capture(source, self.node(expression).provenance().span())?;
            self.expression_cache.insert(key, result);
            return Ok(result);
        }
        let node = self.node(expression);
        self.expect_scalar(node, scalar)?;
        if let Some(result) = self.exact_integer_expression(expression, scalar)? {
            self.expression_cache.insert(key, result);
            return Ok(result);
        }
        if crate::lower::typed_functions::ExactExpressionForm::is_real_integer_power(
            self.view, expression,
        ) {
            let start = self.pack_expression(expression)?;
            let result = functions::function_conditional_reg_offset(
                start,
                scalar,
                node.provenance().span(),
                "exact power scalar view",
            )?;
            self.expression_cache.insert(key, result);
            return Ok(result);
        }
        if !matches!(node.operation(), dae::ExpressionOperation::Literal(_))
            && let Some(value) = self.exact_literal(expression, scalar)
        {
            // A folded value is used by Real row arithmetic, so it rounds to the
            // row format; Integer uses (indices, extents) issue exactly elsewhere.
            let result = self.constant(value, node.provenance().span())?;
            self.expression_cache.insert(key, result);
            return Ok(result);
        }
        let result = match node.operation() {
            dae::ExpressionOperation::Literal(value) => {
                self.literal(value, node.provenance().span())
            }
            // A scalar row never holds an assigned state: a call forwarding
            // one is a single typed expression owner (ExactExpressionForm),
            // and a parameter that may arrive absent exists only inside a
            // function body.
            dae::ExpressionOperation::PassAssigned { .. }
            | dae::ExpressionOperation::AssignedParameter { .. } => Err(LowerError::unsupported(
                "an assigned state has no scalar row",
                node.provenance().span(),
            )),
            dae::ExpressionOperation::Coordinate(coordinate) => {
                self.coordinate(coordinate, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let operand = self.expression(operand, scalar)?;
                self.unary(operator, operand, node.provenance().span())
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.binary_expression(operator, lhs, rhs, scalar, node.provenance().span())
            }
            // Every receiver of a multi-output row reads its element of the one
            // packed selected arm, built once per program (#1017).
            dae::ExpressionOperation::Conditional(_)
                if multi_output_conditional::is_multi_output_conditional(self.view, expression) =>
            {
                let start = self.pack_expression(expression)?;
                functions::function_conditional_reg_offset(
                    start,
                    scalar,
                    node.provenance().span(),
                    "multi-output conditional element",
                )
            }
            dae::ExpressionOperation::Conditional(operands)
                if node.function_scope().is_none()
                    && (self.relation_observation_enabled()
                        || !self.conditional_is_total(operands)) =>
            {
                self.selected_arm_conditional(
                    operands,
                    selected_arm::ConditionalResult::Element(scalar),
                    node.provenance().span(),
                )
            }
            dae::ExpressionOperation::Conditional(operands) => self.conditional(
                operands,
                scalar,
                node.provenance().span(),
                node.function_scope().is_some() || !self.project_current_definitions,
            ),
            dae::ExpressionOperation::Array(elements) => {
                let (element, element_scalar) = self.select_array(elements, scalar);
                self.expression(element, element_scalar)
            }
            dae::ExpressionOperation::Record(_) => {
                self.record_value_lane(expression, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::Field { base, field } => {
                self.record_field(base, field as usize, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::Range(range) => self.range(
                range.start().value(),
                range.effective_step(),
                scalar,
                node.provenance().span(),
            ),
            dae::ExpressionOperation::Comprehension { domain, body } => {
                self.comprehension(domain, body, scalar)
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                self.index(base, subscripts, node.value_type().dimensions(), scalar)
            }
            dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } => self.array_update(expression, base, value, subscripts, scalar),
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                if self.event_buffering_enabled()
                    && let Some(memory) = self.layout.buffered_quotients.get(expression)
                {
                    self.buffered_quotient(
                        builtin,
                        arguments,
                        scalar,
                        memory,
                        node.provenance().span(),
                    )
                } else {
                    self.builtin(
                        builtin,
                        arguments,
                        node.value_type().dimensions(),
                        scalar,
                        node.provenance().span(),
                    )
                }
            }
            dae::ExpressionOperation::Call {
                function,
                output,
                arguments,
                ..
            } => self.function_call(
                expression,
                function,
                output,
                arguments,
                scalar,
                node.provenance().span(),
            ),
            dae::ExpressionOperation::FunctionValue { definition, .. } => {
                self.function_definition_value(definition, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::FunctionConditionalOutput { definition, .. } => self
                .function_conditional_output_scalar(definition, scalar, node.provenance().span()),
            dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. } => {
                self.function_fold_parameter(fold, carried, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::FunctionFoldOutput { fold, carried, .. } => {
                self.function_fold_output(fold, carried, scalar, node.provenance().span())
            }
            dae::ExpressionOperation::StringConversion { .. } => Err(LowerError::contract(
                "String conversion escaped its checked event-message owner",
                node.provenance().span(),
            )),
            dae::ExpressionOperation::ClockTransfer {
                source,
                source_clock,
                target_clock,
                ..
            } => self.clock_transfer(
                source,
                source_clock,
                target_clock,
                scalar,
                node.provenance().span(),
            ),
        }?;
        self.expression_cache.insert(key, result);
        Ok(result)
    }

    /// Reuse only a value computed on the current activation path.
    ///
    /// Every DAE expression is pure. An ancestor activation dominates its
    /// descendants, so its value (and any call assertion scheduled while
    /// computing it) is already available there. A function boundary stops
    /// the search because the same body expression can have different actual
    /// arguments in another call, and siblings never dominate one another.
    fn cached_dominating_expression(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Option<solve::Reg> {
        let mut context = self.context_id;
        loop {
            if let Some(register) = self
                .expression_cache
                .get(&(context, expression, scalar))
                .copied()
            {
                return Some(register);
            }
            if context == 0 {
                return None;
            }
            let inherited = self
                .contexts
                .borrow()
                .frame(context, |frame| match frame {
                    ScalarContextFrame::NoEvent { .. }
                    | ScalarContextFrame::RelationObservation { .. }
                    | ScalarContextFrame::CurrentDefinitions { .. }
                    | ScalarContextFrame::EntryDefinitions { .. }
                    | ScalarContextFrame::Function { .. }
                    | ScalarContextFrame::DerivativeSeed { .. } => None,
                    frame => Some(frame.parent()),
                })
                .expect("non-root scalar context has a frame");
            context = inherited?;
        }
    }

    fn current_function_frame_matches(&self, call: &ActiveCallAssertion<'dae>) -> bool {
        self.function_arguments.last().is_some_and(|frame| {
            frame.call == call.call
                && frame.function == call.function
                && frame.arguments == call.arguments
        })
    }

    fn array_update(
        &mut self,
        expression: dae::ExprId<'dae>,
        base: dae::ExprId<'dae>,
        value: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        scalar: usize,
    ) -> Result<solve::Reg, LowerError> {
        let selected = ScalarSelector::from_points(self.view, &self.domain_points)
            .array_update_value_scalar(
                base,
                subscripts,
                self.node(value).value_type().dimensions(),
                scalar,
            );
        let selected = match selected {
            Ok(selected) => selected,
            Err(LowerError::NonComputable { reason, .. })
                if reason == "array subscript is not compile-time computable"
                    || reason == "binder-valued subscript has no active domain" =>
            {
                if subscripts
                    .iter()
                    .any(|subscript| matches!(subscript, dae::SubscriptView::Slice { .. }))
                {
                    // A window with run-time bounds is one compact tensor update
                    // per call frame; this scalar reads one of its registers.
                    return self
                        .windowed_update_scalar(expression, base, value, subscripts, scalar);
                }
                return self.dynamic_scalar_array_update(base, value, subscripts, scalar);
            }
            Err(error) => return Err(error),
        };
        match selected {
            Some(value_scalar) => self.expression(value, value_scalar),
            None => self.expression(base, scalar),
        }
    }

    fn clock_transfer(
        &mut self,
        source: dae::ExprId<'dae>,
        source_clock: dae::ClockId<'dae>,
        target_clock: dae::ClockId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if self.active_clock != Some(target_clock) {
            return Err(LowerError::contract(
                "clock transfer escaped its target clock schedule",
                span,
            ));
        }
        let target = self.active_clock.replace(source_clock);
        let value = self.expression(source, scalar);
        self.active_clock = target;
        value
    }

    fn load_slot(&mut self, slot: solve::ScalarSlot, span: Span) -> Result<solve::Reg, LowerError> {
        let dst = self.register(span)?;
        match slot {
            solve::ScalarSlot::Y { index, .. } => {
                self.emit(solve::LinearOp::LoadY { dst, index })?;
            }
            solve::ScalarSlot::P { index, .. } => {
                self.emit(solve::LinearOp::LoadP { dst, index })?;
            }
            solve::ScalarSlot::Time => self.emit(solve::LinearOp::LoadTime { dst })?,
            solve::ScalarSlot::Constant(value) => {
                let value = self.issued_constant(value, false, span)?;
                self.emit(solve::LinearOp::Const { dst, value })?;
                self.ledger.set_real(dst, value)?;
            }
        }
        Ok(dst)
    }

    fn select(
        &mut self,
        condition: solve::Reg,
        when_true: solve::Reg,
        when_false: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let dst = self.register(span)?;
        self.emit(solve::LinearOp::Select {
            dst,
            cond: condition,
            if_true: when_true,
            if_false: when_false,
        })?;
        let value = match self.integer_register(condition) {
            Some(0) => self.integer_register(when_false),
            Some(_) => self.integer_register(when_true),
            None if self.integer_register(when_true) == self.integer_register(when_false) => {
                self.integer_register(when_true)
            }
            None => None,
        };
        self.set_integer_register(dst, value)?;
        Ok(dst)
    }

    fn integer_register(&self, register: solve::Reg) -> Option<i64> {
        self.ledger.integer(register)
    }

    fn set_integer_register(
        &mut self,
        register: solve::Reg,
        value: Option<i64>,
    ) -> Result<(), LowerError> {
        self.ledger.set_integer(register, value)
    }

    /// Every operation is admitted before the private buffer grows.
    fn emit(&mut self, operation: solve::LinearOp) -> Result<(), LowerError> {
        self.ledger.admit_operation(self.ops.len() + 1)?;
        self.ops.push(operation);
        Ok(())
    }

    fn finish_operations(&mut self) -> Result<Vec<solve::LinearOp>, LowerError> {
        self.ledger.finish(self.ops.len())?;
        Ok(std::mem::take(&mut self.ops))
    }

    /// Allocate one scalar register.
    #[track_caller]
    fn register(&mut self, span: Span) -> Result<solve::Reg, LowerError> {
        self.register_range(1, span)
    }

    /// Allocate `count` consecutive registers and return the first.
    ///
    /// A tensor, a typed call result, or a packed record field is one range:
    /// the register file grows by its width and no per-register metadata is
    /// created. The range is charged to the innermost function being lowered
    /// and refused, before anything is recorded, when the program would pass
    /// its register budget.
    #[track_caller]
    pub(super) fn register_range(
        &mut self,
        count: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let owner = self.function_arguments.last().map(|frame| frame.function);
        self.allocate_registers(owner, count, span)
    }

    /// Allocate the result range of a typed pure call of `callee`, charged to
    /// the callee whose aggregate the range holds.
    #[track_caller]
    pub(super) fn register_call_results(
        &mut self,
        callee: dae::FunctionId<'dae>,
        count: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        self.allocate_registers(Some(callee), count, span)
    }

    #[track_caller]
    fn allocate_registers(
        &mut self,
        owner: Option<dae::FunctionId<'dae>>,
        count: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let start = self.next_register;
        let end = solve::Reg::try_from(count)
            .ok()
            .and_then(|width| start.checked_add(width))
            .ok_or_else(|| LowerError::contract("Solve register index overflow", span))?;
        let view = self.view;
        let site = std::panic::Location::caller();
        self.ledger.admit(
            register_ledger::OwnerKey {
                function: owner.map(|function| function.index()),
                site,
            },
            || {
                let holder = match owner.and_then(|function| view.function(function)) {
                    Some(definition) => format!("`{}`", definition.name()),
                    None => {
                        let text = dae::DaeProvenance::source(span)
                            .ok()
                            .and_then(|provenance| view.source_text(provenance))
                            .map(|text| text.split_whitespace().collect::<Vec<_>>().join(" "))
                            .map(|text| match text.char_indices().nth(80) {
                                Some((cut, _)) => format!("{}...", &text[..cut]),
                                None => text,
                            });
                        match text {
                            Some(text) => format!("the model expression `{text}`"),
                            None => "the model row".to_string(),
                        }
                    }
                };
                format!(
                    "{holder} at {}:{}",
                    std::path::Path::new(site.file())
                        .file_name()
                        .map_or(site.file(), |name| name.to_str().unwrap_or(site.file())),
                    site.line()
                )
            },
            register_ledger::Allocation {
                count: u64::from(end - start),
                end: u64::from(end),
                operations: self.ops.len(),
            },
            span,
        )?;
        self.next_register = end;
        Ok(start)
    }

    fn node(&self, expression: dae::ExprId<'dae>) -> dae::ExpressionView<'dae> {
        self.view
            .expression(expression)
            .expect("branded expression resolves in its DAE")
    }

    fn expect_scalar(
        &self,
        node: dae::ExpressionView<'dae>,
        scalar: usize,
    ) -> Result<(), LowerError> {
        let count = node
            .value_type()
            .scalar_count()
            .expect("checked expression scalar capacity");
        if scalar < count {
            return Ok(());
        }
        Err(LowerError::contract(
            format!("scalar projection {scalar} exceeds expression size {count}"),
            node.provenance().span(),
        ))
    }
}

fn exact_i64(value: f64) -> Option<i64> {
    if value.is_finite()
        && value.fract() == 0.0
        && value >= i64::MIN as f64
        && value <= i64::MAX as f64
    {
        Some(value as i64)
    } else {
        None
    }
}

#[derive(Clone)]
pub(super) struct ScalarSelector<'dae> {
    view: dae::DaeView<'dae>,
    domain_points: Vec<(dae::DomainId<'dae>, Vec<i64>)>,
}

fn scalar_operand<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
) -> usize {
    if scalar_count(view, expression) == 1 {
        0
    } else {
        scalar
    }
}

/// The capture sources of a conditional program, in owner slot order, with the
/// first slot of each.
#[derive(Default)]
struct MergedCaptures<'dae> {
    sources: Vec<FunctionConditionalCaptureSource<'dae>>,
    bases: HashMap<FunctionConditionalCaptureSource<'dae>, usize>,
    width: usize,
}

impl<'dae> MergedCaptures<'dae> {
    /// The first owner slot of `source`, appending it when new.
    fn base_of(
        &mut self,
        source: FunctionConditionalCaptureSource<'dae>,
        span: Span,
    ) -> Result<usize, LowerError> {
        if let Some(&base) = self.bases.get(&source) {
            return Ok(base);
        }
        let base = self.width;
        self.width = base.checked_add(source.width()).ok_or_else(|| {
            LowerError::contract("function-conditional owner capture ABI overflows", span)
        })?;
        self.bases.insert(source, base);
        self.sources.push(source);
        Ok(base)
    }
}

/// The worklist of one fold scope scan.
#[derive(Default)]
struct FoldScopeScan<'dae> {
    reads: FoldScopeReads<'dae>,
    folds: Vec<dae::FunctionFoldId<'dae>>,
    visited_folds: HashSet<dae::FunctionFoldId<'dae>>,
    pending: Vec<dae::ExprId<'dae>>,
    visited: HashSet<dae::ExprId<'dae>>,
}
/// Interned scalar context frames, shared by every compiler forked from one
/// root so a frame has one identity.
struct ContextTable<'dae> {
    ids: HashMap<ScalarContextFrame<'dae>, u64>,
    frames: HashMap<u64, ScalarContextFrame<'dae>>,
    next: u64,
}

impl Default for ContextTable<'_> {
    fn default() -> Self {
        Self {
            ids: HashMap::new(),
            frames: HashMap::new(),
            next: 1,
        }
    }
}

impl<'dae> ContextTable<'dae> {
    fn intern(&mut self, frame: ScalarContextFrame<'dae>) -> u64 {
        if let Some(&id) = self.ids.get(&frame) {
            return id;
        }
        let id = self.next;
        self.next += 1;
        self.ids.insert(frame.clone(), id);
        self.frames.insert(id, frame);
        id
    }

    fn frame<T>(&self, id: u64, read: impl FnOnce(&ScalarContextFrame<'dae>) -> T) -> Option<T> {
        self.frames.get(&id).map(read)
    }
}
