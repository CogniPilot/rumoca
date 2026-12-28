//! MLS §8.6 `initial algorithm` sections lowered to declarative owners.
//!
//! An initial algorithm runs once, before the trajectory exists, so its exact
//! declarative meaning is the value each written coordinate holds when
//! initialization finishes. This pass replays the section symbolically — one
//! substitution map from written coordinate to the expression that determines
//! it — and hands the result to owners that already exist:
//!
//! * an `assert` becomes a checked assertion owner with every enclosing branch
//!   condition folded into its condition, so a guarded check keeps its guard
//!   instead of becoming unconditional;
//! * a `parameter` declared `fixed = false` becomes a calculated parameter
//!   whose binding is the replayed expression. Its determining expression reads
//!   only parameters and constants. Where every one of those parameters is
//!   itself settled when the parameter set runs, the value the initialization
//!   system would compute and the value the parameter set computes are the same
//!   number — evaluating it at parameter-set time is exact, not an
//!   approximation. A `fixed = false` parameter is *not* settled then: MLS 3.6
//!   §8.6 says such a parameter is "treated as unknown during the
//!   initialization phase" and "the start-value can be used as a guess-value",
//!   so the parameter set only has that guess. A replayed expression that reads
//!   one is still accepted, and `rumoca-phase-solve`'s
//!   `lower::initial_parameters` re-applies its binding as an initialization
//!   update row after the projection that solves the unknown, which is what
//!   makes the value equivalent — the parameter-set number is then the
//!   iteration seed, not the answer;
//! * a discrete-time coordinate becomes an initialization-partition definition
//!   of the value it holds when initialization finishes. MLS §8.6 lets an
//!   initial section determine a discrete-time variable, and the equation
//!   section keeps its own owner for every later instant, so the two are
//!   different partitions rather than two owners of one coordinate;
//! * a scalar state with a free initial value contributes an initialization
//!   residual equating that coordinate to its replayed expression. The value
//!   must be safe to evaluate each time the initialization system needs it.
//!
//! A zero-output call statement to a collected function is replayed the same
//! way once its body is proven to have no effect other than raising
//! assertions: the call is replaced by exactly those assertions, under the
//! same guard, so it reaches the assertion owner above. [`checking_calls`]
//! states that acceptance contract and rejects every call outside it by name.
//!
//! Every other written coordinate keeps a typed rejection: the initialization
//! system has no checked owner that solves for an algebraic, output, or input
//! coordinate from an algorithm.
mod checking_calls;
mod dependent_definitions;
mod element_definitions;
mod loops;
mod relations;

use super::function_definitions::ComprehensionValues;
use super::*;
pub(super) use checking_calls::{
    CheckingCall, checking_call, expand_checking_call, reject_unsupported_checking_call,
};
use dependent_definitions::DependentDefinitions;
use element_definitions::{ElementDefinitions, ElementTarget, element_ordinal};
pub(super) use loops::{has_array_pass, prepare_array_passes};
use relations::{InitialEquationShape, InitialRelation, settle_initial_relations};
use rumoca_core::ExpressionRewriter;

/// Each expression may use the checked values of earlier entries only.
pub(in crate::construction) type InitialDefinitions = flat::VarNameIndexMap<InitialDiscreteValue>;

pub(super) struct InitialAlgorithmAnalysis {
    /// Determining expression of each `fixed = false` parameter the section
    /// assigns, with every earlier assignment already substituted.
    pub(super) parameters: HashMap<VarName, Expression>,
    /// Initialization-instant value of each discrete-time coordinate the
    /// section assigns, with every earlier assignment already substituted.
    pub(super) discrete_values: InitialDefinitions,
    /// Residual-defined initial state values after replay of their assignments.
    pub(super) state_values: HashMap<VarName, ReplayedValue>,
    pub(super) assertions: Vec<flat::AssertEquation>,
}

/// Claim explicit initial-equation definitions of discrete coordinates.
///
/// Flat preserves an equality as `lhs - rhs`; either side may name the
/// coordinate directly or through `pre(m)`. Both spellings determine the one
/// MLS §8.6 initialization value that seeds current and pre storage. The
/// checked DAE constructor remains responsible for type and shape,
/// initialization-settled reads, and unique ownership. Element definitions of
/// a discrete array are claimed together, as one aggregate value, when they
/// determine every element exactly once.
pub(super) fn claim_initial_discrete_equations(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    current: &CurrentEquations<'_>,
    definitions: &mut InitialDefinitions,
) -> Result<HashSet<usize>, ToDaeError> {
    let mut claimed = HashSet::new();
    let mut elements = ElementDefinitions::default();
    let mut pending = DependentDefinitions::default();
    let mut relations = Vec::new();
    for (row, equation) in flat.initial_equations.iter().enumerate() {
        let (target, value) = match initial_discrete_equation(flat, &equation.residual, roles)? {
            Some(InitialEquationShape::Definition(target, value)) => (target, value),
            Some(InitialEquationShape::Relation(lhs, rhs)) => {
                relations.push(InitialRelation {
                    row,
                    lhs,
                    rhs,
                    span: equation.span,
                });
                continue;
            }
            None => continue,
        };
        if !has_only_initial_definition_reads(flat, value, roles, definitions) {
            if let InitialTargetRef::Whole(target) = target {
                pending.record(target, row, value, equation.span);
            }
            continue;
        }
        match target {
            InitialTargetRef::Whole(target) => {
                let definition = InitialDiscreteValue {
                    value: value.clone(),
                    span: equation.span,
                };
                insert_initial_definition(definitions, target, definition)?;
                claimed.insert(row);
            }
            InitialTargetRef::Element(target) => {
                elements.record(target, row, value, equation.span);
            }
        }
    }
    for (target, definition, rows) in elements.complete(flat) {
        insert_initial_definition(definitions, target, definition)?;
        claimed.extend(rows);
    }
    pending.claim_ready(flat, roles, current, definitions, &mut claimed)?;
    if !relations.is_empty() {
        settle_initial_relations(flat, roles, &relations, definitions, &mut claimed)?;
        pending.claim_ready(flat, roles, current, definitions, &mut claimed)?;
    }
    Ok(claimed)
}

/// The materialized initialization families every row of which is a claimed
/// discrete definition: their rows are owned by those definitions, so the
/// family itself contributes no initialization residual.
pub(super) fn claimed_initial_families(
    flat: &flat::Model,
    claimed: &HashSet<usize>,
) -> HashSet<usize> {
    flat.initial_structured_equations
        .iter()
        .enumerate()
        .filter(|(_, family)| {
            let Some(rows) = family.materialized_rows() else {
                return false;
            };
            family.interiors_materialized()
                && !rows.is_empty()
                && rows.into_iter().all(|row| claimed.contains(&row))
        })
        .map(|(index, _)| index)
        .collect()
}

fn insert_initial_definition(
    definitions: &mut InitialDefinitions,
    target: &VarName,
    definition: InitialDiscreteValue,
) -> Result<(), ToDaeError> {
    let span = definition.span;
    if definitions.insert(target.clone(), definition).is_some() {
        return Err(unsupported(
            format!(
                "`{target}` is determined by more than one initial owner; an \
                 initialization-determined coordinate has exactly one determining owner"
            ),
            span,
        ));
    }
    Ok(())
}

/// The coordinate, or the element of a discrete array, an initial equation
/// determines.
enum InitialTargetRef<'flat> {
    Whole(&'flat VarName),
    Element(ElementTarget<'flat>),
}

fn initial_discrete_equation<'flat>(
    flat: &'flat flat::Model,
    residual: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Result<Option<InitialEquationShape<'flat>>, ToDaeError> {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        span,
    } = residual
    else {
        return Ok(None);
    };
    let definition = match (
        initial_discrete_target(flat, lhs, roles),
        initial_discrete_target(flat, rhs, roles),
    ) {
        (Some(target), None) => Some((target, rhs.as_ref())),
        (None, Some(target)) => Some((target, lhs.as_ref())),
        (None, None) => None,
        (Some(InitialTargetRef::Whole(lhs)), Some(InitialTargetRef::Whole(rhs))) => {
            return Ok(Some(InitialEquationShape::Relation(lhs, rhs)));
        }
        (Some(_), Some(_)) => {
            return Err(unsupported(
                "an initial equation relating two unsettled discrete coordinates has no proven \
             initialization evaluation order",
                *span,
            ));
        }
    };
    let Some((target, value)) = definition else {
        return Ok(None);
    };
    Ok(Some(InitialEquationShape::Definition(target, value)))
}

/// Whether a definition reads only values the initialization system settles
/// before it is applied.
///
/// MLS 3.7 §8.6 solves the initial equations together with the model
/// equations, so `pre(m) = f(x)` determines `m` from whatever value the
/// continuous unknowns `x` take in that solution. `time`, parameters, and
/// constants are settled before it; states, algebraics, inputs, and outputs
/// are settled by the projection, after which Solve applies the definition
/// once its read cone is proven not to depend on `m` itself.
///
/// This selects the owner; the checked DAE constructor independently proves
/// the same read set before accepting an [`InitialDiscreteValue`]. Earlier
/// definitions are expression operands here. Lowering reuses their checked
/// values, so no discrete coordinate read enters the DAE definition.
fn has_only_initial_definition_reads(
    flat: &flat::Model,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    definitions: &InitialDefinitions,
) -> bool {
    match expression {
        Expression::FunctionCall { name, .. }
            if flat
                .functions
                .get(name.var_name())
                .is_some_and(|function| !function.body_is_pure()) =>
        {
            return false;
        }
        Expression::BuiltinCall { function, .. } if reads_history_or_clock(*function) => {
            return false;
        }
        Expression::VarRef { name, .. } => {
            let referenced = name.var_name();
            let settled = referenced.as_str() == "time"
                || matches!(
                    roles.get(referenced),
                    Some(
                        PlannedRole::Parameter
                            | PlannedRole::Constant
                            | PlannedRole::EnumerationLiteral
                    )
                );
            let continuous = matches!(
                roles.get(referenced),
                Some(
                    PlannedRole::State
                        | PlannedRole::Algebraic
                        | PlannedRole::Input
                        | PlannedRole::Output
                )
            );
            if !(settled || continuous || definitions.contains_key(referenced)) {
                return false;
            }
        }
        _ => {}
    }
    expression_children(flat, expression)
        .into_iter()
        .all(|child| has_only_initial_definition_reads(flat, child, roles, definitions))
}

/// Operators whose value is a derivative, a left limit, a delayed value, or a
/// clocked quantity rather than a function of the current coordinates.
pub(super) fn reads_history_or_clock(function: BuiltinFunction) -> bool {
    matches!(
        function,
        BuiltinFunction::Der
            | BuiltinFunction::Pre
            | BuiltinFunction::Edge
            | BuiltinFunction::Change
            | BuiltinFunction::Reinit
            | BuiltinFunction::Delay
            | BuiltinFunction::Sample
            | BuiltinFunction::Clock
            | BuiltinFunction::Hold
            | BuiltinFunction::Previous
            | BuiltinFunction::Interval
            | BuiltinFunction::FirstTick
            | BuiltinFunction::SubSample
            | BuiltinFunction::SuperSample
            | BuiltinFunction::ShiftSample
            | BuiltinFunction::BackSample
            | BuiltinFunction::NoClock
            | BuiltinFunction::Terminal
    )
}

fn initial_discrete_target<'flat>(
    flat: &flat::Model,
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<InitialTargetRef<'flat>> {
    let expression = match expression {
        Expression::BuiltinCall {
            function: BuiltinFunction::Pre,
            args,
            ..
        } if args.len() == 1 => &args[0],
        expression => expression,
    };
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return None;
    };
    let name = name.var_name();
    if !matches!(
        roles.get(name),
        Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
    ) {
        return None;
    }
    if subscripts.is_empty() {
        return Some(InitialTargetRef::Whole(name));
    }
    let ordinal = element_ordinal(flat, name, subscripts)?;
    Some(InitialTargetRef::Element(ElementTarget { name, ordinal }))
}

/// One discrete coordinate's initialization-instant value.
pub(in crate::construction) struct InitialDiscreteValue {
    pub(in crate::construction) value: Expression,
    pub(in crate::construction) span: Span,
}

/// The declarative owner one replayed target resolves to.
enum InitialTarget {
    /// MLS §8.6 calculated parameter; the parameter set evaluates it.
    Parameter(Expression),
    /// MLS §8.6 discrete-time initial value; the initialization system owns it.
    Discrete(InitialDiscreteValue),
    /// MLS §8.6 initial state value; an initialization residual determines it.
    State(ReplayedValue),
}

/// Prove the statement grammar of every initial algorithm section.
///
/// This runs before function-shape discovery so an unsupported form is reported
/// as the missing algorithm owner rather than as a consequence of it: Flat
/// renders a statement `assert(...)` as a call to the predefined operator, and
/// a checking call such as `isValidTable(table)` names a callee the Flat
/// function table never registers, so shape discovery would otherwise report
/// `ED008` for an owner that is simply absent.
pub(super) fn reject_unsupported_initial_algorithm_statements(
    flat: &flat::Model,
) -> Result<(), ToDaeError> {
    for algorithm in &flat.initial_algorithms {
        require_span(algorithm.span, "initial algorithm")?;
        reject_unsupported_statements(flat, &algorithm.statements, false)?;
    }
    Ok(())
}

/// `in_loop` defers the target check of an assignment inside a `for` body to
/// the replay, which sees the target with its index bound.
fn reject_unsupported_statements(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    in_loop: bool,
) -> Result<(), ToDaeError> {
    for statement in statements {
        if let Some(assertion) = assertion_call(flat, statement) {
            require_span(assertion.span, "initial algorithm assertion")?;
            continue;
        }
        // A zero-output call to a collected function is a checking call when
        // its body can only raise assertions; that proof is what admits it, so
        // it is taken before the call-statement rejection below.
        if let Some(call) = checking_call(flat, statement) {
            reject_unsupported_checking_call(&call)?;
            continue;
        }
        match statement {
            rumoca_core::Statement::Empty { .. } => {}
            rumoca_core::Statement::Assignment { comp, span, .. } => {
                require_span(*span, "initial algorithm assignment")?;
                if !in_loop && assignment_target(flat, comp).is_none() {
                    return Err(unsupported(
                        "an assignment target must be one whole declared coordinate, \
                         addressed by literal subscripts at most",
                        *span,
                    ));
                }
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                span,
            } => {
                require_span(*span, "initial algorithm if statement")?;
                if cond_blocks.is_empty() {
                    return Err(unsupported(
                        "an if statement must declare at least one guarded block",
                        *span,
                    ));
                }
                for block in cond_blocks {
                    reject_unsupported_statements(flat, &block.stmts, in_loop)?;
                }
                if let Some(statements) = else_block {
                    reject_unsupported_statements(flat, statements, in_loop)?;
                }
            }
            // A `for` unrolls over its evaluated range (see `loops`); its body
            // obeys this same grammar.
            rumoca_core::Statement::For {
                equations, span, ..
            } => {
                require_span(*span, "initial algorithm for statement")?;
                reject_unsupported_statements(flat, equations, true)?;
            }
            rumoca_core::Statement::FunctionCall {
                comp,
                outputs,
                span,
                ..
            } => {
                let callee = comp.as_str();
                let detail = if outputs.iter().all(Option::is_none) {
                    format!(
                        "a call statement to `{callee}` names a callee the Flat function table \
                         does not register, so its body cannot be proven to only raise assertions"
                    )
                } else {
                    format!(
                        "a call statement to `{callee}` binds outputs; the initialization \
                         partition has no owner that solves a coordinate from a call statement"
                    )
                };
                return Err(unsupported(detail, *span));
            }
            _ => {
                let span =
                    required_statement_span(statement, "unsupported initial algorithm statement")?;
                return Err(unsupported(
                    "an initial algorithm is accepted as sequential scalar assignments, `if` \
                     conditionals, `for` loops over evaluable ranges, and `assert` statements; \
                     `while`, `when`, and `reinit` carry implicit memory with no checked \
                     initialization owner",
                    span,
                ));
            }
        }
    }
    Ok(())
}

/// Replay every accepted initial algorithm into its declarative owners.
pub(super) fn analyze_initial_algorithms(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    constants: &EvalContext,
    shapes: &ShapeEnvironment,
) -> Result<InitialAlgorithmAnalysis, ToDaeError> {
    let mut analysis = InitialAlgorithmAnalysis {
        parameters: HashMap::new(),
        discrete_values: InitialDefinitions::default(),
        state_values: HashMap::new(),
        assertions: Vec::new(),
    };
    for algorithm in &flat.initial_algorithms {
        let mut replay = Replay {
            flat,
            constants,
            shapes,
            origin: flat::EquationOrigin::Algorithm {
                component: algorithm.origin.clone(),
            },
            assertions: Vec::new(),
        };
        let mut values = ReplayValues::new();
        replay.statements(&algorithm.statements, None, &mut values)?;
        analysis.assertions.append(&mut replay.assertions);
        for target in sorted_targets(&values) {
            let value = values
                .remove(&target)
                .expect("a replayed target keeps its value");
            let duplicated = match plan_initial_target(flat, roles, states, &target, value)? {
                InitialTarget::Parameter(value) => {
                    analysis.parameters.insert(target.clone(), value).is_some()
                }
                InitialTarget::Discrete(value) => analysis
                    .discrete_values
                    .insert(target.clone(), value)
                    .is_some(),
                InitialTarget::State(value) => analysis
                    .state_values
                    .insert(target.clone(), value)
                    .is_some(),
            };
            if duplicated {
                return Err(unsupported(
                    format!(
                        "`{target}` is determined by more than one initial algorithm; an \
                         initialization-determined coordinate has exactly one determining owner"
                    ),
                    algorithm.span,
                ));
            }
        }
    }
    for assertion in &analysis.assertions {
        validate_expression(flat, &assertion.condition, roles, states)?;
        validate_expression(flat, &assertion.message, roles, states)?;
        if let Some(level) = &assertion.level {
            validate_expression(flat, level, roles, states)?;
        }
    }
    reject_competing_initial_equations(flat, roles, &analysis.parameters)?;
    Ok(analysis)
}

/// Reject a deferred parameter that an initial equation also determines.
///
/// MLS §8.6 gives every unknown exactly one determining owner. An initial
/// equation whose residual reads only parameters and constants is a row the
/// initialization projection solves for the deferred parameters it contains, so
/// such a row and a calculated-parameter binding would both claim the same
/// coordinate — the trajectory would then depend on which owner ran last
/// instead of on the model.
fn reject_competing_initial_equations(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    parameters: &HashMap<VarName, Expression>,
) -> Result<(), ToDaeError> {
    if parameters.is_empty() {
        return Ok(());
    }
    for equation in &flat.initial_equations {
        let mut references = Vec::new();
        equation.residual.collect_var_refs(flat, &mut references);
        if !references.iter().all(|name| {
            matches!(
                roles.get(name),
                Some(
                    PlannedRole::Parameter
                        | PlannedRole::Constant
                        | PlannedRole::EnumerationLiteral
                )
            )
        }) {
            continue;
        }
        if let Some(target) = references
            .iter()
            .find(|name| parameters.contains_key(*name))
        {
            return Err(unsupported(
                format!(
                    "`{target}` is determined by an initial algorithm and by an initial \
                     equation over parameters; one deferred parameter has exactly one \
                     determining owner"
                ),
                equation.span,
            ));
        }
    }
    Ok(())
}

/// Prove that one replayed target has a declarative owner, and say which.
fn plan_initial_target(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    target: &VarName,
    value: ReplayedValue,
) -> Result<InitialTarget, ToDaeError> {
    match roles[target] {
        PlannedRole::Parameter => {
            plan_initial_parameter(flat, roles, states, target, value).map(InitialTarget::Parameter)
        }
        PlannedRole::DiscreteReal | PlannedRole::DiscreteValue => {
            plan_initial_discrete_value(flat, roles, states, target, value)
                .map(InitialTarget::Discrete)
        }
        PlannedRole::State => {
            plan_initial_state_value(flat, roles, states, target, value).map(InitialTarget::State)
        }
        role => Err(unsupported(
            format!(
                "initial algorithm target `{target}` has role {role:?}; the initialization \
                 system owns an algorithm-determined coordinate only as a `parameter` declared \
                 `fixed = false`, a discrete-time coordinate, or a scalar state with a free \
                 initial value. An algebraic, output, or input coordinate is solved from \
                 residual rows rather than assigned"
            ),
            value.span,
        )),
    }
}

fn plan_initial_state_value(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    target: &VarName,
    value: ReplayedValue,
) -> Result<ReplayedValue, ToDaeError> {
    let variable = &flat.variables[target];
    if !variable.dims.is_empty() {
        return Err(unsupported(
            format!(
                "state `{target}` is an array; an initial algorithm needs a scalar state target"
            ),
            value.span,
        ));
    }
    if variable.fixed_uniform() == Some(true) || variable.binding.is_some() {
        return Err(unsupported(
            format!("state `{target}` already has a fixed start or declaration binding"),
            value.span,
        ));
    }
    reject_unsettled_reads(
        flat,
        &value.expression,
        target,
        roles,
        &ComprehensionValues::default(),
    )?;
    validate_expression(flat, &value.expression, roles, states)?;
    Ok(value)
}

/// Prove that one replayed discrete target is a coordinate the initialization
/// system can define.
///
/// MLS §8.6 lets an initial section determine a discrete-time variable's value
/// at the initialization instant. That instant is the one point where `time`
/// is already known and no trajectory exists yet, so the determining
/// expression may read `time`, parameters, and constants — and nothing else,
/// because no other coordinate has a proven value there.
fn plan_initial_discrete_value(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    target: &VarName,
    value: ReplayedValue,
) -> Result<InitialDiscreteValue, ToDaeError> {
    let variable = &flat.variables[target];
    if variable.binding.is_some() {
        return Err(unsupported(
            format!(
                "discrete coordinate `{target}` already has a declaration binding, which defines \
                 it at the initialization instant too, so the initial algorithm would give it a \
                 second determining owner there"
            ),
            value.span,
        ));
    }
    reject_unsettled_reads(
        flat,
        &value.expression,
        target,
        roles,
        &ComprehensionValues::default(),
    )?;
    validate_expression(flat, &value.expression, roles, states)?;
    Ok(InitialDiscreteValue {
        value: value.expression,
        span: value.span,
    })
}

/// Prove that one replayed target is a coordinate the parameter set can own.
fn plan_initial_parameter(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    target: &VarName,
    value: ReplayedValue,
) -> Result<Expression, ToDaeError> {
    let variable = &flat.variables[target];
    // This target is a parameter; its `fixed` is uniform (flatten refuses
    // non-uniform parameter arrays, EF033), so the reduction is exact.
    if variable.fixed_uniform() != Some(false) {
        return Err(unsupported(
            format!(
                "parameter `{target}` is not declared `fixed = false`; MLS §8.6 lets an initial \
                 section determine only a parameter whose declaration defers its value"
            ),
            value.span,
        ));
    }
    if variable.binding.is_some() {
        return Err(unsupported(
            format!(
                "parameter `{target}` already has a declaration binding, so the initial \
                 algorithm would give it a second determining owner"
            ),
            value.span,
        ));
    }
    if !variable.dims.is_empty() {
        return Err(unsupported(
            format!(
                "parameter `{target}` is an array; an array-valued initial algorithm target \
                 requires a vector-equation owner"
            ),
            value.span,
        ));
    }
    reject_runtime_reads(flat, &value.expression, target, roles)?;
    validate_expression(flat, &value.expression, roles, states)?;
    Ok(value.expression)
}

/// The initialization instant settles `time`, parameters, and constants and
/// nothing else, so a discrete initial value may read only those.
///
/// A read of a state, algebraic, output, input, `pre`, or another discrete
/// coordinate has no proven value at that instant: the initialization update
/// rows run before any trajectory exists, and accepting such a read would make
/// the initial value depend on evaluation order rather than on the model.
///
/// An MLS §12.3 impure call is rejected for the same reason from the other
/// side: the runtime applies initialization updates until they stop changing,
/// and a value that answers differently each time it runs has no fixed point
/// to reach.
///
/// That is a fact about the *body*, not about the written prefix, so it is
/// proven with [`rumoca_core::Function::body_is_pure`]: MLS 3.7 §12.3 treats an
/// external function without explicit purity as impure, and such a call settles
/// no better than one that wrote `impure`. Naming it here gives the owner its
/// exact span instead of leaving a later stage to report the same call as an
/// unsupported initialization form.
fn reject_unsettled_reads(
    flat: &flat::Model,
    expression: &Expression,
    target: &VarName,
    roles: &HashMap<VarName, PlannedRole>,
    binders: &ComprehensionValues,
) -> Result<(), ToDaeError> {
    if let Expression::ArrayComprehension {
        expr,
        indices,
        filter: None,
        ..
    } = expression
    {
        for index in indices {
            reject_unsettled_reads(flat, &index.range, target, roles, binders)?;
        }
        return reject_unsettled_reads(flat, expr, target, roles, &binders.nested(indices));
    }
    if let Expression::FunctionCall { name, span, .. } = expression
        && let Some(function) = flat.functions.get(name.var_name())
        && !function.body_is_pure()
    {
        return Err(unsupported(
            format!(
                "`{target}` is determined by a call to the impure function `{}`; the \
                 initialization system may evaluate the replayed value more than once",
                function.name
            ),
            *span,
        ));
    }
    if let Expression::VarRef { name, span, .. } = expression {
        let referenced = name.var_name();
        let settled = referenced.as_str() == "time"
            || binders.contains(name)
            || matches!(
                roles.get(referenced),
                Some(
                    PlannedRole::Parameter
                        | PlannedRole::Constant
                        | PlannedRole::EnumerationLiteral
                )
            );
        if !settled {
            return Err(unsupported(
                format!(
                    "`{target}` is determined from `{referenced}`, which has no proven value at \
                     the initialization instant; an algorithm-determined initial value \
                     reads only `time`, parameters, and constants"
                ),
                *span,
            ));
        }
    }
    for child in expression_children(flat, expression) {
        reject_unsettled_reads(flat, child, target, roles, binders)?;
    }
    Ok(())
}

/// A calculated parameter is evaluated once, before the trajectory exists, so
/// its determining expression may read only parameters and constants.
///
/// `PlannedRole::Parameter` covers a `fixed = false` parameter the
/// initialization projection solves, whose parameter-set number is the MLS 3.6
/// §8.6 `start` *guess* rather than its value. That read is accepted, not
/// rejected: `rumoca-phase-solve`'s `lower::initial_parameters` re-applies this
/// binding as an initialization update row after the solve, so the value the
/// trajectory reads is the solved one. What this check still owns is the
/// boundary against a *coordinate* — a state, algebraic, output, input, or
/// discrete read — which no ordering can settle at parameter time.
fn reject_runtime_reads(
    flat: &flat::Model,
    expression: &Expression,
    target: &VarName,
    roles: &HashMap<VarName, PlannedRole>,
) -> Result<(), ToDaeError> {
    if let Expression::VarRef { name, span, .. } = expression {
        let referenced = name.var_name();
        if !matches!(
            roles.get(referenced),
            Some(PlannedRole::Parameter | PlannedRole::Constant | PlannedRole::EnumerationLiteral)
        ) {
            return Err(unsupported(
                format!(
                    "`{target}` is determined from `{referenced}`, which is not settled when \
                     parameters are computed; an algorithm-determined parameter reads only \
                     parameters and constants"
                ),
                *span,
            ));
        }
    }
    for child in expression_children(flat, expression) {
        reject_runtime_reads(flat, child, target, roles)?;
    }
    Ok(())
}

/// One replayed coordinate value and the statement that last wrote it.
#[derive(Clone)]
pub(in crate::construction) struct ReplayedValue {
    pub(in crate::construction) expression: Expression,
    pub(in crate::construction) span: Span,
}

type ReplayValues = HashMap<VarName, ReplayedValue>;

fn sorted_targets(values: &ReplayValues) -> Vec<VarName> {
    let mut targets = values.keys().cloned().collect::<Vec<_>>();
    targets.sort_by(|left, right| left.as_str().cmp(right.as_str()));
    targets
}

struct Replay<'flat> {
    flat: &'flat flat::Model,
    /// Parameter values and array shapes, so a checking call's loop bounds
    /// resolve to the iterations the model actually has.
    constants: &'flat EvalContext,
    /// Evaluable model values, so a `for` range unrolls only when no
    /// settable parameter bounds it.
    shapes: &'flat ShapeEnvironment,
    origin: flat::EquationOrigin,
    assertions: Vec<flat::AssertEquation>,
}

impl Replay<'_> {
    fn statements(
        &mut self,
        statements: &[rumoca_core::Statement],
        guard: Option<&Expression>,
        values: &mut ReplayValues,
    ) -> Result<(), ToDaeError> {
        for statement in statements {
            self.statement(statement, guard, values)?;
        }
        Ok(())
    }

    fn statement(
        &mut self,
        statement: &rumoca_core::Statement,
        guard: Option<&Expression>,
        values: &mut ReplayValues,
    ) -> Result<(), ToDaeError> {
        if let Some(assertion) = assertion_call(self.flat, statement) {
            let condition = guard_condition(
                guard,
                substitute(assertion.condition, values),
                assertion.span,
            );
            self.assertions.push(flat::AssertEquation::new(
                condition,
                substitute(assertion.message, values),
                assertion.level.map(|level| substitute(level, values)),
                assertion.span,
                self.origin.clone(),
            ));
            return Ok(());
        }
        // A checking call stands for exactly the assertions its body raises,
        // so it is replaced by them and replayed under the same guard. Every
        // enclosing branch condition therefore reaches each one through the
        // owner a guarded check already has.
        if let Some(call) = checking_call(self.flat, statement) {
            let expanded = expand_checking_call(&call, self.constants)?;
            return self.statements(&expanded, guard, values);
        }
        match statement {
            rumoca_core::Statement::Empty { .. } => Ok(()),
            rumoca_core::Statement::Assignment { comp, value, span } => {
                let Some(target) = assignment_target(self.flat, comp) else {
                    return Err(unsupported(
                        format!(
                            "assignment target `{}` is not a declared coordinate",
                            rumoca_core::component_ref_to_base_reference(comp).var_name()
                        ),
                        *span,
                    ));
                };
                let expression = substitute(value, values);
                values.insert(
                    target,
                    ReplayedValue {
                        expression,
                        span: *span,
                    },
                );
                Ok(())
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                span,
            } => self.conditional(cond_blocks, else_block.as_deref(), guard, *span, values),
            rumoca_core::Statement::For {
                indices,
                equations,
                span,
            } => self.unrolled(indices, equations, *span, guard, values),
            _ => unreachable!("the statement grammar is proven before analysis replays it"),
        }
    }

    /// Replay one `if` chain into a conditional value per written coordinate.
    ///
    /// The chain is sequential per MLS §11.5: branch `k` runs when every
    /// earlier condition is false and `c_k` is true. A nested
    /// `Expression::If` encodes exactly that for the merged value, and the
    /// folded guard encodes it for an assertion inside the branch.
    fn conditional(
        &mut self,
        blocks: &[rumoca_core::StatementBlock],
        fallback: Option<&[rumoca_core::Statement]>,
        guard: Option<&Expression>,
        span: Span,
        values: &mut ReplayValues,
    ) -> Result<(), ToDaeError> {
        let entry = values.clone();
        let mut branches = Vec::with_capacity(blocks.len());
        let mut unreached = Vec::with_capacity(blocks.len());
        for block in blocks {
            let condition = substitute(&block.cond, &entry);
            let reached = conjunction(
                unreached
                    .iter()
                    .cloned()
                    .chain([condition.clone()])
                    .collect::<Vec<_>>(),
                span,
            );
            let branch_guard = conjunction(
                guard
                    .cloned()
                    .into_iter()
                    .chain(reached)
                    .collect::<Vec<_>>(),
                span,
            );
            let mut branch = entry.clone();
            self.statements(&block.stmts, branch_guard.as_ref(), &mut branch)?;
            unreached.push(negate(&condition, span));
            branches.push((condition, branch));
        }
        let mut otherwise = entry.clone();
        if let Some(statements) = fallback {
            let reached = conjunction(unreached.clone(), span);
            let branch_guard = conjunction(
                guard
                    .cloned()
                    .into_iter()
                    .chain(reached)
                    .collect::<Vec<_>>(),
                span,
            );
            self.statements(statements, branch_guard.as_ref(), &mut otherwise)?;
        }
        let mut merged = entry.keys().cloned().collect::<HashSet<_>>();
        for branch in branches
            .iter()
            .map(|(_, branch)| branch)
            .chain([&otherwise])
        {
            merged.extend(branch.keys().cloned());
        }
        let mut merged = merged.into_iter().collect::<Vec<_>>();
        merged.sort_by(|left, right| left.as_str().cmp(right.as_str()));
        for target in merged {
            let value = merge_target(&target, &entry, &branches, &otherwise, span)?;
            values.insert(target, value);
        }
        Ok(())
    }
}

fn merge_target(
    target: &VarName,
    entry: &ReplayValues,
    branches: &[(Expression, ReplayValues)],
    otherwise: &ReplayValues,
    span: Span,
) -> Result<ReplayedValue, ToDaeError> {
    let fallback = branch_value(target, otherwise, entry, span)?;
    let mut merged = Vec::with_capacity(branches.len());
    for (condition, branch) in branches {
        let value = branch_value(target, branch, entry, span)?;
        merged.push((condition, &value.expression));
    }
    Ok(
        match conditional_selection(&merged, &fallback.expression, span) {
            Some(expression) => ReplayedValue { expression, span },
            None => fallback.clone(),
        },
    )
}

/// MLS §11.5 first-match order, shared by the section and local checking
/// frames. Keep the fallback's original binding when all paths agree.
fn conditional_selection(
    branches: &[(&Expression, &Expression)],
    fallback: &Expression,
    span: Span,
) -> Option<Expression> {
    if branches
        .iter()
        .all(|(_, value)| rumoca_core::expressions_semantically_equal(value, fallback))
    {
        return None;
    }
    Some(Expression::If {
        branches: branches
            .iter()
            .map(|&(condition, value)| (condition.clone(), value.clone()))
            .collect(),
        else_branch: Box::new(fallback.clone()),
        span,
    })
}

fn branch_value<'a>(
    target: &VarName,
    branch: &'a ReplayValues,
    entry: &'a ReplayValues,
    span: Span,
) -> Result<&'a ReplayedValue, ToDaeError> {
    branch
        .get(target)
        .or_else(|| entry.get(target))
        .ok_or_else(|| {
            unsupported(
                format!(
                    "`{target}` is not defined on every path through the initial algorithm; a \
                     declarative owner needs one value per coordinate"
                ),
                span,
            )
        })
}

pub(super) struct AssertionCall<'statement> {
    pub(super) condition: &'statement Expression,
    pub(super) message: &'statement Expression,
    pub(super) level: Option<&'statement Expression>,
    pub(super) span: Span,
}

/// Recognize MLS §8.3.7 `assert` in both forms Flat produces for a statement.
///
/// A statement `assert(...)` inside an algorithm section reaches Flat as a call
/// to the predefined operator, while an equation-section `assert` reaches it as
/// the dedicated statement. A user function may not shadow the operator here: a
/// callee the Flat function table registers is a user call, not the operator.
pub(super) fn assertion_call<'statement>(
    flat: &flat::Model,
    statement: &'statement rumoca_core::Statement,
) -> Option<AssertionCall<'statement>> {
    match statement {
        rumoca_core::Statement::Assert {
            condition,
            message,
            level,
            span,
        } => Some(AssertionCall {
            condition,
            message,
            level: level.as_deref(),
            span: *span,
        }),
        rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } if outputs.iter().all(Option::is_none) => {
            let name = comp.as_str();
            if comp
                .resolved_function()
                .and_then(|resolved| flat.get_function_instance(resolved.instance_id))
                .is_some()
                || rumoca_core::runtime_flow_action_function_short_name(name) != Some("assert")
            {
                return None;
            }
            let (condition, message, level) = match args.as_slice() {
                [condition, message] => (condition, message, None),
                [condition, message, level] => (condition, message, Some(level)),
                _ => return None,
            };
            Some(AssertionCall {
                condition,
                message,
                level,
                span: *span,
            })
        }
        _ => None,
    }
}

/// What a guarded check asserts: `if guard then condition else true`.
///
/// This is the form flattening gives an `assert` in an `if`-equation branch,
/// so a check in an algorithm branch is checked the same way. The condition
/// is evaluated only while its guard holds: a condition defined only inside
/// its branch (`log(x)` under `x > 0`, `a[i]` under `i <= 2`) is never
/// evaluated outside it, and no relation in it becomes a crossing function.
/// `not guard or condition` states the same truth value but lowers both
/// operands as condition leaves, each evaluated at every step.
pub(super) fn guard_condition(
    guard: Option<&Expression>,
    condition: Expression,
    span: Span,
) -> Expression {
    match guard {
        None => condition,
        Some(guard) => Expression::If {
            branches: vec![(guard.clone(), condition)],
            else_branch: Box::new(Expression::Literal {
                value: Literal::Boolean(true),
                span,
            }),
            span,
        },
    }
}

pub(super) fn conjunction(terms: Vec<Expression>, span: Span) -> Option<Expression> {
    terms.into_iter().reduce(|lhs, rhs| Expression::Binary {
        op: OpBinary::And,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span,
    })
}

pub(super) fn negate(condition: &Expression, span: Span) -> Expression {
    Expression::Unary {
        op: OpUnary::Not,
        rhs: Box::new(condition.clone()),
        span,
    }
}

fn unsupported(detail: impl Into<String>, span: Span) -> ToDaeError {
    ToDaeError::unsupported_algorithm("initial", detail, span)
}

/// The one declared scalar coordinate an assignment target names.
///
/// Flat declares each element of a component array as its own coordinate
/// (`s[1].count`), so a target whose subscripts are all literal indices names
/// exactly that coordinate; a computed subscript or an element of an array
/// coordinate names no whole declared coordinate.
fn assignment_target(
    flat: &flat::Model,
    comp: &rumoca_core::ComponentReference,
) -> Option<VarName> {
    let mut rendered = String::new();
    for (position, part) in comp.parts().iter().enumerate() {
        if position > 0 {
            rendered.push('.');
        }
        rendered.push_str(&part.ident);
        if part.subs.is_empty() {
            continue;
        }
        let indices = part
            .subs
            .iter()
            .map(|subscript| match subscript {
                Subscript::Index { value, .. } => Some(value.to_string()),
                Subscript::Expr { expr, .. } => match expr.as_ref() {
                    Expression::Literal {
                        value: rumoca_core::Literal::Integer(value),
                        ..
                    } => Some(value.to_string()),
                    _ => None,
                },
                Subscript::Colon { .. } => None,
            })
            .collect::<Option<Vec<_>>>()?;
        rendered.push('[');
        rendered.push_str(&indices.join(","));
        rendered.push(']');
    }
    let target = VarName::new(&rendered);
    flat.variables.contains_key(&target).then_some(target)
}

/// Substitute every coordinate the section has already written.
struct Substitution<'values> {
    values: &'values ReplayValues,
    binders: ComprehensionValues,
}

impl ExpressionRewriter for Substitution<'_> {
    fn walk_array_comprehension_expression(
        &mut self,
        expr: &Expression,
        indices: &[rumoca_core::ComprehensionIndex],
        filter: Option<&Expression>,
        span: Span,
    ) -> Expression {
        let mut body = Substitution {
            values: self.values,
            binders: self.binders.nested(indices),
        };
        Expression::ArrayComprehension {
            expr: Box::new(body.rewrite_expression(expr)),
            indices: self.rewrite_comprehension_indices(indices),
            filter: filter.map(|filter| Box::new(body.rewrite_expression(filter))),
            span,
        }
    }

    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_var_ref_expression(
        &mut self,
        name: &rumoca_core::Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        if subscripts.is_empty()
            && !self.binders.contains(name)
            && let Some(value) = self.values.get(name.var_name())
        {
            return value.expression.clone();
        }
        Expression::VarRef {
            name: name.clone(),
            subscripts: self.rewrite_subscripts(subscripts),
            span,
        }
    }
}

fn substitute(expression: &Expression, values: &ReplayValues) -> Expression {
    if values.is_empty() {
        return expression.clone();
    }
    Substitution {
        values,
        binders: ComprehensionValues::default(),
    }
    .rewrite_expression(expression)
}
