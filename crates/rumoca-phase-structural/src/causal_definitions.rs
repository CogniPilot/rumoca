//! Proof that a subset of scalar/array residual owners are acyclic algebraic
//! definitions.
//!
//! A candidate must have the exact checked form `target - value = 0` or
//! `value - target = 0`, with one whole algebraic coordinate on exactly one
//! side. Ambiguous aliases, duplicate targets, self-dependencies, structured
//! families, and cycles remain residual owners.

pub(crate) mod families;
#[cfg(test)]
mod indexed_alias_tests;
mod order;
mod scalar_definitions;
mod seeds;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use rumoca_ir_dae as dae;

use crate::residual_normalization::equation_sides;
use scalar_definitions::{append_indexed_aliases, derive_scalar_definitions, scalar_algebraic};
pub use seeds::{CausalSeed, causal_seeds};

/// Immutable elimination evidence tied to one branded DAE view.
pub struct CausalDefinitions<'dae> {
    definitions: HashMap<u32, dae::ExprId<'dae>>,
    scalar_definitions: HashMap<(u32, u32), dae::ExprId<'dae>>,
    fully_scalar_defined: HashSet<u32>,
    event_held: HashSet<u32>,
    consumed_equations: HashSet<u32>,
    consumed_discrete_real_equations: HashSet<u32>,
    consumed_families: HashSet<u32>,
    order: Vec<dae::AlgebraicId<'dae>>,
    remaining_owners: usize,
}

#[cfg(test)]
thread_local! {
    /// Test-only count of whole-view causal derivations.
    pub(crate) static CAUSAL_DERIVATIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

impl<'dae> CausalDefinitions<'dae> {
    pub fn derive(view: dae::DaeView<'dae>) -> Self {
        #[cfg(test)]
        CAUSAL_DERIVATIONS.with(|count| count.set(count.get() + 1));
        let (candidates, total_owners) = collect_definition_candidates(view);
        let buffered = view
            .roots()
            .filter_map(|(_, root)| view.relation(root.relation()))
            .map(|relation| relation.expression().index())
            .collect::<HashSet<_>>();
        let CausalOrder {
            emitted,
            order,
            closed,
            mut event_held,
        } = acyclic_target_order(view, &candidates, &buffered);

        let definitions: HashMap<_, _> = candidates
            .iter()
            .filter(|(_, target, _)| emitted.contains(&target.index()))
            .map(|(_, target, value)| (target.index(), *value))
            .collect();
        let mut consumed_equations = candidates
            .iter()
            .filter(|(_, target, _)| emitted.contains(&target.index()))
            .filter_map(|(owner, _, _)| match owner {
                DefinitionOwner::Residual(equation) => Some(*equation),
                DefinitionOwner::Structured(_) | DefinitionOwner::DiscreteReal(_) => None,
            })
            .collect::<HashSet<_>>();
        let consumed_discrete_real_equations = candidates
            .iter()
            .filter(|(_, target, _)| emitted.contains(&target.index()))
            .filter_map(|(owner, _, _)| match owner {
                DefinitionOwner::DiscreteReal(equation) => Some(*equation),
                DefinitionOwner::Residual(_) | DefinitionOwner::Structured(_) => None,
            })
            .collect::<HashSet<_>>();
        let consumed_families = candidates
            .iter()
            .filter(|(_, target, _)| emitted.contains(&target.index()))
            .filter_map(|(owner, _, _)| match owner {
                DefinitionOwner::Structured(family) => Some(*family),
                DefinitionOwner::Residual(_) | DefinitionOwner::DiscreteReal(_) => None,
            })
            .collect::<HashSet<_>>();
        let (scalar_definitions, fully_scalar_defined, scalar_equations, scalar_event_held) =
            derive_scalar_definitions(
                view,
                &definitions,
                &closed,
                &event_held,
                &buffered,
                &consumed_equations,
            );
        event_held.extend(scalar_event_held);
        consumed_equations.extend(scalar_equations);
        Self {
            definitions,
            scalar_definitions,
            fully_scalar_defined,
            event_held,
            remaining_owners: total_owners - consumed_equations.len() - consumed_families.len(),
            consumed_equations,
            consumed_discrete_real_equations,
            consumed_families,
            order,
        }
    }

    pub fn definition(&self, variable: dae::AlgebraicId<'dae>) -> Option<dae::ExprId<'dae>> {
        self.definitions.get(&variable.index()).copied()
    }

    pub fn definition_for_variable(
        &self,
        variable: dae::VariableId<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        self.definitions.get(&variable.index()).copied()
    }

    /// Exact scalar boundary definition for one array coordinate.
    pub fn scalar_definition_for_variable(
        &self,
        variable: dae::VariableId<'dae>,
        scalar: u32,
    ) -> Option<dae::ExprId<'dae>> {
        self.scalar_definitions
            .get(&(variable.index(), scalar))
            .copied()
    }

    /// Whether every scalar of this aggregate has one non-cyclic definition.
    pub fn fully_defines_variable(&self, variable: dae::VariableId<'dae>) -> bool {
        self.fully_scalar_defined.contains(&variable.index())
    }

    /// Whether this complete algebraic/output declaration is constant between
    /// event instants under the same causal-definition proof.
    pub fn event_holds_variable(&self, variable: dae::VariableId<'dae>) -> bool {
        self.event_held.contains(&variable.index())
    }

    pub fn consumes(&self, equation: dae::ContinuousEquationId<'dae>) -> bool {
        self.consumed_equations.contains(&equation.index())
    }

    /// Whether an exact generated connection row was proved to define an
    /// algebraic coordinate from a discrete Real coordinate.
    pub fn consumes_discrete_real_equation(&self, index: usize) -> bool {
        u32::try_from(index)
            .is_ok_and(|index| self.consumed_discrete_real_equations.contains(&index))
    }

    pub fn consumes_family(&self, family: dae::ContinuousFamilyId<'dae>) -> bool {
        self.consumed_families.contains(&family.index())
    }

    pub fn order(&self) -> &[dae::AlgebraicId<'dae>] {
        &self.order
    }

    /// Every defining expression, scalar boundary definitions included, in
    /// variable then scalar order: everything a consumer that lowers these
    /// definitions can read.
    pub fn defining_expressions(&self) -> Vec<dae::ExprId<'dae>> {
        let mut keyed = self
            .definitions
            .iter()
            .map(|(variable, expression)| ((*variable, None), *expression))
            .chain(
                self.scalar_definitions
                    .iter()
                    .map(|((variable, scalar), expression)| {
                        ((*variable, Some(*scalar)), *expression)
                    }),
            )
            .collect::<Vec<_>>();
        keyed.sort_unstable_by_key(|(key, _)| *key);
        keyed
            .into_iter()
            .map(|(_, expression)| expression)
            .collect()
    }

    pub const fn remaining_owner_count(&self) -> usize {
        self.remaining_owners
    }
}

fn definition_owner_residual<'dae>(
    view: dae::DaeView<'dae>,
    owner: dae::ContinuousOwnerView<'dae>,
) -> Option<(DefinitionOwner, dae::ExprId<'dae>)> {
    match owner {
        dae::ContinuousOwnerView::Residual { id, equation } => {
            Some((DefinitionOwner::Residual(id.index()), equation.residual()))
        }
        dae::ContinuousOwnerView::Structured { id, family } => {
            exact_row_major_family_body(view, family)
                .map(|residual| (DefinitionOwner::Structured(id.index()), residual))
        }
    }
}

#[derive(Clone, Copy)]
enum DefinitionOwner {
    Residual(u32),
    Structured(u32),
    DiscreteReal(u32),
}

type DefinitionCandidate<'dae> = (DefinitionOwner, dae::AlgebraicId<'dae>, dae::ExprId<'dae>);

type AliasCandidate<'dae> = (
    DefinitionOwner,
    (
        dae::AlgebraicId<'dae>,
        dae::ExprId<'dae>,
        dae::AlgebraicId<'dae>,
        dae::ExprId<'dae>,
    ),
);

fn collect_definition_candidates<'dae>(
    view: dae::DaeView<'dae>,
) -> (Vec<DefinitionCandidate<'dae>>, usize) {
    let mut candidates = Vec::new();
    let mut aliases = Vec::new();
    let mut indexed_aliases = Vec::new();
    let mut target_counts = HashMap::<u32, usize>::default();
    let mut total_owners = 0usize;
    for continuous in view.continuous_owners() {
        total_owners += 1;
        let Some((owner, residual)) = definition_owner_residual(view, continuous) else {
            continue;
        };
        if let Some(alias) = direct_alias(view, residual) {
            aliases.push((owner, alias));
            continue;
        }
        let Some((target, value)) = direct_definition(view, residual) else {
            continue;
        };
        if expression_references(view, value, target) {
            continue;
        }
        if scalar_algebraic(view, value).is_some() {
            indexed_aliases.push((owner, target, value));
            continue;
        }
        *target_counts.entry(target.index()).or_default() += 1;
        candidates.push((owner, target, value));
    }
    append_discrete_connection_candidates(view, &mut candidates, &mut target_counts);
    candidates.retain(|(_, target, _)| target_counts[&target.index()] == 1);
    append_oriented_aliases(&mut candidates, aliases);
    append_indexed_aliases(&mut candidates, indexed_aliases);
    (candidates, total_owners)
}

fn append_discrete_connection_candidates<'dae>(
    view: dae::DaeView<'dae>,
    candidates: &mut Vec<DefinitionCandidate<'dae>>,
    target_counts: &mut HashMap<u32, usize>,
) {
    for index in 0..view.discrete_real_equation_count() {
        let equation = view
            .discrete_real_equation(index)
            .expect("dense checked discrete Real equation resolves");
        let Some((target, value)) = discrete_connection_definition(view, equation) else {
            continue;
        };
        *target_counts.entry(target.index()).or_default() += 1;
        candidates.push((DefinitionOwner::DiscreteReal(index as u32), target, value));
    }
}

struct CausalOrder<'dae> {
    emitted: HashSet<u32>,
    order: Vec<dae::AlgebraicId<'dae>>,
    closed: HashSet<u32>,
    event_held: HashSet<u32>,
}

fn acyclic_target_order<'dae>(
    view: dae::DaeView<'dae>,
    candidates: &[DefinitionCandidate<'dae>],
    buffered: &HashSet<u32>,
) -> CausalOrder<'dae> {
    let dependencies = candidates
        .iter()
        .map(|(_, target, value)| (target.index(), expression_dependencies(view, *value)))
        .collect::<HashMap<_, _>>();
    let mut emitted = HashSet::default();
    let mut closed = HashSet::default();
    let mut event_held = HashSet::default();
    let mut order = Vec::with_capacity(candidates.len());
    for position in order::candidate_order(candidates, &dependencies) {
        let (_, target, value) = &candidates[position];
        let target_dependencies = &dependencies[&target.index()];
        // Topological emission permits externally solved algebraics. Only a
        // transitively closed definition can safely seed component coverage.
        if target_dependencies
            .algebraic
            .iter()
            .all(|dependency| closed.contains(dependency))
        {
            closed.insert(target.index());
        }
        if target_dependencies.event_held(view, *value, &event_held, buffered) {
            event_held.insert(target.index());
        }
        emitted.insert(target.index());
        order.push(*target);
    }
    CausalOrder {
        emitted,
        order,
        closed,
        event_held,
    }
}

#[derive(Default)]
struct ExpressionDependencies {
    algebraic: HashSet<u32>,
    has_continuous_source: bool,
    reads_time: bool,
}

impl ExpressionDependencies {
    fn event_held<'dae>(
        &self,
        view: dae::DaeView<'dae>,
        value: dae::ExprId<'dae>,
        held: &HashSet<u32>,
        buffered: &HashSet<u32>,
    ) -> bool {
        if self.has_continuous_source || !self.algebraic.is_subset(held) {
            return false;
        }
        if !self.reads_time || buffered.is_empty() {
            return !self.reads_time;
        }
        // A root's buffered truth can change only at an event (MLS §8.5).
        // Cut these edges only in the time proof. Causality and coverage
        // still see every algebraic dependency of the relation.
        let mut unbuffered = false;
        dae::for_each_expression_pruned(view, value, |id, node| {
            unbuffered |= matches!(
                node.operation(),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Time)
            );
            !unbuffered && !buffered.contains(&id.index())
        });
        !unbuffered
    }
}

fn expression_dependencies<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> ExpressionDependencies {
    let mut dependencies = ExpressionDependencies::default();
    rumoca_eval_dae::for_each_selected_value_expression(view, expression, |_, node| {
        match node.operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
                dependencies.algebraic.insert(variable.index());
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Time) => {
                dependencies.reads_time = true;
            }
            dae::ExpressionOperation::Coordinate(coordinate) => {
                dependencies.has_continuous_source |=
                    coordinate_has_continuous_time(view, coordinate);
            }
            dae::ExpressionOperation::Call { function, .. } => {
                dependencies.has_continuous_source |=
                    !view.function(function).is_some_and(|function| {
                        function
                            .external()
                            .is_none_or(|external| external.purity().is_pure())
                    });
            }
            _ => {}
        }
    });
    dependencies
}

fn coordinate_has_continuous_time<'dae>(
    view: dae::DaeView<'dae>,
    coordinate: dae::CoordinateView<'dae>,
) -> bool {
    match coordinate {
        dae::CoordinateView::Parameter(_)
        | dae::CoordinateView::Algebraic(_)
        | dae::CoordinateView::DiscreteReal(_)
        | dae::CoordinateView::DiscreteValue(_)
        | dae::CoordinateView::PreDiscreteReal(_)
        | dae::CoordinateView::PreDiscreteValue(_)
        | dae::CoordinateView::PreState(_)
        | dae::CoordinateView::PreAlgebraic(_)
        | dae::CoordinateView::ClockInterval(_)
        | dae::CoordinateView::Condition(_)
        | dae::CoordinateView::Previous(_)
        | dae::CoordinateView::Terminal(_)
        | dae::CoordinateView::Binder(_) => false,
        dae::CoordinateView::Input(variable) => view
            .variable(dae::VariableId::from(variable))
            .is_none_or(|variable| variable.variability() > dae::ExpressionVariability::Discrete),
        dae::CoordinateView::State(_)
        | dae::CoordinateView::Derivative(_)
        | dae::CoordinateView::Time
        | dae::CoordinateView::Delay(_)
        | dae::CoordinateView::FunctionParameter(_) => true,
    }
}

pub(crate) fn exact_row_major_family_body<'dae>(
    view: dae::DaeView<'dae>,
    family: dae::StructuredFamilyView<'dae>,
) -> Option<dae::ExprId<'dae>> {
    if family.scalar_view() != rumoca_core::ComprehensionScalarView::RowMajorProjection {
        return None;
    }
    let mut bodies = family.bodies().iter();
    let body = bodies.next()?;
    if bodies.next().is_some() || view.expression(body)?.binder_domain().is_some() {
        return None;
    }
    Some(body)
}

/// Orient exact `x - y = 0` aliases only while constructing a unique target
/// graph. Existing definitions seed the direction; an unseeded component gets
/// one deterministic root, and the later dependency proof rejects cycles.
fn append_oriented_aliases<'dae>(
    candidates: &mut Vec<DefinitionCandidate<'dae>>,
    mut aliases: Vec<AliasCandidate<'dae>>,
) {
    let mut claimed = candidates
        .iter()
        .map(|(_, target, _)| target.index())
        .collect::<HashSet<_>>();
    while !aliases.is_empty() {
        let oriented = aliases.iter().position(|(_, (lhs, _, rhs, _))| {
            claimed.contains(&lhs.index()) != claimed.contains(&rhs.index())
        });
        let index = oriented.unwrap_or_else(|| {
            aliases
                .iter()
                .position(|(_, (lhs, _, rhs, _))| {
                    !claimed.contains(&lhs.index()) && !claimed.contains(&rhs.index())
                })
                .unwrap_or(0)
        });
        let (equation, (lhs, lhs_expression, rhs, rhs_expression)) = aliases.swap_remove(index);
        let lhs_claimed = claimed.contains(&lhs.index());
        let rhs_claimed = claimed.contains(&rhs.index());
        let candidate = match (lhs_claimed, rhs_claimed) {
            (true, false) => Some((equation, rhs, lhs_expression)),
            (false, true) | (false, false) => Some((equation, lhs, rhs_expression)),
            (true, true) => None,
        };
        if let Some(candidate) = candidate {
            claimed.insert(candidate.1.index());
            candidates.push(candidate);
        }
    }
}

/// Recover the causal direction of one exact connection between a discrete
/// Real producer and an algebraic connector coordinate.
///
/// The canonical DAE retains the equality as a B.1b residual because it
/// contains `z`. Generated connection provenance proves that the row itself
/// does not own the sampled update, while the coordinate kinds prove the only
/// executable direction: the algebraic connector reads the discrete value.
fn discrete_connection_definition<'dae>(
    view: dae::DaeView<'dae>,
    equation: dae::DiscreteRealEquationView<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, dae::ExprId<'dae>)> {
    if equation.activation() != dae::DiscreteRealActivation::Always
        || equation.provenance().origin()
            != dae::DaeProvenanceOrigin::Generated(dae::DaeGeneration::ConnectionEquation)
    {
        return None;
    }
    let (lhs, rhs) = equation_sides(view, equation.residual())?;
    match (
        whole_algebraic(view, lhs),
        whole_discrete_real(view, rhs),
        whole_discrete_real(view, lhs),
        whole_algebraic(view, rhs),
    ) {
        (Some(target), Some(_), _, _) => compatible_definition(view, target, rhs),
        (_, _, Some(_), Some(target)) => compatible_definition(view, target, lhs),
        _ => None,
    }
}

pub(crate) fn direct_definition<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, dae::ExprId<'dae>)> {
    let (lhs, rhs) = equation_sides(view, residual)?;
    match (whole_algebraic(view, lhs), whole_algebraic(view, rhs)) {
        (Some(target), None) => compatible_definition(view, target, rhs),
        (None, Some(target)) => compatible_definition(view, target, lhs),
        (None, None) | (Some(_), Some(_)) => None,
    }
}

fn direct_alias<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
) -> Option<(
    dae::AlgebraicId<'dae>,
    dae::ExprId<'dae>,
    dae::AlgebraicId<'dae>,
    dae::ExprId<'dae>,
)> {
    let (lhs, rhs) = equation_sides(view, residual)?;
    let lhs_target = whole_algebraic(view, lhs)?;
    let rhs_target = whole_algebraic(view, rhs)?;
    (lhs_target != rhs_target).then_some((lhs_target, lhs, rhs_target, rhs))
}

fn compatible_definition<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::AlgebraicId<'dae>,
    value: dae::ExprId<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, dae::ExprId<'dae>)> {
    let variable = view.variable(dae::VariableId::from(target))?;
    let expression = view.expression(value)?;
    variable
        .value_type()
        .accepts_value_type(expression.value_type())
        .then_some((target, value))
}

fn whole_algebraic<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<dae::AlgebraicId<'dae>> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
            Some(variable)
        }
        _ => None,
    }
}

fn whole_discrete_real<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<dae::DiscreteRealId<'dae>> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::DiscreteReal(variable)) => {
            Some(variable)
        }
        _ => None,
    }
}

fn expression_references<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    target: dae::AlgebraicId<'dae>,
) -> bool {
    let mut found = false;
    rumoca_eval_dae::for_each_selected_value_expression(view, expression, |_, node| {
        found |= matches!(
            node.operation(),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable))
                if variable.index() == target.index()
        );
    });
    found
}

#[cfg(test)]
mod tests {
    use rumoca_core::{
        SourceMap, Span, StructuredIndexBinder, StructuredIndexDomain, TypeId, VarName,
    };

    use super::*;

    #[derive(Clone, Copy)]
    enum Fixture {
        Direct,
        AliasChain,
        Duplicate,
        Cycle,
    }

    fn fixture_residuals<'dae>(
        expressions: &mut dae::Expressions<'_, 'dae>,
        fixture: Fixture,
        x: dae::AlgebraicId<'dae>,
        y: dae::AlgebraicId<'dae>,
        provenance: dae::DaeProvenance,
    ) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
        let x_value = expressions
            .at(provenance)
            .coordinate(dae::CoordinateInput::Algebraic(x))?;
        let y_value = expressions
            .at(provenance)
            .coordinate(dae::CoordinateInput::Algebraic(y))?;
        let one = expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Real(1.0))?;
        let two = expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Real(2.0))?;
        match fixture {
            Fixture::Direct => Ok(vec![expressions.at(provenance).binary(
                dae::BinaryOperator::Subtract,
                x_value,
                one,
            )?]),
            Fixture::AliasChain => Ok(vec![
                expressions
                    .at(provenance)
                    .binary(dae::BinaryOperator::Subtract, x_value, one)?,
                expressions.at(provenance).binary(
                    dae::BinaryOperator::Subtract,
                    y_value,
                    x_value,
                )?,
            ]),
            Fixture::Duplicate => Ok(vec![
                expressions
                    .at(provenance)
                    .binary(dae::BinaryOperator::Subtract, x_value, one)?,
                expressions
                    .at(provenance)
                    .binary(dae::BinaryOperator::Subtract, x_value, two)?,
            ]),
            Fixture::Cycle => cyclic_residuals(expressions, x_value, y_value, one, provenance),
        }
    }

    fn cyclic_residuals<'dae>(
        expressions: &mut dae::Expressions<'_, 'dae>,
        x: dae::ExprId<'dae>,
        y: dae::ExprId<'dae>,
        one: dae::ExprId<'dae>,
        provenance: dae::DaeProvenance,
    ) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
        let y_plus_one = expressions
            .at(provenance)
            .binary(dae::BinaryOperator::Add, y, one)?;
        let x_plus_one = expressions
            .at(provenance)
            .binary(dae::BinaryOperator::Add, x, one)?;
        Ok(vec![
            expressions
                .at(provenance)
                .binary(dae::BinaryOperator::Subtract, x, y_plus_one)?,
            expressions
                .at(provenance)
                .binary(dae::BinaryOperator::Subtract, y, x_plus_one)?,
        ])
    }

    fn add_residuals<'dae>(
        continuous: &mut dae::ContinuousEquations<'_, 'dae>,
        residuals: Vec<dae::ExprId<'dae>>,
        provenance: dae::DaeProvenance,
    ) -> Result<(), dae::DaeConstructionError> {
        for residual in residuals {
            continuous.equation(provenance, |equation| equation.residual(residual))?;
        }
        Ok(())
    }

    fn add_discrete_real_residual<'dae>(
        discrete: &mut dae::DiscreteEquations<'_, 'dae>,
        residual: dae::ExprId<'dae>,
        provenance: dae::DaeProvenance,
    ) -> Result<(), dae::DaeConstructionError> {
        discrete
            .real_equation(provenance, |equation| equation.residual(residual))
            .map(|_| ())
    }

    fn add_continuous_residual<'dae>(
        continuous: &mut dae::ContinuousEquations<'_, 'dae>,
        residual: dae::ExprId<'dae>,
        provenance: dae::DaeProvenance,
    ) -> Result<(), dae::DaeConstructionError> {
        continuous.equation(provenance, |equation| equation.residual(residual))?;
        Ok(())
    }

    fn model(fixture: Fixture) -> dae::Dae {
        let mut sources = SourceMap::new();
        let text = "Real x; Real y; equation definitions;";
        let source = sources.add("definitions.mo", text);
        let span = Span::from_offsets(source, 0, text.len());
        let provenance = dae::DaeProvenance::source(span).unwrap();
        dae::Dae::construct(sources, |dae| {
            let real = dae.types(|types| {
                types.intern(
                    TypeId::new(0),
                    dae::ValueType::scalar(dae::ScalarType::Real),
                    provenance,
                )
            })?;
            let (x, y) = dae.variables(|variables| {
                Ok((
                    variables.algebraic(
                        VarName::new("x"),
                        real,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                    variables.algebraic(
                        VarName::new("y"),
                        real,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                ))
            })?;
            let residuals = dae.expressions(|expressions| {
                fixture_residuals(expressions, fixture, x, y, provenance)
            })?;
            dae.continuous(|continuous| add_residuals(continuous, residuals, provenance))
        })
        .unwrap()
    }

    fn indexed_array_model(complete: bool) -> dae::Dae {
        let mut sources = SourceMap::new();
        let text = "input Real u[2]; Real x[2]; equation x[1] = u[1]; x[2] = u[2];";
        let source = sources.add("indexed-definitions.mo", text);
        let span = Span::from_offsets(source, 0, text.len());
        let provenance = dae::DaeProvenance::source(span).unwrap();
        let coordinate_count = i64::from(complete) + 1;
        dae::Dae::construct(sources, |dae| {
            let array = dae.types(|types| {
                types.intern(
                    TypeId::new(0),
                    dae::ValueType::array(dae::ScalarType::Real, [2]),
                    provenance,
                )
            })?;
            let (u, x) = dae.variables(|variables| {
                Ok((
                    variables.input(
                        VarName::new("u"),
                        array,
                        dae::InputVariability::Continuous,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                    variables.algebraic(
                        VarName::new("x"),
                        array,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                ))
            })?;
            let residuals = dae.expressions(|expressions| {
                let u = expressions
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Input(u))?;
                let x = expressions
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Algebraic(x))?;
                (1..=coordinate_count)
                    .map(|coordinate| indexed_residual(expressions, x, u, coordinate, provenance))
                    .collect::<Result<Vec<_>, _>>()
            })?;
            dae.continuous(|continuous| add_residuals(continuous, residuals, provenance))
        })
        .unwrap()
    }

    fn structured_array_model() -> dae::Dae {
        let mut sources = SourceMap::new();
        let text = "input Real u[2]; Real x[2]; equation x = u;";
        let source = sources.add("structured-definitions.mo", text);
        let span = Span::from_offsets(source, 0, text.len());
        let provenance = dae::DaeProvenance::source(span).unwrap();
        dae::Dae::construct(sources, |dae| {
            let array = dae.types(|types| {
                types.intern(
                    TypeId::new(0),
                    dae::ValueType::array(dae::ScalarType::Real, [2]),
                    provenance,
                )
            })?;
            let domain = dae.domains(|domains| {
                domains.structured(
                    StructuredIndexDomain {
                        binders: vec![StructuredIndexBinder {
                            provenance: rumoca_core::IndexBinderProvenance::Generated,
                            id: 0,
                            display_name: "i".to_owned(),
                            lower: 1,
                            upper: 2,
                            step: 1,
                        }],
                    },
                    provenance,
                )
            })?;
            let (u, x) = dae.variables(|variables| {
                Ok((
                    variables.input(
                        VarName::new("u"),
                        array,
                        dae::InputVariability::Continuous,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                    variables.algebraic(
                        VarName::new("x"),
                        array,
                        provenance,
                        dae::VariableAttributes::default(),
                    )?,
                ))
            })?;
            let residual = dae.expressions(|expressions| {
                let u = expressions
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Input(u))?;
                let x = expressions
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Algebraic(x))?;
                expressions
                    .at(provenance)
                    .binary(dae::BinaryOperator::Subtract, x, u)
            })?;
            dae.continuous(|continuous| {
                continuous.structured_family(
                    provenance,
                    domain,
                    rumoca_core::ComprehensionScalarView::RowMajorProjection,
                    |family| family.body(residual),
                )?;
                Ok(())
            })
        })
        .unwrap()
    }

    fn mixed_discrete_connection_model() -> dae::Dae {
        let mut sources = SourceMap::new();
        let text = "discrete Real z; Real connectorValue; Real outputValue;";
        let source = sources.add("discrete-connection.mo", text);
        let span = Span::from_offsets(source, 0, text.len());
        let source_provenance = dae::DaeProvenance::source(span).unwrap();
        let connection_provenance =
            dae::DaeProvenance::generated(dae::DaeGeneration::ConnectionEquation, span).unwrap();
        dae::Dae::construct(sources, |dae| {
            let real = dae.types(|types| {
                types.intern(
                    TypeId::new(0),
                    dae::ValueType::scalar(dae::ScalarType::Real),
                    source_provenance,
                )
            })?;
            let (z, connector_value, output_value) = dae.variables(|variables| {
                Ok((
                    variables.discrete_real(
                        VarName::new("z"),
                        real,
                        source_provenance,
                        dae::VariableAttributes::default(),
                    )?,
                    variables.algebraic(
                        VarName::new("connectorValue"),
                        real,
                        source_provenance,
                        dae::VariableAttributes::default(),
                    )?,
                    variables.algebraic(
                        VarName::new("outputValue"),
                        real,
                        source_provenance,
                        dae::VariableAttributes::default(),
                    )?,
                ))
            })?;
            let (connection, output_alias) = dae.expressions(|expressions| {
                let z_value = expressions
                    .at(connection_provenance)
                    .coordinate(dae::CoordinateInput::DiscreteReal(z))?;
                let connector = expressions
                    .at(connection_provenance)
                    .coordinate(dae::CoordinateInput::Algebraic(connector_value))?;
                let output = expressions
                    .at(source_provenance)
                    .coordinate(dae::CoordinateInput::Algebraic(output_value))?;
                let connection = expressions.at(connection_provenance).binary(
                    dae::BinaryOperator::Subtract,
                    z_value,
                    connector,
                )?;
                let output_alias = expressions.at(source_provenance).binary(
                    dae::BinaryOperator::Subtract,
                    connector,
                    output,
                )?;
                Ok((connection, output_alias))
            })?;
            dae.discrete(|discrete| {
                add_discrete_real_residual(discrete, connection, connection_provenance)
            })?;
            dae.continuous(|continuous| {
                add_continuous_residual(continuous, output_alias, source_provenance)
            })
        })
        .unwrap()
    }

    fn indexed_residual<'dae>(
        expressions: &mut dae::Expressions<'_, 'dae>,
        x: dae::ExprId<'dae>,
        u: dae::ExprId<'dae>,
        coordinate: i64,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
        let index = expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Integer(coordinate))?;
        let subscript = dae::Subscript::Index {
            expression: index,
            provenance,
        };
        let target = expressions.at(provenance).index(x, [subscript])?;
        let value = expressions.at(provenance).index(u, [subscript])?;
        expressions
            .at(provenance)
            .binary(dae::BinaryOperator::Subtract, target, value)
    }

    #[test]
    fn exact_direct_definition_has_elimination_evidence() {
        model(Fixture::Direct).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert_eq!(proof.order().len(), 1);
            assert_eq!(proof.remaining_owner_count(), 0);
            let target = view
                .variable(proof.order()[0].into())
                .expect("proof target is branded to this DAE");
            assert_eq!(target.name().as_str(), "x");
            let dae::ContinuousOwnerView::Residual { id, .. } =
                view.continuous_owners().next().unwrap()
            else {
                panic!("fixture contains one residual owner");
            };
            assert!(proof.consumes(id));
        });
    }

    #[test]
    fn duplicate_target_definitions_remain_residual() {
        model(Fixture::Duplicate).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert!(proof.order().is_empty());
            assert_eq!(proof.remaining_owner_count(), 2);
            let retained = view
                .continuous_owners()
                .filter_map(|owner| match owner {
                    dae::ContinuousOwnerView::Residual { id, .. } => Some(id),
                    dae::ContinuousOwnerView::Structured { .. } => None,
                })
                .filter(|id| !proof.consumes(*id))
                .count();
            assert_eq!(retained, 2);
        });
    }

    #[test]
    fn exact_alias_chain_is_oriented_from_its_defined_source() {
        model(Fixture::AliasChain).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            let names = proof
                .order()
                .iter()
                .map(|target| view.variable((*target).into()).unwrap().name().as_str())
                .collect::<Vec<_>>();
            assert_eq!(names, ["x", "y"]);
            assert_eq!(proof.remaining_owner_count(), 0);
            assert!(
                proof
                    .order()
                    .iter()
                    .all(|target| proof.event_holds_variable((*target).into())),
                "a literal definition and its alias chain are event-held"
            );
        });
    }

    #[test]
    fn generated_discrete_connection_orients_algebraic_aliases_from_the_sampled_value() {
        mixed_discrete_connection_model().inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            let names = proof
                .order()
                .iter()
                .map(|target| view.variable((*target).into()).unwrap().name().as_str())
                .collect::<Vec<_>>();
            assert_eq!(names, ["connectorValue", "outputValue"]);
            assert!(proof.consumes_discrete_real_equation(0));
            assert_eq!(proof.remaining_owner_count(), 0);
            assert!(
                proof
                    .order()
                    .iter()
                    .all(|target| proof.event_holds_variable((*target).into())),
                "the discrete connection and every causal alias stay event-held"
            );
        });
    }

    #[test]
    fn cyclic_definitions_remain_residual() {
        model(Fixture::Cycle).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert!(proof.order().is_empty());
            assert_eq!(proof.remaining_owner_count(), 2);
        });
    }

    #[test]
    fn exact_indexed_coverage_has_scalar_elimination_evidence() {
        indexed_array_model(true).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            let (x, _) = view
                .variables()
                .find(|(_, variable)| variable.name().as_str() == "x")
                .unwrap();
            assert!(proof.fully_defines_variable(x));
            assert!(proof.scalar_definition_for_variable(x, 0).is_some());
            assert!(proof.scalar_definition_for_variable(x, 1).is_some());
            assert!(
                !proof.event_holds_variable(x),
                "a complete scalar definition driven by a continuous input is continuous"
            );
            assert_eq!(proof.remaining_owner_count(), 0);
        });
    }

    #[test]
    fn exact_row_major_family_has_aggregate_elimination_evidence() {
        structured_array_model().inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert_eq!(proof.order().len(), 1);
            assert_eq!(proof.remaining_owner_count(), 0);
            let dae::ContinuousOwnerView::Structured { id, .. } =
                view.continuous_owners().next().unwrap()
            else {
                panic!("fixture contains one structured owner");
            };
            assert!(proof.consumes_family(id));
            let target = proof.order()[0];
            assert!(
                !proof.event_holds_variable(target.into()),
                "a compact family driven by a continuous input is continuous"
            );
        });
    }

    #[test]
    fn partial_indexed_coverage_remains_a_residual_owner() {
        indexed_array_model(false).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            let (x, _) = view
                .variables()
                .find(|(_, variable)| variable.name().as_str() == "x")
                .unwrap();
            assert!(!proof.fully_defines_variable(x));
            assert!(proof.scalar_definition_for_variable(x, 0).is_none());
            assert_eq!(proof.remaining_owner_count(), 1);
        });
    }
}
