mod alias_orientation;
mod connection_ranks;
mod source_families;

pub(in crate::construction) use connection_ranks::{
    ConnectionOrientation, DiscreteConnectionRanks, discrete_connection_ranks,
};

use super::*;
use std::borrow::Cow;

#[derive(Clone)]
pub(in crate::construction) enum EquationPartition<'flat> {
    Continuous,
    DiscreteReal {
        target: &'flat VarName,
    },
    DiscreteValue(DiscreteValueAssignmentPlan<'flat>),
    /// An array equation `{a1, ..., an} = e` whose left side lists scalar
    /// discrete-valued variables: the element equations `ai = e[i]` (MLS 3.7
    /// §10.6.1), each defining its own variable.
    DiscreteElements(Vec<DiscreteValueAssignmentPlan<'flat>>),
    ConsumedDiscreteValue,
    /// An MLS §12.4.3 multi-result equation `(a, b, ...) = f(...)` with at
    /// least one discrete receiver. Each receiver is defined by its own result
    /// ordinal and keeps the owner its role selects.
    MultiOutput {
        receivers: Vec<VarName>,
        /// The called function every receiver reads its result from.
        call: &'flat Expression,
    },
}

/// The receivers of an MLS §12.4.3 multi-result equation `(a, b, ...) =
/// f(...)`, omitted slots excluded, with the call they read, or `None` for any
/// other residual.
fn multi_output_receivers<'flat>(
    flat: &flat::Model,
    residual: &'flat Expression,
) -> Result<Option<(Vec<VarName>, &'flat Expression)>, ToDaeError> {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = residual
    else {
        return Ok(None);
    };
    let (Expression::Tuple { elements, .. }, call @ Expression::FunctionCall { .. }) =
        (lhs.as_ref(), rhs.as_ref())
    else {
        return Ok(None);
    };
    let mut receivers = Vec::new();
    for element in elements {
        if let Expression::VarRef { name, .. } = element {
            // A whole record receives its leaf coordinates.
            receivers.extend(reference_leaf_coordinates(flat, name.var_name())?);
        }
    }
    Ok(Some((receivers, call)))
}

#[derive(Clone)]
pub(in crate::construction) struct DiscreteValueAssignmentPlan<'flat> {
    pub(in crate::construction) target: &'flat VarName,
    pub(in crate::construction) value: Cow<'flat, Expression>,
    pub(in crate::construction) generated: bool,
    pub(in crate::construction) scalar_count: Option<usize>,
    /// The owner was constructed from exact, row-major element coverage.
    ///
    /// This is only permission for the typed DAE constructor to attempt its
    /// independent strictly-backward self-dependency proof. It is not itself
    /// evidence that a recurrence is valid.
    pub(in crate::construction) ordered_scalar_self_dependencies: bool,
}

#[derive(Default)]
pub(in crate::construction) struct AggregateDiscreteConnections {
    owners: HashMap<usize, AggregateDiscreteConnection>,
    members: HashSet<usize>,
}

struct AggregateDiscreteConnection {
    target: VarName,
    value: Expression,
    scalar_count: usize,
    ordered_scalar_self_dependencies: bool,
    ordered_rows: Option<std::ops::Range<usize>>,
}

pub(in crate::construction) fn equation_partition<'flat>(
    flat: &'flat flat::Model,
    row: usize,
    equation: &'flat flat::Equation,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
    aggregate_connections: &'flat AggregateDiscreteConnections,
) -> Result<EquationPartition<'flat>, ToDaeError> {
    if let Some(plan) = aggregate_connections.owners.get(&row) {
        return Ok(EquationPartition::DiscreteValue(
            DiscreteValueAssignmentPlan {
                target: &plan.target,
                value: Cow::Borrowed(&plan.value),
                generated: true,
                scalar_count: Some(plan.scalar_count),
                ordered_scalar_self_dependencies: plan.ordered_scalar_self_dependencies,
            },
        ));
    }
    if aggregate_connections.members.contains(&row) {
        return Ok(EquationPartition::ConsumedDiscreteValue);
    }
    if let Some((receivers, call)) = multi_output_receivers(flat, &equation.residual)? {
        let discrete = receivers.iter().any(|receiver| {
            matches!(
                roles.get(receiver),
                Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
            )
        });
        return Ok(if discrete {
            EquationPartition::MultiOutput { receivers, call }
        } else {
            EquationPartition::Continuous
        });
    }
    if connection_bridges_discrete_real_to_continuous(equation, roles) {
        return Ok(EquationPartition::Continuous);
    }
    if let Some(plan) = discrete_connection_assignment(flat, equation, roles, connection_ranks)? {
        return Ok(EquationPartition::DiscreteValue(plan));
    }
    if let Some(plans) = discrete_element_assignments(flat, &equation.residual, roles) {
        return Ok(EquationPartition::DiscreteElements(plans));
    }
    if let Some(plan) = discrete_value_assignment(flat, &equation.residual, roles, equation.span)? {
        return Ok(EquationPartition::DiscreteValue(plan));
    }
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        ..
    } = &equation.residual
    else {
        return Ok(EquationPartition::Continuous);
    };
    let targets = assignment_target_names(lhs);
    let discrete_targets = targets
        .iter()
        .filter(|target| {
            matches!(
                roles.get(*target),
                Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
            )
        })
        .collect::<Vec<_>>();
    if discrete_targets.is_empty() {
        return Ok(EquationPartition::Continuous);
    }
    if discrete_targets.len() != targets.len() || targets.len() != 1 {
        return Err(ToDaeError::unsupported_flat(
            "mixed discrete equation",
            "one equation owner cannot mix continuous and discrete targets or define multiple discrete coordinates",
            equation.span,
        ));
    }
    let target = discrete_targets[0];
    match roles[target] {
        PlannedRole::DiscreteReal => Ok(EquationPartition::DiscreteReal { target }),
        PlannedRole::DiscreteValue => {
            unreachable!("discrete-value equations are classified before residual equations")
        }
        PlannedRole::UnusedExpandable
        | PlannedRole::Parameter
        | PlannedRole::Constant
        | PlannedRole::Input
        | PlannedRole::State
        | PlannedRole::Algebraic
        | PlannedRole::Output
        | PlannedRole::Clock
        | PlannedRole::EnumerationLiteral
        | PlannedRole::Aggregate => {
            unreachable!("the target was selected as a discrete coordinate")
        }
    }
}

/// Preserve a connector equality from sampled `Real` storage to a continuous
/// pass-through coordinate as one continuous residual.
///
/// Appendix-B continuous equations may read `z`.  Treating the row as another
/// B.1b owner merely because flattening rendered the discrete endpoint on the
/// left consumes the only equation that defines the continuous endpoint.  The
/// test is deliberately symmetric so source order cannot change ownership.
fn connection_bridges_discrete_real_to_continuous(
    equation: &flat::Equation,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    if !matches!(equation.origin, flat::EquationOrigin::Connection { .. }) {
        return false;
    }
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = &equation.residual
    else {
        return false;
    };
    let Some(lhs_role) = direct_reference_role(lhs, roles) else {
        return false;
    };
    let Some(rhs_role) = direct_reference_role(rhs, roles) else {
        return false;
    };
    (matches!(lhs_role, PlannedRole::DiscreteReal) && is_continuous_unknown(rhs_role))
        || (matches!(rhs_role, PlannedRole::DiscreteReal) && is_continuous_unknown(lhs_role))
}

fn direct_reference_role(
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<PlannedRole> {
    let Expression::VarRef { name, .. } = expression else {
        return None;
    };
    roles.get(name.var_name()).copied()
}

const fn is_continuous_unknown(role: PlannedRole) -> bool {
    matches!(
        role,
        PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output
    )
}

fn discrete_connection_assignment<'flat>(
    flat: &'flat flat::Model,
    equation: &'flat flat::Equation,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
) -> Result<Option<DiscreteValueAssignmentPlan<'flat>>, ToDaeError> {
    let Some((target, target_subscripts, value)) =
        oriented_discrete_connection(flat, equation, roles, connection_ranks)
    else {
        return Ok(None);
    };
    let value = full_aggregate_connection_value(
        &flat.variables[target],
        target_subscripts,
        element_connection_value(flat, roles, connection_ranks, target_subscripts, value),
        equation.span,
    )?;
    Ok(Some(DiscreteValueAssignmentPlan {
        target,
        generated: matches!(&value, Cow::Owned(_)),
        value,
        scalar_count: None,
        ordered_scalar_self_dependencies: false,
    }))
}

fn oriented_discrete_connection<'flat>(
    flat: &'flat flat::Model,
    equation: &'flat flat::Equation,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
) -> Option<(&'flat VarName, &'flat [Subscript], &'flat Expression)> {
    if !matches!(equation.origin, flat::EquationOrigin::Connection { .. }) {
        return None;
    }
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = &equation.residual
    else {
        return None;
    };
    let (lhs_name, lhs_subscripts) = discrete_connection_reference(flat, lhs, roles)?;
    let (rhs_name, rhs_subscripts) = discrete_connection_reference(flat, rhs, roles)?;
    let lhs_variable = flat.variables.get(lhs_name)?;
    let rhs_variable = flat.variables.get(rhs_name)?;
    let orientation = connection_ranks
        .orientation(flat, (lhs_name, lhs_subscripts), (rhs_name, rhs_subscripts))
        .ok()?;
    let (target, target_subscripts, value) = match orientation {
        Some(ConnectionOrientation::DefinesRhs) => (rhs_name, rhs_subscripts, lhs.as_ref()),
        Some(ConnectionOrientation::DefinesLhs) => (lhs_name, lhs_subscripts, rhs.as_ref()),
        None => match (&lhs_variable.causality, &rhs_variable.causality) {
            (Causality::Output(_), Causality::Input(_)) => (rhs_name, rhs_subscripts, lhs.as_ref()),
            (Causality::Input(_), Causality::Output(_)) => (lhs_name, lhs_subscripts, rhs.as_ref()),
            _ => return None,
        },
    };
    matches!(roles.get(target), Some(PlannedRole::DiscreteValue)).then_some((
        target,
        target_subscripts,
        value,
    ))
}

/// The value an oriented connection gives its target. An element
/// connection reads its set's producer (see `connection_ranks`); a
/// connection between whole coordinates reads the side it names.
fn element_connection_value<'flat>(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
    target_subscripts: &[Subscript],
    value: &'flat Expression,
) -> Cow<'flat, Expression> {
    discrete_connection_reference(flat, value, roles)
        .filter(|(_, subscripts)| !subscripts.is_empty() || !target_subscripts.is_empty())
        .and_then(|(name, subscripts)| connection_ranks.producer_reference(flat, name, subscripts))
        .map_or(Cow::Borrowed(value), |producer| {
            Cow::Owned(producer.clone())
        })
}

pub(super) fn aggregate_discrete_connections(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
) -> Result<AggregateDiscreteConnections, ToDaeError> {
    let mut groups = HashMap::<VarName, AggregateConnectionGroup>::new();
    for (row, equation) in flat.equations.iter().enumerate() {
        let (target, subscripts, value, ordered_scalar_self_dependencies, from_element) =
            if let Some((target, subscripts, value)) =
                oriented_discrete_connection(flat, equation, roles, connection_ranks)
            {
                let value =
                    element_connection_value(flat, roles, connection_ranks, subscripts, value);
                (target, subscripts, value, false, false)
            } else if let Some((target, subscripts, value)) =
                discrete_element_assignment(equation, roles)
            {
                (target, subscripts, value, true, true)
            } else {
                continue;
            };
        // A whole-array connection is oriented as a single coordinate by
        // `discrete_connection_assignment`, so the aggregate builder skips it.
        // An ordinary element equation has no such alternate owner: even when a
        // single leading singleton index denotes the entire declared coordinate
        // (a size-one array assigned as `x[1] = e`), the element rows are the
        // only definition, so the aggregate builder must cover them here.
        if !from_element
            && (subscripts.is_empty()
                || selection_denotes_whole_aggregate(&flat.variables[target], subscripts))
        {
            continue;
        }
        let variable = &flat.variables[target];
        let prefix = selected_prefix_index(variable, subscripts, equation.span)?;
        let group = groups.entry(target.clone()).or_insert_with(|| {
            AggregateConnectionGroup::new(variable, prefix.extents.clone(), equation)
        });
        group.insert(
            row,
            prefix,
            &value,
            ordered_scalar_self_dependencies,
            equation,
        )?;
    }
    let mut result = AggregateDiscreteConnections::default();
    for target in flat.variables.keys() {
        if let Some(group) = groups.remove(target) {
            group.finish(target.clone(), &mut result)?;
        }
    }
    debug_assert!(groups.is_empty(), "every group names a Flat variable");
    alias_orientation::reversed_alias_owners(flat, roles, connection_ranks, &mut result)?;
    Ok(result)
}

struct SelectedPrefix {
    ordinal: usize,
    extents: Vec<usize>,
}

struct AggregateConnectionMember {
    row: usize,
    value: Expression,
    span: Span,
    ordered_scalar_self_dependencies: bool,
}

struct AggregateConnectionGroup {
    target_dims: Vec<i64>,
    prefix_extents: Vec<usize>,
    members: Vec<Option<AggregateConnectionMember>>,
    first_span: Span,
}

impl AggregateConnectionGroup {
    fn new(
        variable: &flat::Variable,
        prefix_extents: Vec<usize>,
        equation: &flat::Equation,
    ) -> Self {
        let count = prefix_extents.iter().product();
        let mut members = Vec::with_capacity(count);
        members.resize_with(count, || None);
        Self {
            target_dims: variable.dims.clone(),
            prefix_extents,
            members,
            first_span: equation.span,
        }
    }

    fn insert(
        &mut self,
        row: usize,
        prefix: SelectedPrefix,
        value: &Expression,
        ordered_scalar_self_dependencies: bool,
        equation: &flat::Equation,
    ) -> Result<(), ToDaeError> {
        if prefix.extents != self.prefix_extents {
            return Err(invalid_discrete_lhs(equation.span));
        }
        let Some(slot) = self.members.get_mut(prefix.ordinal) else {
            return Err(invalid_discrete_lhs(equation.span));
        };
        if slot.is_some() {
            return Err(ToDaeError::discrete_solved_form_violation(
                "overlapping element assignments cannot define one discrete coordinate",
                equation.span,
            ));
        }
        *slot = Some(AggregateConnectionMember {
            row,
            value: value.clone(),
            span: equation.span,
            ordered_scalar_self_dependencies,
        });
        Ok(())
    }

    fn finish(
        self,
        target: VarName,
        result: &mut AggregateDiscreteConnections,
    ) -> Result<(), ToDaeError> {
        if self.members.iter().any(Option::is_none) {
            return Err(ToDaeError::discrete_solved_form_violation(
                "element assignments must cover a discrete coordinate exactly once",
                self.first_span,
            ));
        }
        let members = self
            .members
            .into_iter()
            .map(|member| member.expect("complete coverage has one member per prefix coordinate"))
            .collect::<Vec<_>>();
        let owner_row = members[0].row;
        let owner_span = members[0].span;
        // SPEC_0032 §§1–3: retain the group's exact source-row ownership proof
        // while its already-validated members are available, without another list.
        let ordered_rows = owner_row.checked_add(members.len()).and_then(|end| {
            members
                .iter()
                .enumerate()
                .all(|(ordinal, member)| member.row == owner_row + ordinal)
                .then_some(owner_row..end)
        });
        let values = members
            .iter()
            .map(|member| member.value.clone())
            .collect::<Vec<_>>();
        let value = pack_connection_prefix(&values, &self.prefix_extents, owner_span);
        let scalar_count = checked_connection_shape_size(&self.target_dims, owner_span)?;
        let ordered_scalar_self_dependencies = members
            .iter()
            .any(|member| member.ordered_scalar_self_dependencies);
        result
            .members
            .extend(members.iter().map(|member| member.row));
        result.owners.insert(
            owner_row,
            AggregateDiscreteConnection {
                target,
                value,
                scalar_count,
                ordered_scalar_self_dependencies,
                ordered_rows,
            },
        );
        Ok(())
    }
}

/// Select an ordinary element equation whose left side names one exact
/// discrete coordinate. Aggregate construction later proves that all selected
/// prefixes cover the declared coordinate exactly once before any member is
/// consumed.
fn discrete_element_assignment<'flat>(
    equation: &'flat flat::Equation,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<(&'flat VarName, &'flat [Subscript], Cow<'flat, Expression>)> {
    if matches!(equation.origin, flat::EquationOrigin::Connection { .. }) {
        return None;
    }
    discrete_element_expression(&equation.residual, roles)
}

fn discrete_element_expression<'flat>(
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<(&'flat VarName, &'flat [Subscript], Cow<'flat, Expression>)> {
    let (element, value) = discrete_element_definition(expression, roles)?;
    let (target, subscripts) = discrete_value_base_reference(element, roles)?;
    Some((target, subscripts, value))
}

/// The subscripted discrete element `x[s]` an element equation defines, with
/// its value. Every arm of a conditional residual defining the same element
/// makes the conditional one element assignment `x[s] = if c then e1 else e2`
/// (MLS 3.7 §8.3.4 equal-count if-equation, Appendix B solved form), whatever
/// the guard's variability.
fn discrete_element_definition<'flat>(
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<(&'flat Expression, Cow<'flat, Expression>)> {
    match expression {
        Expression::Binary {
            op: OpBinary::Sub,
            lhs,
            rhs,
            ..
        } => {
            let (_, subscripts) = discrete_value_base_reference(lhs, roles)?;
            (!subscripts.is_empty()).then_some((lhs.as_ref(), Cow::Borrowed(rhs.as_ref())))
        }
        Expression::If {
            branches,
            else_branch,
            span,
        } => {
            let (element, fallback) = discrete_element_definition(else_branch, roles)?;
            let branches = branches
                .iter()
                .map(|(condition, arm)| {
                    let (arm_element, value) = discrete_element_definition(arm, roles)?;
                    arm_element
                        .semantically_eq_ignoring_spans(element)
                        .then(|| (condition.clone(), value.into_owned()))
                })
                .collect::<Option<Vec<_>>>()?;
            Some((
                element,
                Cow::Owned(Expression::If {
                    branches,
                    else_branch: Box::new(fallback.into_owned()),
                    span: *span,
                }),
            ))
        }
        _ => None,
    }
}

/// Whether every body is an exact discrete element assignment whose
/// materialized rows must be validated by the aggregate coverage analysis.
pub(in crate::construction) fn structured_discrete_element_assignments(
    bodies: &[Expression],
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    !bodies.is_empty()
        && bodies
            .iter()
            .all(|body| discrete_element_expression(body, roles).is_some())
}

fn selected_prefix_index(
    variable: &flat::Variable,
    subscripts: &[Subscript],
    span: Span,
) -> Result<SelectedPrefix, ToDaeError> {
    if subscripts.is_empty() || subscripts.len() > variable.dims.len() {
        return Err(invalid_discrete_lhs(span));
    }
    let mut ordinal = 0usize;
    let mut extents = Vec::with_capacity(subscripts.len());
    for (subscript, extent) in subscripts.iter().zip(&variable.dims) {
        let Ok(extent) = usize::try_from(*extent) else {
            return Err(invalid_discrete_lhs(span));
        };
        let Subscript::Index { value, .. } = subscript else {
            return Err(invalid_discrete_lhs(span));
        };
        let Ok(index) = usize::try_from(*value) else {
            return Err(invalid_discrete_lhs(span));
        };
        if index == 0 || index > extent {
            return Err(invalid_discrete_lhs(span));
        }
        ordinal = ordinal
            .checked_mul(extent)
            .and_then(|base| base.checked_add(index - 1))
            .ok_or_else(|| invalid_discrete_lhs(span))?;
        extents.push(extent);
    }
    Ok(SelectedPrefix { ordinal, extents })
}

fn checked_connection_shape_size(dims: &[i64], span: Span) -> Result<usize, ToDaeError> {
    dims.iter().try_fold(1usize, |size, extent| {
        usize::try_from(*extent)
            .ok()
            .and_then(|extent| size.checked_mul(extent))
            .ok_or_else(|| invalid_discrete_lhs(span))
    })
}

fn pack_connection_prefix(values: &[Expression], extents: &[usize], span: Span) -> Expression {
    let Some((&outer, inner_extents)) = extents.split_first() else {
        return values[0].clone();
    };
    let inner_count = inner_extents.iter().product::<usize>();
    let elements = values
        .chunks_exact(inner_count)
        .take(outer)
        .map(|chunk| pack_connection_prefix(chunk, inner_extents, span))
        .collect();
    Expression::Array {
        elements,
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    }
}

/// Turn an element connection into a whole-coordinate definition only when
/// every selected leading axis is a singleton selected at its sole index.
/// This is a construction proof that the element denotes the entire aggregate,
/// not a relaxation of Appendix B.1c's one-coordinate ownership rule.
fn full_aggregate_connection_value<'flat>(
    target: &flat::Variable,
    subscripts: &[Subscript],
    value: Cow<'flat, Expression>,
    owner: Span,
) -> Result<Cow<'flat, Expression>, ToDaeError> {
    if subscripts.is_empty() {
        return Ok(value);
    }
    if !selection_denotes_whole_aggregate(target, subscripts) {
        return Err(invalid_discrete_lhs(owner));
    }
    let mut aggregate = value.into_owned();
    for _ in subscripts.iter().rev() {
        aggregate = Expression::Array {
            elements: vec![aggregate],
            kind: rumoca_core::ArrayConstructor::Array,
            span: owner,
        };
    }
    Ok(Cow::Owned(aggregate))
}

fn selection_denotes_whole_aggregate(target: &flat::Variable, subscripts: &[Subscript]) -> bool {
    subscripts.len() <= target.dims.len()
        && subscripts
            .iter()
            .zip(&target.dims)
            .all(|(subscript, extent)| {
                *extent == 1 && matches!(subscript, Subscript::Index { value: 1, .. })
            })
}

/// MLS §9.2: an external discrete input is a connection source, not a target.
fn is_discrete_connection_input(
    flat: &flat::Model,
    name: &VarName,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    matches!(roles.get(name), Some(PlannedRole::Input))
        && flat.variables.get(name).is_some_and(|variable| {
            matches!(
                effective_variable_scalar_type(flat, variable),
                Some(
                    dae::ScalarType::Boolean
                        | dae::ScalarType::Integer
                        | dae::ScalarType::Enumeration
                        | dae::ScalarType::String
                )
            )
        })
}

fn discrete_connection_reference<'flat>(
    flat: &flat::Model,
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<(&'flat VarName, &'flat [Subscript])> {
    if let Some(reference) = discrete_value_base_reference(expression, roles) {
        return Some(reference);
    }
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return None;
    };
    is_discrete_connection_input(flat, name.var_name(), roles)
        .then_some((name.var_name(), subscripts.as_slice()))
}

fn discrete_value_base_reference<'flat>(
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<(&'flat VarName, &'flat [Subscript])> {
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return None;
    };
    let name = name.var_name();
    matches!(roles.get(name), Some(PlannedRole::DiscreteValue))
        .then_some((name, subscripts.as_slice()))
}

pub(in crate::construction) fn discrete_value_assignment<'flat>(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
    owner: Span,
) -> Result<Option<DiscreteValueAssignmentPlan<'flat>>, ToDaeError> {
    match expression {
        Expression::Binary {
            op: OpBinary::Sub,
            lhs,
            rhs,
            ..
        } => {
            if !assignment_side_mentions_discrete_value(calls, lhs, roles) {
                return Ok(None);
            }
            let Expression::VarRef {
                name, subscripts, ..
            } = lhs.as_ref()
            else {
                return Err(invalid_discrete_lhs(owner));
            };
            if !subscripts.is_empty()
                || !matches!(roles.get(name.var_name()), Some(PlannedRole::DiscreteValue))
            {
                return Err(invalid_discrete_lhs(owner));
            }
            Ok(Some(DiscreteValueAssignmentPlan {
                target: name.var_name(),
                value: Cow::Borrowed(rhs),
                generated: false,
                scalar_count: None,
                ordered_scalar_self_dependencies: false,
            }))
        }
        Expression::If {
            branches,
            else_branch,
            span,
        } => {
            let fallback = discrete_value_assignment(calls, else_branch, roles, owner)?;
            let mut branch_plans = Vec::with_capacity(branches.len());
            for (condition, branch) in branches {
                branch_plans.push((
                    condition,
                    discrete_value_assignment(calls, branch, roles, owner)?,
                ));
            }
            if fallback.is_none() && branch_plans.iter().all(|(_, plan)| plan.is_none()) {
                return Ok(None);
            }
            let Some(fallback) = fallback else {
                return Err(ToDaeError::discrete_solved_form_violation(
                    "all branches of a discrete-valued equation must assign the same coordinate",
                    owner,
                ));
            };
            let mut values = Vec::with_capacity(branches.len());
            for (condition, branch) in branch_plans {
                let Some(branch) = branch else {
                    return Err(ToDaeError::discrete_solved_form_violation(
                        "all branches of a discrete-valued equation must assign the same coordinate",
                        owner,
                    ));
                };
                if branch.target != fallback.target {
                    return Err(ToDaeError::discrete_solved_form_violation(
                        "all branches of a discrete-valued equation must assign the same coordinate",
                        owner,
                    ));
                }
                values.push((condition.clone(), branch.value.into_owned()));
            }
            Ok(Some(DiscreteValueAssignmentPlan {
                target: fallback.target,
                value: Cow::Owned(Expression::If {
                    branches: values,
                    else_branch: Box::new(fallback.value.into_owned()),
                    span: *span,
                }),
                generated: true,
                scalar_count: None,
                ordered_scalar_self_dependencies: false,
            }))
        }
        Expression::Array {
            elements,
            kind: rumoca_core::ArrayConstructor::Array,
            ..
        } if !elements.is_empty()
            && elements
                .iter()
                .all(|element| continuous_field_residual(calls, element, roles)) =>
        {
            Ok(None)
        }
        _ if expression_mentions_discrete_value(calls, expression, roles) => {
            Err(invalid_discrete_lhs(owner))
        }
        _ => Ok(None),
    }
}

/// Flat can represent an operator-record equality as an array of field
/// residuals (MLS §8.3.1). Each continuous field equation may read a
/// discrete value on its right side (Appendix B.1a).
fn continuous_field_residual(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        ..
    } = expression
    else {
        return false;
    };
    // As for a standalone residual, an operator call on the left is an
    // expression, not a receiver. Only the left side can define a discrete
    // coordinate, even when the right side switches between two values.
    !assignment_side_mentions_discrete_value(calls, lhs, roles)
        && assignment_target_names(lhs)
            .into_iter()
            .all(|name| roles.get(name).copied().is_some_and(is_continuous_unknown))
}

pub(in crate::construction) fn structured_discrete_assignments<'flat>(
    calls: &dyn rumoca_core::CallResultTable,
    bodies: &'flat [Expression],
    roles: &HashMap<VarName, PlannedRole>,
    owner: Span,
) -> Result<Option<Vec<DiscreteValueAssignmentPlan<'flat>>>, ToDaeError> {
    let assignments = bodies
        .iter()
        .map(|body| discrete_value_assignment(calls, body, roles, owner))
        .collect::<Result<Vec<_>, _>>()?;
    if assignments.iter().all(Option::is_none) {
        return Ok(None);
    }
    if assignments.iter().any(Option::is_none) {
        return Err(ToDaeError::unsupported_flat(
            "mixed structured equation partition",
            "one structured family cannot mix continuous residual and discrete-value bodies",
            owner,
        ));
    }
    Ok(Some(
        assignments
            .into_iter()
            .map(|assignment| assignment.expect("the complete family is discrete-valued"))
            .collect(),
    ))
}

fn expression_mentions_discrete_value(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    let mut references = Vec::new();
    expression.collect_var_refs(calls, &mut references);
    references
        .iter()
        .any(|name| matches!(roles.get(name), Some(PlannedRole::DiscreteValue)))
}

fn assignment_side_mentions_discrete_value(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    match expression {
        Expression::VarRef { name, .. } => {
            matches!(roles.get(name.var_name()), Some(PlannedRole::DiscreteValue))
        }
        Expression::Index { base, .. } | Expression::Unary { rhs: base, .. } => {
            assignment_side_mentions_discrete_value(calls, base, roles)
        }
        Expression::Array { elements, .. } | Expression::Tuple { elements, .. } => elements
            .iter()
            .any(|value| assignment_side_mentions_discrete_value(calls, value, roles)),
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            branches
                .iter()
                .any(|(_, value)| assignment_side_mentions_discrete_value(calls, value, roles))
                || assignment_side_mentions_discrete_value(calls, else_branch, roles)
        }
        _ => expression_mentions_discrete_value(calls, expression, roles),
    }
}

/// Whether `body` is `{a1, ..., an} - e` over unsubscripted discrete-valued
/// variables: an array equation whose element equations each define one `ai`.
pub(in crate::construction) fn discrete_element_array_body(
    body: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        ..
    } = body
    else {
        return false;
    };
    let Expression::Array { elements, .. } = lhs.as_ref() else {
        return false;
    };
    !elements.is_empty()
        && elements.iter().all(|element| {
            matches!(
                element,
                Expression::VarRef { name, subscripts, .. }
                    if subscripts.is_empty()
                        && matches!(roles.get(name.var_name()), Some(PlannedRole::DiscreteValue))
            )
        })
}

/// The element equations of `{a1, ..., an} = e` when every `ai` is an
/// unsubscripted scalar discrete-valued variable (MLS 3.7 §10.6.1: an array
/// equation is its element equations; the component-array slice
/// `split.set = fill(inPort.set, n)` of `Modelica.StateGraph.Parallel` flattens
/// to this form).
fn discrete_element_assignments<'flat>(
    flat: &'flat flat::Model,
    residual: &'flat Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<Vec<DiscreteValueAssignmentPlan<'flat>>> {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        span,
    } = residual
    else {
        return None;
    };
    let Expression::Array { elements, .. } = lhs.as_ref() else {
        return None;
    };
    let targets = elements
        .iter()
        .map(|element| match element {
            Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty()
                && matches!(roles.get(name.var_name()), Some(PlannedRole::DiscreteValue))
                && flat
                    .variables
                    .get(name.var_name())
                    .is_some_and(|variable| variable.dims.is_empty()) =>
            {
                Some(name.var_name())
            }
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?;
    if targets.is_empty() {
        return None;
    }
    Some(
        targets
            .into_iter()
            .enumerate()
            .map(|(ordinal, target)| DiscreteValueAssignmentPlan {
                target,
                value: Cow::Owned(Expression::Index {
                    base: rhs.clone(),
                    subscripts: vec![rumoca_core::Subscript::index(ordinal as i64 + 1, *span)],
                    span: *span,
                }),
                generated: true,
                scalar_count: None,
                ordered_scalar_self_dependencies: false,
            })
            .collect(),
    )
}

fn invalid_discrete_lhs(span: Span) -> ToDaeError {
    ToDaeError::discrete_solved_form_violation(
        "a discrete-valued equation must have one unsubscripted resolved coordinate as its left-hand side",
        span,
    )
}

fn assignment_target_names(expression: &Expression) -> Vec<&VarName> {
    let mut targets = Vec::new();
    collect_assignment_target_names(expression, &mut targets);
    targets
}

fn collect_assignment_target_names<'flat>(
    expression: &'flat Expression,
    targets: &mut Vec<&'flat VarName>,
) {
    match expression {
        Expression::VarRef { name, .. } => targets.push(name.var_name()),
        Expression::BuiltinCall {
            function: BuiltinFunction::Der,
            args,
            ..
        } if args.len() == 1 => collect_assignment_target_names(&args[0], targets),
        Expression::Unary { rhs, .. } | Expression::Index { base: rhs, .. } => {
            collect_assignment_target_names(rhs, targets);
        }
        Expression::Tuple { elements, .. } | Expression::Array { elements, .. } => {
            for element in elements {
                collect_assignment_target_names(element, targets);
            }
        }
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            for (_, value) in branches {
                collect_assignment_target_names(value, targets);
            }
            collect_assignment_target_names(else_branch, targets);
        }
        Expression::Literal { .. }
        | Expression::Binary { .. }
        | Expression::BuiltinCall { .. }
        | Expression::FunctionCall { .. }
        | Expression::StringConversion { .. }
        | Expression::ArrayComprehension { .. }
        | Expression::Range { .. }
        | Expression::FieldAccess { .. }
        // A shared call's value, like the call it reads, is no target.
        | Expression::CallResult { .. }
        | Expression::Empty { .. } => {}
    }
}

pub(super) fn defined_discrete_targets(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    connection_ranks: &DiscreteConnectionRanks,
    aggregate_connections: &AggregateDiscreteConnections,
    record_equations: &HashMap<usize, RecordEquationPlan>,
) -> Result<HashSet<VarName>, ToDaeError> {
    let mut targets = event_targets(flat);
    for plan in record_equations.values() {
        targets.extend(
            plan.field_systems(roles)
                .filter(|(_, system)| *system != RecordFieldSystem::Continuous)
                .map(|(field, _)| field.target.clone()),
        );
    }
    targets.extend(algorithm_targets(flat).into_iter().filter(|target| {
        matches!(
            roles.get(target),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        )
    }));
    for (row, equation) in flat.equations.iter().enumerate() {
        match equation_partition(
            flat,
            row,
            equation,
            roles,
            connection_ranks,
            aggregate_connections,
        )? {
            EquationPartition::Continuous => continue,
            EquationPartition::DiscreteReal { target } => {
                targets.insert(target.clone());
            }
            EquationPartition::DiscreteValue(plan) => {
                targets.insert(plan.target.clone());
            }
            EquationPartition::DiscreteElements(plans) => {
                targets.extend(plans.into_iter().map(|plan| plan.target.clone()));
            }
            EquationPartition::MultiOutput { receivers, .. } => {
                targets.extend(receivers.into_iter().filter(|receiver| {
                    matches!(
                        roles.get(receiver),
                        Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
                    )
                }));
            }
            EquationPartition::ConsumedDiscreteValue => {}
        }
        // Every discrete coordinate the equation touches is an unknown of the
        // discrete system it belongs to, not a held value. The classified
        // target is only the side the solved form assigns; a connection row
        // (`a - b`) defines the other side just as much, and dropping it would
        // count the equation without counting its unknown.
        targets.extend(discrete_references(flat, &equation.residual, roles));
    }
    Ok(targets)
}

fn discrete_references(
    flat: &flat::Model,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Vec<VarName> {
    let mut references = Vec::new();
    expression.collect_var_refs(flat, &mut references);
    references.retain(|name| {
        matches!(
            roles.get(name),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        )
    });
    references
}
