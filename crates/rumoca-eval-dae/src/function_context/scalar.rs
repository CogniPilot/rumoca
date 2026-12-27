//! Partial scalar evaluation for compile-time function selectors.
//!
//! Unknown inputs stay symbolic. Array projections select existing source
//! elements; they never instantiate tensor coordinates or a function body.

#[cfg(test)]
mod tests;

use std::collections::BTreeMap;

use rumoca_core::{
    IntegerBinaryOperator, eval_integer_binary, integer_within_binary64_exact_range,
};
use rumoca_ir_dae as dae;

use super::FunctionCallContext;

type VisitKey = (u32, Vec<u32>, Vec<usize>);

enum Purpose<'points, 'dae> {
    Branch,
    DomainPoint(&'points [(dae::DomainId<'dae>, Vec<i64>)]),
    // The owner still executes the entire call. A proof may look
    // through an assigned result without discharging the call's effects.
    RetainedBinding,
    Nominate(&'points mut dyn FnMut(dae::VariableView<'dae>) -> Option<f64>),
}

struct ScalarSelection<'points, 'dae> {
    view: dae::DaeView<'dae>,
    visited: BTreeMap<VisitKey, Option<dae::DaeLiteral>>,
    purpose: Purpose<'points, 'dae>,
}

// A Modelica result names its checked reaching definition. External
// functions have no such definition. The caller still executes the body.
fn retained_result<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionId<'dae>,
    output: u32,
) -> Option<dae::ExprId<'dae>> {
    let result = view
        .function(function)?
        .result_values()
        .get(output as usize)?;
    Some(result.rhs())
}

fn is_zero(value: Option<dae::DaeLiteral>) -> bool {
    matches!(
        value,
        Some(dae::DaeLiteral::Integer(0) | dae::DaeLiteral::Real(0.0))
    )
}

fn equal_numeric_literals(left: &dae::DaeLiteral, right: &dae::DaeLiteral) -> bool {
    use dae::DaeLiteral::{Integer, Real};
    match (left, right) {
        (Integer(lhs), Integer(rhs)) => lhs == rhs,
        (Real(lhs), Real(rhs)) => lhs.is_finite() && lhs == rhs,
        (Integer(i), Real(r)) | (Real(r), Integer(i)) => {
            integer_within_binary64_exact_range(*i) && *i as f64 == *r
        }
        _ => false,
    }
}

impl<'dae> FunctionCallContext<'dae> {
    pub(crate) fn is_retained_scalar_result(node: dae::ExpressionView<'_>) -> bool {
        node.value_type().is_scalar()
            && matches!(
                node.operation(),
                dae::ExpressionOperation::Field { .. } | dae::ExpressionOperation::Call { .. }
            )
    }

    /// A retained scalar call result or field has value zero
    /// wherever its Modelica call succeeds. This never licenses eliminating
    /// the declaration or replacing any call in an executed expression.
    pub(crate) fn retained_result_is_zero(
        view: dae::DaeView<'dae>,
        binding: dae::ExprId<'dae>,
    ) -> bool {
        Self::retained_zero(view, binding, Purpose::RetainedBinding)
    }

    /// Nominate arguments for a closed instance of a retained Modelica call.
    /// The returned bindings describe a candidate instance only. Its own
    /// checked product incidence must prove any omitted term again.
    pub(crate) fn retained_zero_candidates(
        view: dae::DaeView<'dae>,
        binding: dae::ExprId<'dae>,
        mut value: impl FnMut(dae::VariableView<'dae>) -> Option<f64>,
    ) -> Vec<(dae::VariableId<'dae>, f64)> {
        let mut candidates = Vec::new();
        let mut record = |variable: dae::VariableView<'dae>| {
            let actual = value(variable)?;
            candidates.push((variable.id(), actual));
            Some(actual)
        };
        if !Self::retained_zero(view, binding, Purpose::Nominate(&mut record)) {
            candidates.clear();
        }
        candidates
    }

    fn retained_zero(
        view: dae::DaeView<'dae>,
        binding: dae::ExprId<'dae>,
        purpose: Purpose<'_, 'dae>,
    ) -> bool {
        if !view
            .expression(binding)
            .is_some_and(Self::is_retained_scalar_result)
        {
            return false;
        }
        // A large or cyclic value graph can always keep the original edge.
        let mut selection = ScalarSelection {
            view,
            visited: BTreeMap::new(),
            purpose,
        };
        is_zero(selection.resolve(binding, &Self::default(), &[]))
    }

    /// Select a source branch only when its scalar guard is proved constant
    /// under this exact call context. Parameter bindings are not constants.
    pub fn selected_branch(
        &self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        let dae::ExpressionOperation::Conditional(operands) =
            view.expression(expression)?.operation()
        else {
            return None;
        };
        let context = self.scoped_to_expression(view, expression);
        ScalarSelection {
            view,
            visited: BTreeMap::new(),
            purpose: Purpose::Branch,
        }
        .branch(operands, &context)
    }

    /// Prove a scalar Integer index at an already-issued domain point.
    /// All actuals of an evaluated call must have exact values. Runtime
    /// parameters, unbound binders and calls with observable effects decline.
    pub fn integer_at_domain_point(
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        domain_points: &[(dae::DomainId<'dae>, Vec<i64>)],
    ) -> Option<i64> {
        if view.expression(expression)?.function_scope().is_some() {
            return None;
        }
        match (ScalarSelection {
            view,
            visited: BTreeMap::new(),
            purpose: Purpose::DomainPoint(domain_points),
        })
        .resolve(expression, &Self::default(), &[])?
        {
            dae::DaeLiteral::Integer(value) | dae::DaeLiteral::Enumeration(value) => Some(value),
            _ => None,
        }
    }
}

impl<'dae> ScalarSelection<'_, 'dae> {
    fn branch(
        &mut self,
        operands: dae::ExpressionOperands<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        let choice = operands.conditional()?;
        for (guard, selected) in choice.branches() {
            let dae::DaeLiteral::Boolean(condition) = self.resolve(guard, context, &[])? else {
                return None;
            };
            if condition {
                return Some(selected);
            }
        }
        Some(choice.fallback())
    }

    fn resolve(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
        indices: &[usize],
    ) -> Option<dae::DaeLiteral> {
        let context = context.scoped_to_expression(self.view, expression);
        let key = (
            expression.index(),
            context.call_path().map(|call| call.index()).collect(),
            indices.to_vec(),
        );
        if let Some(value) = self.visited.get(&key) {
            return value.clone();
        }
        // Retained proofs can join many paths. Bound the number of distinct
        // source projections, including active expressions marked unknown.
        if self.retained() && self.visited.len() >= 256 {
            return None;
        }
        self.visited.insert(key.clone(), None);
        let value = self.resolve_operation(expression, &context, indices);
        if self.retained() {
            self.visited.insert(key, value.clone());
        } else {
            self.visited.remove(&key);
        }
        value
    }

    fn resolve_operation(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
        indices: &[usize],
    ) -> Option<dae::DaeLiteral> {
        match self.view.expression(expression)?.operation() {
            dae::ExpressionOperation::Call {
                function,
                arguments,
                ..
            } => {
                let (result, nested) = if self.retained() {
                    context.enter_result(self.view, expression, retained_result)?
                } else {
                    context.call_result(self.view, expression)?
                };
                if matches!(self.purpose, Purpose::DomainPoint(_))
                    && !self.total_scalar_call(function, arguments, context)
                {
                    return None;
                }
                self.resolve(result, &nested, indices)
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder))
                if indices.is_empty() =>
            {
                let Purpose::DomainPoint(points) = self.purpose else {
                    return None;
                };
                crate::domain_point_integer(binder.domain(), binder.ordinal() as usize, points)
                    .ok()
                    .map(dae::DaeLiteral::Integer)
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => self.resolve(context.parameter_argument(parameter)?, context, indices),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                let variable = self.view.variable(parameter.into())?;
                if variable.is_tunable()
                    && let Purpose::Nominate(actual) = &mut self.purpose
                {
                    return actual(variable).map(dae::DaeLiteral::Real);
                }
                let binding = if self.retained() {
                    super::fixed_parameter_binding(variable)?
                } else if variable.role() == dae::VariableRole::Constant {
                    variable.binding()?
                } else {
                    return None;
                };
                self.resolve(binding, context, indices)
            }
            dae::ExpressionOperation::FunctionValue { definition, .. }
                if !matches!(self.purpose, Purpose::DomainPoint(_)) =>
            {
                self.resolve(definition.rhs(), context, indices)
            }
            dae::ExpressionOperation::FunctionConditionalOutput {
                conditional, value, ..
            } if self.retained() => self.assigned(conditional, value, context, indices),
            dae::ExpressionOperation::Conditional(operands) if self.retained() => {
                let choice = operands.conditional()?;
                self.consensus(
                    choice.branches(),
                    choice.fallback(),
                    context,
                    |this, expr| this.resolve(expr, context, indices),
                )
            }
            dae::ExpressionOperation::Conditional(operands) => {
                let branch = self.branch(operands, context)?;
                self.resolve(branch, context, indices)
            }
            dae::ExpressionOperation::Index { base, subscripts }
                if !matches!(self.purpose, Purpose::DomainPoint(_)) =>
            {
                let mut selected = self.indices(subscripts, context)?;
                selected.extend_from_slice(indices);
                self.resolve(base, context, &selected)
            }
            dae::ExpressionOperation::Field { base, field } if self.retained() => {
                let mut selected = vec![field as usize];
                selected.extend_from_slice(indices);
                self.resolve(base, context, &selected)
            }
            dae::ExpressionOperation::Record(fields) if self.retained() => {
                let (&field, remaining) = indices.split_first()?;
                self.resolve(fields.get(field)?, context, remaining)
            }
            dae::ExpressionOperation::Field { base, field }
                if matches!(self.purpose, Purpose::Branch) =>
            {
                let (field, nested) = context.projected_field(self.view, base, field)?;
                self.resolve(field, &nested, indices)
            }
            dae::ExpressionOperation::Array(elements)
                if !matches!(self.purpose, Purpose::DomainPoint(_)) =>
            {
                let (&index, remaining) = indices.split_first()?;
                self.resolve(elements.get(index)?, context, remaining)
            }
            operation if indices.is_empty() => self.scalar(operation, context),
            _ => None,
        }
    }

    fn retained(&self) -> bool {
        matches!(
            self.purpose,
            Purpose::RetainedBinding | Purpose::Nominate(_)
        )
    }

    // An unknown guard makes both its branch and the remainder reachable.
    // A proven true guard ends the choice, including after unknown guards.
    fn consensus<T>(
        &mut self,
        branches: impl Iterator<Item = (dae::ExprId<'dae>, T)>,
        fallback: T,
        context: &FunctionCallContext<'dae>,
        project: impl Fn(&mut Self, T) -> Option<dae::DaeLiteral>,
    ) -> Option<dae::DaeLiteral> {
        let mut common = None;
        let choices = branches.map(|(guard, branch)| (Some(guard), branch));
        for (guard, branch) in choices.chain([(None, fallback)]) {
            let last = match guard.map(|id| self.resolve(id, context, &[])) {
                Some(Some(dae::DaeLiteral::Boolean(false))) => continue,
                Some(Some(dae::DaeLiteral::Boolean(true))) | None => true,
                _ => false,
            };
            let value = project(self, branch)?;
            if common.as_ref().is_some_and(|previous| previous != &value) {
                return None;
            }
            if last {
                return Some(value);
            }
            common = Some(value);
        }
        None
    }

    fn assigned(
        &mut self,
        conditional: dae::FunctionConditionalId<'dae>,
        value: dae::FunctionValueId<'dae>,
        context: &FunctionCallContext<'dae>,
        indices: &[usize],
    ) -> Option<dae::DaeLiteral> {
        let choice = self.view.function_conditional(conditional)?;
        self.consensus(
            choice.conditions().zip(choice.branches()),
            choice.fallback(),
            context,
            |this, branch| match branch.outgoing(value)? {
                dae::FunctionAssignedState::Unassigned => None,
                dae::FunctionAssignedState::Assigned(id) => {
                    this.resolve(this.view.function_definition(id)?.rhs(), context, indices)
                }
                dae::FunctionAssignedState::Conditional { owner, value } => {
                    this.assigned(owner, value, context, indices)
                }
            },
        )
    }

    // A retained owner still executes every operand, including divisions.
    // Rounded arithmetic can never prove a structurally zero edge.
    fn retained_binary(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<dae::DaeLiteral> {
        use dae::BinaryOperator as Op;
        if !self.view.expression(lhs)?.value_type().is_scalar()
            || !self.view.expression(rhs)?.value_type().is_scalar()
        {
            return None;
        }
        match operator {
            Op::Multiply | Op::ElementwiseMultiply => (is_zero(self.resolve(lhs, context, &[]))
                || is_zero(self.resolve(rhs, context, &[])))
            .then_some(dae::DaeLiteral::Real(0.0)),
            Op::Divide | Op::ElementwiseDivide => {
                is_zero(self.resolve(lhs, context, &[])).then_some(dae::DaeLiteral::Real(0.0))
            }
            Op::Add | Op::ElementwiseAdd | Op::Subtract | Op::ElementwiseSubtract => {
                let left = self.resolve(lhs, context, &[])?;
                let right = self.resolve(rhs, context, &[])?;
                // A subtraction can cancel only with an exact comparison,
                // including any Integer-to-Real conversion.
                let cancels = matches!(operator, Op::Subtract | Op::ElementwiseSubtract)
                    && equal_numeric_literals(&left, &right);
                (cancels || (is_zero(Some(left)) && is_zero(Some(right))))
                    .then_some(dae::DaeLiteral::Real(0.0))
            }
            Op::And
            | Op::Or
            | Op::Equal
            | Op::NotEqual
            | Op::Less
            | Op::LessEqual
            | Op::Greater
            | Op::GreaterEqual => binary(
                operator,
                self.resolve(lhs, context, &[])?,
                self.resolve(rhs, context, &[])?,
            ),
            _ => None,
        }
    }

    fn total_scalar_call(
        &mut self,
        function: dae::FunctionId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let Some(callee) = self.view.function(function) else {
            return false;
        };
        callee.result_values().len() == 1
            && callee.result_types().iter().all(|kind| {
                self.view.value_type(kind).is_some_and(|kind| {
                    kind.is_scalar()
                        && matches!(
                            kind.scalar_type(),
                            dae::ScalarType::Integer | dae::ScalarType::Boolean
                        )
                })
            })
            && arguments
                .iter()
                .zip(callee.parameter_types().iter())
                .all(|(argument, kind)| {
                    let Some(kind) = self.view.value_type(kind).filter(|kind| kind.is_scalar())
                    else {
                        return false;
                    };
                    matches!(
                        (kind.scalar_type(), self.resolve(argument, context, &[])),
                        (dae::ScalarType::Integer, Some(dae::DaeLiteral::Integer(_)))
                            | (dae::ScalarType::Boolean, Some(dae::DaeLiteral::Boolean(_)))
                    )
                })
    }

    fn indices(
        &mut self,
        subscripts: dae::SubscriptsView<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<Vec<usize>> {
        subscripts
            .iter()
            .map(|subscript| {
                let dae::SubscriptView::Index { expression, .. } = subscript else {
                    return None;
                };
                let dae::DaeLiteral::Integer(index) = self.resolve(expression, context, &[])?
                else {
                    return None;
                };
                usize::try_from(index).ok()?.checked_sub(1)
            })
            .collect()
    }

    fn scalar(
        &mut self,
        operation: dae::ExpressionOperation<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<dae::DaeLiteral> {
        match operation {
            dae::ExpressionOperation::Literal(literal) => Some(literal.clone()),
            dae::ExpressionOperation::Unary { operator, operand } => {
                unary(operator, self.resolve(operand, context, &[])?)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } if self.retained() => {
                self.retained_binary(operator, lhs, rhs, context)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => binary(
                operator,
                self.resolve(lhs, context, &[])?,
                self.resolve(rhs, context, &[])?,
            ),
            _ => None,
        }
    }
}

fn unary(operator: dae::UnaryOperator, value: dae::DaeLiteral) -> Option<dae::DaeLiteral> {
    use dae::{DaeLiteral as Value, UnaryOperator as Op};
    match (operator, value) {
        (Op::Plus, value @ (Value::Integer(_) | Value::Real(_))) => Some(value),
        (Op::Negate, Value::Integer(value)) => value.checked_neg().map(Value::Integer),
        (Op::Negate, Value::Real(value)) if value.is_finite() => Some(Value::Real(-value)),
        (Op::Not, Value::Boolean(value)) => Some(Value::Boolean(!value)),
        _ => None,
    }
}

fn binary(
    operator: dae::BinaryOperator,
    lhs: dae::DaeLiteral,
    rhs: dae::DaeLiteral,
) -> Option<dae::DaeLiteral> {
    use dae::{BinaryOperator as Op, DaeLiteral as Value};
    match (lhs, rhs) {
        (Value::Integer(lhs), Value::Integer(rhs)) => integer_binary(operator, lhs, rhs),
        (Value::Enumeration(lhs), Value::Enumeration(rhs)) => {
            comparison(operator, lhs.cmp(&rhs)).map(Value::Boolean)
        }
        (Value::Boolean(lhs), Value::Boolean(rhs)) => match operator {
            Op::And => Some(Value::Boolean(lhs && rhs)),
            Op::Or => Some(Value::Boolean(lhs || rhs)),
            _ => comparison(operator, lhs.cmp(&rhs)).map(Value::Boolean),
        },
        (Value::Real(lhs), Value::Real(rhs)) => real_binary(operator, lhs, rhs),
        (Value::Real(lhs), Value::Integer(rhs)) => real_binary(operator, lhs, rhs as f64),
        (Value::Integer(lhs), Value::Real(rhs)) => real_binary(operator, lhs as f64, rhs),
        (Value::String(lhs), Value::String(rhs)) => {
            comparison(operator, lhs.cmp(&rhs)).map(Value::Boolean)
        }
        _ => None,
    }
}

fn integer_binary(operator: dae::BinaryOperator, lhs: i64, rhs: i64) -> Option<dae::DaeLiteral> {
    use dae::BinaryOperator as Op;
    let arithmetic = match operator {
        Op::Add | Op::ElementwiseAdd => IntegerBinaryOperator::Add,
        Op::Subtract | Op::ElementwiseSubtract => IntegerBinaryOperator::Sub,
        Op::Multiply | Op::ElementwiseMultiply => IntegerBinaryOperator::Mul,
        Op::Divide | Op::ElementwiseDivide => return real_binary(operator, lhs as f64, rhs as f64),
        _ => return comparison(operator, lhs.cmp(&rhs)).map(dae::DaeLiteral::Boolean),
    };
    eval_integer_binary(arithmetic, lhs, rhs).map(dae::DaeLiteral::Integer)
}

fn real_binary(operator: dae::BinaryOperator, lhs: f64, rhs: f64) -> Option<dae::DaeLiteral> {
    use dae::BinaryOperator as Op;
    if !lhs.is_finite() || !rhs.is_finite() {
        return None;
    }
    if let Some(value) = comparison(operator, lhs.partial_cmp(&rhs)?) {
        return Some(dae::DaeLiteral::Boolean(value));
    }
    if !matches!(
        operator,
        Op::Add
            | Op::Subtract
            | Op::Multiply
            | Op::Divide
            | Op::ElementwiseAdd
            | Op::ElementwiseSubtract
            | Op::ElementwiseMultiply
            | Op::ElementwiseDivide
    ) {
        return None;
    }
    let value = crate::numeric::binary(operator, lhs, rhs);
    value.is_finite().then_some(dae::DaeLiteral::Real(value))
}

fn comparison(operator: dae::BinaryOperator, ordering: std::cmp::Ordering) -> Option<bool> {
    use dae::BinaryOperator as Op;
    match operator {
        Op::Equal => Some(ordering.is_eq()),
        Op::NotEqual => Some(!ordering.is_eq()),
        Op::Less => Some(ordering.is_lt()),
        Op::LessEqual => Some(!ordering.is_gt()),
        Op::Greater => Some(ordering.is_gt()),
        Op::GreaterEqual => Some(!ordering.is_lt()),
        _ => None,
    }
}
