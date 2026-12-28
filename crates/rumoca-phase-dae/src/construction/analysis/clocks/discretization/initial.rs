//! Transfer scalar initial conditions to the first tick. A fixed start
//! supplies previous(x). An equation setting the initial output of a
//! controller can instead determine x from the input sampled at that tick.

use super::*;

#[derive(Default)]
pub(super) struct Conditions {
    values: HashMap<(InstanceId, u32), (Expression, usize)>,
    rows: HashSet<usize>,
}

impl Conditions {
    pub(super) fn collect(
        flat: &flat::Model,
        domains: &ClockDomainAnalysis,
        roles: &ModelRoles,
        constants: &EvalContext,
    ) -> Result<Self, ToDaeError> {
        let mut result = Self::default();
        for (row, equation) in flat.initial_equations.iter().enumerate() {
            let incidence = expression_clock_incidence(&equation.residual, flat, &roles.variables);
            let has_method = |id| {
                domains
                    .coordinate_owners
                    .get(id)
                    .and_then(|clock| clock.method())
                    .is_some()
            };
            if !incidence.variables.iter().any(|(id, _)| has_method(id)) {
                continue;
            }
            let Some((target, value)) = initial_assignment(flat, equation, constants) else {
                return Err(unsupported(
                    "expected a scalar initial value for a clocked state or output",
                    equation.span,
                ));
            };
            let initial = if roles.states.contains(&target.variable.name) {
                Some((target, value.clone()))
            } else if target.variable.dims.is_empty() {
                output_state(flat, domains, roles, constants, target.variable, value)
            } else {
                None
            };
            let Some((state, value)) = initial else {
                return Err(unsupported(
                    "initial output must uniquely determine one scalar state",
                    equation.span,
                ));
            };
            if state.fixed() || result.values.insert(state.key(), (value, row)).is_some() {
                return Err(unsupported(
                    "clocked state has conflicting initial conditions",
                    equation.span,
                ));
            }
            result.rows.insert(row);
        }
        Ok(result)
    }

    pub(super) fn take(
        &mut self,
        state: Coordinate<'_>,
        span: Span,
    ) -> Result<Option<Expression>, ToDaeError> {
        match self.values.remove(&state.key()) {
            Some((value, _)) => Ok(Some(value)),
            None if state.fixed() => Ok(None),
            None => Err(unsupported(
                "clocked state needs a fixed start or an initial equation",
                span,
            )),
        }
    }

    pub(super) fn consume(self, flat: &mut flat::Model) -> Result<(), ToDaeError> {
        if let Some(row) = self.values.values().map(|(_, row)| *row).min() {
            return Err(unsupported(
                "no clocked derivative owns this initial condition",
                flat.initial_equations[row].span,
            ));
        }
        if !self.rows.is_empty() {
            flat.initial_equations = std::mem::take(&mut flat.initial_equations)
                .into_iter()
                .enumerate()
                .filter_map(|(row, equation)| (!self.rows.contains(&row)).then_some(equation))
                .collect();
        }
        Ok(())
    }
}

fn initial_assignment<'flat>(
    flat: &'flat flat::Model,
    equation: &'flat flat::Equation,
    constants: &EvalContext,
) -> Option<(Coordinate<'flat>, &'flat Expression)> {
    let (left, right) = subtraction_operands(&equation.residual)?;
    for (target, value) in [(left, right), (right, left)] {
        if let Some(variable) = Coordinate::select(flat, target)
            && eval_expr(value, constants).is_ok_and(|value| value.is_numeric())
        {
            return Some((variable, value));
        }
    }
    None
}

fn output_state<'flat>(
    flat: &'flat flat::Model,
    domains: &ClockDomainAnalysis,
    roles: &ModelRoles,
    constants: &EvalContext,
    target: &flat::Variable,
    value: &Expression,
) -> Option<(Coordinate<'flat>, Expression)> {
    let clock = domains.coordinate_owners.get(&target.instance_id)?;
    let mut solution = None;
    for (row, equation) in flat.equations.iter().enumerate() {
        if domains.equation_owners.get(&row) != Some(clock) {
            continue;
        }
        let Some(output) = determining_value(&equation.residual, &target.name) else {
            continue;
        };
        let mut names = Vec::new();
        output.collect_var_refs(flat, &mut names);
        let mut states = names.iter().filter(|name| roles.states.contains(*name));
        let Some(name) = states.next() else { continue };
        if states.next().is_some() || solution.is_some() {
            return None;
        }
        let variable = flat.variables.get(name)?;
        let offset = scalar_offset(variable, std::iter::empty())?;
        let state = Coordinate { variable, offset };
        let initial = isolate(flat, constants, name, output, value.clone())?;
        solution = Some((state, initial));
    }
    solution
}

/// Invert only single-occurrence arithmetic with a provably nonzero scale.
/// Leave the original parameters and current clocked inputs in the result.
fn isolate(
    flat: &flat::Model,
    constants: &EvalContext,
    state: &VarName,
    output: &Expression,
    value: Expression,
) -> Option<Expression> {
    if names_variable(output, state) {
        return Some(value);
    }
    let Expression::Binary { op, lhs, rhs, span } = output else {
        return None;
    };
    let reads =
        |expr: &Expression| expr.contains_subexpression(flat, |part| names_variable(part, state));
    let (inner, other, left) = match (reads(lhs), reads(rhs)) {
        (true, false) => (lhs, rhs, true),
        (false, true) => (rhs, lhs, false),
        _ => return None,
    };
    let other = other.as_ref().clone();
    let inverse = match op {
        OpBinary::Add => binary(OpBinary::Sub, value, other, *span),
        OpBinary::Sub if left => binary(OpBinary::Add, value, other, *span),
        OpBinary::Sub => binary(OpBinary::Sub, other, value, *span),
        OpBinary::Mul | OpBinary::Div if left || *op == OpBinary::Mul => {
            let scale = eval_expr(&other, constants).ok()?.to_real()?;
            if !scale.is_finite() || scale == 0.0 {
                return None;
            }
            let inverse = if *op == OpBinary::Mul {
                OpBinary::Div
            } else {
                OpBinary::Mul
            };
            binary(inverse, value, other, *span)
        }
        _ => return None,
    };
    isolate(flat, constants, state, inner, inverse)
}
