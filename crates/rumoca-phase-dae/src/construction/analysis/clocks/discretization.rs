//! MLS §16.8.2. Expand supported continuous partitions into
//! ordinary clocked equations before the model acquires any DAE state or
//! history coordinates. The clock proof is repeated on those equations.

mod constraints;
mod initial;
mod inverse;

use super::*;

type Key = (InstanceId, u32);

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(in crate::construction) enum SolverMethod {
    ExplicitEuler,
    ImplicitEuler,
}

pub(super) fn solver_clock(
    source: ClockPlan,
    method: &Expression,
    constants: &EvalContext,
    span: Span,
) -> Result<ClockPlan, ToDaeError> {
    let ClockSchedule::Periodic {
        lattice,
        method: None,
    } = source.schedule
    else {
        return Err(invalid_clock_operator(
            "Clock",
            "one periodic source must own the solver method",
            span,
        ));
    };
    let Ok(EvalValue::String(value)) = eval_expr(method, constants) else {
        return Err(invalid_clock_operator(
            "Clock",
            "solverMethod must be a parameter-evaluable String",
            span,
        ));
    };
    let method = match value.as_str() {
        "ExplicitEuler" => SolverMethod::ExplicitEuler,
        "ImplicitEuler" => SolverMethod::ImplicitEuler,
        _ => return Err(unsupported("expected ExplicitEuler or ImplicitEuler", span)),
    };
    Ok(ClockPlan {
        schedule: ClockSchedule::Periodic {
            lattice,
            method: Some(method),
        },
        constructor_span: span,
    })
}

fn unsupported(detail: &str, span: Span) -> ToDaeError {
    ToDaeError::unsupported_flat("discretized clocked partition", detail, span)
}

impl ClockPlan {
    fn method(self) -> Option<SolverMethod> {
        match self.schedule {
            ClockSchedule::Periodic { method, .. } => method,
            ClockSchedule::Event { .. } => None,
        }
    }
}

impl ClockDomainAnalysis {
    /// A derivative left over in a clocked partition must never enter the
    /// continuous state set, even for a clock with no explicit method.
    pub(in crate::construction::analysis) fn require_discrete_equations(
        &self,
        flat: &flat::Model,
    ) -> Result<(), ToDaeError> {
        if self.equation_owners.is_empty() {
            return Ok(());
        }
        for (row, equation) in flat.equations.iter().enumerate() {
            if self.equation_owners.contains_key(&row)
                && let Some(span) = derivative_span(flat, &equation.residual)
            {
                return Err(unsupported(
                    "der() needs a supported periodic solverMethod",
                    span,
                ));
            }
        }
        Ok(())
    }
}

pub(in crate::construction::analysis) fn discretize(
    prepared: &mut Cow<'_, flat::Model>,
    clocks: &ClockAnalysis,
    constants: &EvalContext,
) -> Result<(), ToDaeError> {
    if !clocks.plans.values().any(|plan| plan.method().is_some()) {
        return Ok(());
    }
    let flat = prepared.as_ref();
    let roles = analyze_model_roles(flat, &clocks.sampled_targets)?;
    let domains = analyze_clock_domains(flat, &roles.variables, clocks, constants)?;
    let mut initial = initial::Conditions::collect(flat, &domains, &roles, constants)?;
    let rates = clocked_rates(flat, &domains, &roles)?;
    if rates.is_empty() {
        return Ok(());
    }
    let mut updates = constraints::recover(flat, &domains, &roles, &rates, &initial, constants);
    for ode in &rates {
        if updates.contains_key(&ode.row) {
            continue;
        }
        let start = initial.take(ode.state, ode.span)?;
        let residual = ode.tick_equation(start, flat, &domains)?;
        updates.insert(ode.row, residual);
    }
    let flat = prepared.to_mut();
    RowChange::Replaced.retire(&mut flat.structured_equations, updates.keys())?;
    for (row, residual) in updates {
        flat.equations[row].residual = residual;
    }
    initial.consume(flat)
}

enum RowChange {
    Replaced,
    Removed,
}

impl RowChange {
    /// A derivative template ceases to describe a loop once every scalar
    /// view has its own clocked equation. Never leave an interior placeholder
    /// without its template. Rebase later initial families on row removal.
    fn retire<'a>(
        self,
        families: &mut Vec<flat::StructuredEquationFamily>,
        changed: impl Iterator<Item = &'a usize>,
    ) -> Result<(), ToDaeError> {
        if families.is_empty() {
            return Ok(());
        }
        let mut indices: Vec<_> = changed.copied().collect();
        indices.sort_unstable();
        let mut retained = Vec::new();
        for mut family in std::mem::take(families) {
            let invalid = || {
                unsupported(
                    "solver clock requires a complete scalar equation family",
                    family.span,
                )
            };
            let range = family.materialized_rows().ok_or_else(invalid)?;
            let before = indices.partition_point(|&row| row < range.start);
            let count = indices[before..].partition_point(|&row| row < range.end);
            if count != 0 && (count != range.len() || !complete(&family)) {
                return Err(invalid());
            }
            if count != 0 {
                continue;
            }
            if matches!(self, Self::Removed) {
                family.first_equation_index =
                    range.start.checked_sub(before).ok_or_else(invalid)?;
            }
            retained.push(family);
        }
        *families = retained;
        Ok(())
    }
}

fn complete(family: &flat::StructuredEquationFamily) -> bool {
    family.interiors_materialized()
        || (family.interiors == flat::FamilyInteriors::StateDerivative
            && family.domain.corner_ordinals().is_ok_and(|corners| {
                family
                    .domain
                    .scalar_count()
                    .is_ok_and(|n| n == corners.len())
            }))
}

fn clocked_rates<'flat>(
    flat: &'flat flat::Model,
    domains: &ClockDomainAnalysis,
    roles: &ModelRoles,
) -> Result<Vec<Ode<'flat>>, ToDaeError> {
    let mut rates = Vec::new();
    let mut states = HashSet::new();
    for (row, equation) in flat.equations.iter().enumerate() {
        let Some(clock) = domains.equation_owners.get(&row) else {
            continue;
        };
        let Some(span) = derivative_span(flat, &equation.residual) else {
            continue;
        };
        let method = clock
            .method()
            .ok_or_else(|| unsupported("der() needs a supported periodic solverMethod", span))?;
        let ode = Ode::from_equation(flat, row, method, span)?;
        if !matches!(
            roles.variables.get(&ode.state.variable.name),
            Some(PlannedRole::State)
        ) || !states.insert(ode.state.key())
        {
            return Err(unsupported(
                "expected one derivative definition per clocked state",
                span,
            ));
        }
        rates.push(ode);
    }
    Ok(rates)
}

struct Ode<'flat> {
    row: usize,
    method: SolverMethod,
    state: Coordinate<'flat>,
    coordinate: &'flat Expression,
    rate: &'flat Expression,
    span: Span,
}

impl<'flat> Ode<'flat> {
    fn from_equation(
        flat: &'flat flat::Model,
        row: usize,
        method: SolverMethod,
        span: Span,
    ) -> Result<Self, ToDaeError> {
        let equation = &flat.equations[row];
        let invalid = || unsupported("expected a scalar equation der(x) = f(x, u)", span);
        let (left, right) = subtraction_operands(&equation.residual).ok_or_else(invalid)?;
        for (derivative, rate) in [(left, right), (right, left)] {
            if let Expression::BuiltinCall {
                function: BuiltinFunction::Der,
                args,
                ..
            } = derivative
                && let [coordinate] = args.as_slice()
                && let Some(state) = Coordinate::select(flat, coordinate)
                && derivative_span(flat, rate).is_none()
            {
                return Ok(Self {
                    row,
                    method,
                    state,
                    coordinate,
                    rate,
                    span,
                });
            }
        }
        Err(invalid())
    }

    fn tick_equation(
        &self,
        start: Option<Expression>,
        flat: &flat::Model,
        domains: &ClockDomainAnalysis,
    ) -> Result<Expression, ToDaeError> {
        let span = self.span;
        let state = self.coordinate.clone();
        let previous = call(BuiltinFunction::Previous, vec![state.clone()], span);
        let rate = match self.method {
            SolverMethod::ImplicitEuler => self.rate.clone(),
            SolverMethod::ExplicitEuler => {
                previous_rate(flat, domains, self.rate).ok_or_else(|| {
                    unsupported(
                        "cannot prove a previous-tick derivative for this expression",
                        span,
                    )
                })?
            }
        };
        let interval = call(BuiltinFunction::Interval, vec![], span);
        let increment = binary(OpBinary::Mul, interval, rate, span);
        let initial = start.unwrap_or_else(|| previous.clone());
        let next = binary(OpBinary::Add, previous, increment, span);
        let value = Expression::If {
            branches: vec![(call(BuiltinFunction::FirstTick, vec![], span), initial)],
            else_branch: Box::new(next),
            span,
        };
        Ok(binary(OpBinary::Sub, state, value, span))
    }
}

/// For a pure arithmetic rate, evaluate the same expression tree over the
/// previous tick's coordinates. A time read, call or nested clock operator
/// would require retaining a separate derivative sample.
fn previous_rate(
    flat: &flat::Model,
    domains: &ClockDomainAnalysis,
    rate: &Expression,
) -> Option<Expression> {
    let previous = |expr| previous_rate(flat, domains, expr);
    match rate {
        Expression::Literal { .. } => Some(rate.clone()),
        Expression::VarRef { span, .. } => {
            let variable = Coordinate::select(flat, rate)?.variable;
            if domains
                .coordinate_owners
                .contains_key(&variable.instance_id)
            {
                Some(call(BuiltinFunction::Previous, vec![rate.clone()], *span))
            } else if matches!(
                variable.variability,
                Variability::Parameter(_) | Variability::Constant(_)
            ) {
                Some(rate.clone())
            } else {
                None
            }
        }
        Expression::Binary { op, lhs, rhs, span } => {
            Some(binary(op.clone(), previous(lhs)?, previous(rhs)?, *span))
        }
        Expression::Unary { op, rhs, span } => Some(Expression::Unary {
            op: op.clone(),
            rhs: Box::new(previous(rhs)?),
            span: *span,
        }),
        _ => None,
    }
}

#[derive(Clone, Copy)]
struct Coordinate<'flat> {
    variable: &'flat flat::Variable,
    offset: u32,
}

impl<'flat> Coordinate<'flat> {
    fn select(flat: &'flat flat::Model, expr: &Expression) -> Option<Self> {
        let Expression::VarRef {
            name, subscripts, ..
        } = expr
        else {
            return None;
        };
        let variable = flat.variables.get(name.var_name())?;
        // Flat connection equations refer to a declared endpoint without
        // necessarily carrying a separate occurrence on the reference.
        if name
            .instance_id()
            .is_some_and(|id| id != variable.instance_id)
        {
            return None;
        }
        let indices = subscripts
            .iter()
            .map(|s| when_elements::parameter_index(flat, s));
        let offset = scalar_offset(variable, indices)?;
        Some(Self { variable, offset })
    }

    fn key(self) -> Key {
        (self.variable.instance_id, self.offset)
    }

    fn fixed(self) -> bool {
        self.variable.fixed_scalar(self.offset as usize) == Some(true)
    }
}

fn call(function: BuiltinFunction, args: Vec<Expression>, span: Span) -> Expression {
    Expression::BuiltinCall {
        function,
        args,
        span,
    }
}

fn binary(op: OpBinary, lhs: Expression, rhs: Expression, span: Span) -> Expression {
    Expression::Binary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span,
    }
}
