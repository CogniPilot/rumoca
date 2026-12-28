//! State-space reduction for explicit solver clocks (MLS §16.8.2).
//!
//! For a value equality x = y, advancing x and y independently can leave
//! the constraint surface. Keep the equality and the independent state x.
//! Equating their slopes determines either a missing input, or another
//! dependent state whose slope then determines the input. All recovered
//! values are current-tick equations, including at the first tick.

mod tangent;

use super::*;
use inverse::Scale;
use rumoca_core::{ExpressionRewriter, StateSelect};

pub(super) fn recover(
    flat: &flat::Model,
    domains: &ClockDomainAnalysis,
    roles: &ModelRoles,
    rates: &[Ode<'_>],
    initial: &initial::Conditions,
    constants: &EvalContext,
) -> HashMap<usize, Expression> {
    let mut result = HashMap::new();
    let mut visited = HashSet::new();
    for ode in rates {
        if ode.method != SolverMethod::ExplicitEuler || initial.determines(ode.state) {
            continue;
        }
        let clock = domains.equation_owners[&ode.row];
        if !visited.insert(clock) {
            continue;
        }
        let partition = Partition {
            flat,
            domains,
            roles,
            clock,
            initial,
            constants,
        };
        if let Some(rows) = partition.reduce(rates) {
            result.extend(rows);
        }
    }
    result
}

struct Partition<'a> {
    flat: &'a flat::Model,
    domains: &'a ClockDomainAnalysis,
    roles: &'a ModelRoles,
    clock: ClockPlan,
    initial: &'a initial::Conditions,
    constants: &'a EvalContext,
}

#[derive(Clone, Copy)]
enum Source<'a> {
    State(&'a Ode<'a>),
    Definition(&'a Expression),
}

struct System<'a> {
    partition: &'a Partition<'a>,
    aliases: HashMap<Key, Key>,
    sources: HashMap<Key, Source<'a>>,
    free: HashMap<Key, &'a Ode<'a>>,
}

impl<'a> Partition<'a> {
    fn key(&self, expr: &Expression) -> Option<Key> {
        let key = Coordinate::select(self.flat, expr)?.key();
        (self.domains.coordinate_owners.get(&key.0) == Some(&self.clock)).then_some(key)
    }

    fn owns(&self, row: usize) -> bool {
        self.domains.equation_owners.get(&row) == Some(&self.clock)
    }

    fn can_define(&self, target: Coordinate<'_>) -> bool {
        let var = target.variable;
        self.domains.coordinate_owners.get(&var.instance_id) == Some(&self.clock)
            && var.state_select != StateSelect::Always
            && matches!(
                self.roles.variables.get(&var.name),
                Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output)
            )
    }

    fn reduce(&'a self, rates: &'a [Ode<'a>]) -> Option<HashMap<usize, Expression>> {
        let mut copies = Vec::new();
        let mut definitions = Vec::new();
        for (row, equation) in self.flat.equations.iter().enumerate() {
            if !self.owns(row) || derivative_span(self.flat, &equation.residual).is_some() {
                continue;
            }
            let (lhs, rhs) = subtraction_operands(&equation.residual)?;
            match (self.key(lhs), self.key(rhs)) {
                (Some(x), Some(y)) => copies.push((x, y)),
                (Some(x), None) => definitions.push((x, rhs)),
                (None, Some(y)) => definitions.push((y, lhs)),
                _ => return None,
            }
        }
        let mut system = System {
            partition: self,
            aliases: aliases(&copies)?,
            sources: HashMap::new(),
            free: HashMap::new(),
        };
        for (key, expr) in definitions {
            system.define(key, Source::Definition(expr))?;
        }
        let mut dependent = Vec::new();
        for ode in rates.iter().filter(|ode| self.owns(ode.row)) {
            let key = system.root(ode.state.key());
            if self.initial.determines(ode.state) {
                system.define(key, Source::State(ode))?;
                continue;
            }
            if ode.state.variable.state_select == StateSelect::Always
                || system.free.insert(key, ode).is_some()
            {
                return None;
            }
            dependent.push(ode);
        }
        system.solve(&dependent)
    }
}

fn aliases(copies: &[(Key, Key)]) -> Option<HashMap<Key, Key>> {
    let mut members = HashMap::new();
    let mut keys = Vec::new();
    for &(x, y) in copies {
        for key in [x, y] {
            members.entry(key).or_insert_with(|| {
                keys.push(key);
                keys.len() - 1
            });
        }
    }
    let mut sets = DisjointDomains::new(keys.len());
    for &(x, y) in copies {
        let (a, b) = (members[&x], members[&y]);
        if sets.find(a) == sets.find(b) {
            return None;
        }
        sets.union(a, b);
    }
    Some(
        members
            .into_iter()
            .map(|(key, index)| (key, keys[sets.find(index)]))
            .collect(),
    )
}

impl<'a> System<'a> {
    fn root(&self, key: Key) -> Key {
        self.aliases.get(&key).copied().unwrap_or(key)
    }

    fn define(&mut self, key: Key, source: Source<'a>) -> Option<()> {
        let root = self.root(key);
        self.sources.insert(root, source).is_none().then_some(())
    }

    fn solve(&self, dependent: &[&Ode<'_>]) -> Option<HashMap<usize, Expression>> {
        let mut rows = HashMap::new();
        let mut determined = HashSet::new();
        for ode in dependent {
            let key = self.root(ode.state.key());
            let Some(Source::State(anchor)) = self.sources.get(&key) else {
                continue;
            };
            let rate = anchor.rate;
            let (next, equation) = self.recover(ode.rate, rate, None, Scale::Constant, ode.span)?;
            if !determined.insert(next) || rows.insert(ode.row, equation).is_some() {
                return None;
            }
            let Some(auxiliary) = self.free.get(&next) else {
                continue;
            };
            let left = self.tangent(ode.rate)?;
            let right = self.tangent(rate)?;
            let (input, equation) =
                self.recover(&left, &right, Some(next), Scale::AtTick, auxiliary.span)?;
            if self.free.contains_key(&input)
                || !determined.insert(input)
                || rows.insert(auxiliary.row, equation).is_some()
            {
                return None;
            }
        }
        (rows.len() == dependent.len()).then_some(rows)
    }

    fn recover(
        &self,
        left: &Expression,
        right: &Expression,
        known: Option<Key>,
        scale: Scale,
        span: Span,
    ) -> Option<(Key, Expression)> {
        let mut target = None;
        self.find_unknown(left, known, &mut target)?;
        let on_left = target.is_some();
        self.find_unknown(right, known, &mut target)?;
        let (expr, key) = target?;
        let (output, value) = if on_left {
            (left, right)
        } else {
            (right, left)
        };
        let result = inverse::isolate(
            self.partition.flat,
            self.partition.constants,
            key,
            output,
            value.clone(),
            scale,
        )?;
        let result = Independent(self).rewrite_expression(&result);
        Some((
            self.root(key),
            binary(OpBinary::Sub, expr.clone(), result, span),
        ))
    }

    fn find_unknown<'b>(
        &self,
        expr: &'b Expression,
        known: Option<Key>,
        target: &mut Option<(&'b Expression, Key)>,
    ) -> Option<()> {
        match expr {
            Expression::Literal { .. } => (),
            Expression::VarRef { .. } => {
                let c = Coordinate::select(self.partition.flat, expr)?;
                if matches!(
                    c.variable.variability,
                    Variability::Parameter(_) | Variability::Constant(_)
                ) {
                    return Some(());
                }
                let key = self.root(c.key());
                if known == Some(key) || self.sources.contains_key(&key) {
                    return Some(());
                }
                if !self.partition.can_define(c) || target.replace((expr, c.key())).is_some() {
                    return None;
                }
            }
            Expression::Binary {
                op: OpBinary::Add | OpBinary::Sub | OpBinary::Mul | OpBinary::Div,
                lhs,
                rhs,
                ..
            } => {
                self.find_unknown(lhs, known, target)?;
                self.find_unknown(rhs, known, target)?;
            }
            Expression::Unary {
                op: OpUnary::Minus | OpUnary::Plus,
                rhs,
                ..
            } => self.find_unknown(rhs, known, target)?,
            Expression::BuiltinCall {
                function: BuiltinFunction::Exp,
                args,
                ..
            } => {
                let [arg] = args.as_slice() else {
                    return None;
                };
                self.find_unknown(arg, known, target)?;
            }
            _ => return None,
        }
        Some(())
    }
}

/// Express the recovered values directly in the independent coordinates.
/// The original equality still supplies the dependent coordinate itself.
struct Independent<'a>(&'a System<'a>);

impl ExpressionRewriter for Independent<'_> {
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        if let Some(coordinate) = Coordinate::select(self.0.partition.flat, expr)
            && let Some(Source::State(state)) = self.0.sources.get(&self.0.root(coordinate.key()))
        {
            return state.coordinate.clone();
        }
        self.walk_expression(expr)
    }

    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }
}
