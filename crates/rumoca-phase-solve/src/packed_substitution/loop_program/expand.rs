//! Resolve exact index expressions and expand small, statically bounded regions.

use super::{Index, IndexBindings, IndexTable, LoopProgram, Predicate, Real, Step};

pub(in crate::packed_substitution) fn expand_within(
    mut program: LoopProgram,
    budget: usize,
) -> LoopProgram {
    let mut expansion = Expansion {
        tables: &program.tables,
        remaining: budget,
        visits: budget.saturating_mul(4),
    };
    if let Some(body) = expansion.steps(&program.body, IndexBindings::new()) {
        program.body = body;
        program.tables.clear();
    }
    program
}

struct Expansion<'a> {
    tables: &'a [IndexTable],
    remaining: usize,
    visits: usize,
}

impl Expansion<'_> {
    fn steps(&mut self, body: &[Step], mut indices: IndexBindings) -> Option<Vec<Step>> {
        let mut result = Vec::new();
        for step in body {
            self.visits = self.visits.checked_sub(1)?;
            if let Step::LetIndex { name, value } = step {
                indices.insert(name, value.resolve(self.tables, &indices)?);
            } else {
                result.extend(self.step(step, &indices)?);
            }
        }
        Some(result)
    }

    fn step(&mut self, step: &Step, indices: &IndexBindings) -> Option<Vec<Step>> {
        use Step as S;
        if !matches!(
            step,
            S::Scope { .. } | S::Range { .. } | S::IfIndexLess { .. }
        ) {
            self.remaining = self.remaining.checked_sub(1)?;
        }
        let code = match step {
            S::Scope { body } => S::Scope {
                body: self.steps(body, indices.clone())?,
            },
            S::LetIndex { .. } => return None,
            S::LetReal { name, value } => S::LetReal {
                name,
                value: self.real(value, indices)?,
            },
            S::SetReal { name, value } => S::SetReal {
                name,
                value: self.real(value, indices)?,
            },
            S::Store {
                buffer,
                index,
                value,
            } => S::Store {
                buffer,
                index: self.index(index, indices)?,
                value: self.real(value, indices)?,
            },
            S::Range {
                name,
                first,
                end,
                reverse,
                stride,
                body,
                ..
            } => {
                let bounds =
                    first.resolve(self.tables, indices)?..end.resolve(self.tables, indices)?;
                if *stride == 0 || *reverse && bounds.len() % stride != 0 {
                    return None;
                }
                let points = bounds.step_by(*stride);
                return if *reverse {
                    self.iterations(name, points.rev(), body, indices)
                } else {
                    self.iterations(name, points, body, indices)
                };
            }
            S::If { test, body } => S::If {
                test: self.predicate(test, indices)?,
                body: self.steps(body, indices.clone())?,
            },
            S::IfIndexLess {
                left,
                right,
                body,
                otherwise,
            } => {
                let taken =
                    left.resolve(self.tables, indices)? < right.resolve(self.tables, indices)?;
                S::Scope {
                    body: self.steps(if taken { body } else { otherwise }, indices.clone())?,
                }
            }
            S::Require { test, rejected } => S::Require {
                test: self.predicate(test, indices)?,
                rejected: self.steps(rejected, indices.clone())?,
            },
        };
        Some(vec![code])
    }

    fn iterations(
        &mut self,
        name: &'static str,
        points: impl Iterator<Item = usize>,
        body: &[Step],
        indices: &IndexBindings,
    ) -> Option<Vec<Step>> {
        let mut result = Vec::new();
        let mut indices = indices.clone();
        for point in points {
            self.visits = self.visits.checked_sub(1)?;
            indices.insert(name, point);
            let body = self.steps(body, indices.clone())?;
            result.push(Step::Scope { body });
        }
        Some(result)
    }

    fn index(&self, expr: &Index, indices: &IndexBindings) -> Option<Index> {
        Some(Index::Literal(expr.resolve(self.tables, indices)?))
    }

    fn real(&self, expr: &Real, indices: &IndexBindings) -> Option<Real> {
        match expr {
            Real::Literal(_) | Real::Literal32(_) | Real::Local(_) => Some(expr.clone()),
            Real::Read(buffer, index) => Some(self.index(index, indices)?.read(buffer)),
            Real::Fma32(x, y, z) => Some(
                self.real(x, indices)?
                    .fma32(self.real(y, indices)?, self.real(z, indices)?),
            ),
            Real::ReciprocalSqrt32(x) => {
                Some(Real::ReciprocalSqrt32(Box::new(self.real(x, indices)?)))
            }
            Real::Negate(operand) => Some(self.real(operand, indices)?.negate()),
            Real::Binary(operator, left, right) => Some(
                self.real(left, indices)?
                    .binary(*operator, self.real(right, indices)?),
            ),
        }
    }

    fn predicate(&self, expr: &Predicate, indices: &IndexBindings) -> Option<Predicate> {
        match expr {
            Predicate::Compare(operator, left, right) => Some(
                self.real(left, indices)?
                    .compare(*operator, self.real(right, indices)?),
            ),
            Predicate::And(left, right) => Some(Predicate::And(
                Box::new(self.predicate(left, indices)?),
                Box::new(self.predicate(right, indices)?),
            )),
            Predicate::Or(left, right) => Some(Predicate::Or(
                Box::new(self.predicate(left, indices)?),
                Box::new(self.predicate(right, indices)?),
            )),
        }
    }
}
