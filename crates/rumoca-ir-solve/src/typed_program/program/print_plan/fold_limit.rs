//! Turn a checked monotone continuation into the limit of a counted loop.

mod span;

use rumoca_core::StructuredIndexBinder;
use serde::Serialize;

use super::super::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolveOperation as Op,
    SolveRegisterId as Register, SolveSlotId, SolveStorageClass, TypedProgram,
};
use crate::{SolveIntegerDomain, SolveScalarType, SolveValueKind};

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct FoldLimit {
    /// A representable one-past value for the static domain.
    end: i64,
    span: Option<span::CursorSpan>,
    comparison: Compare,
    bound: Bound,
    guard: Option<usize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Bound {
    operand: Operand,
    adjustment: Option<Adjustment>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Adjustment {
    operator: Binary,
    amount: i64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
enum Operand {
    Capture(usize),
    Literal(i64),
}

impl FoldLimit {
    /// Whether the limit counts a cursor the transition advances, rather
    /// than the binder.
    pub(super) const fn counts_cursor(&self) -> bool {
        self.span.is_some()
    }

    pub(super) fn of(operation: &Op) -> Option<Self> {
        let Op::Fold {
            domain,
            initial,
            transition,
            captures,
            continuation: Some(predicate),
            ..
        } = operation
        else {
            return None;
        };
        let [axis] = domain.binders.as_slice() else {
            return None;
        };
        let end = loop_end(axis)?;
        let first = initial.len();
        let proof = Predicate {
            body: predicate.body(),
            captures,
            first,
        };
        let (comparison, bound, guard, input) = proof.limit()?;
        let span = if input == first + captures.len() {
            None
        } else {
            if input >= first || axis.lower != 1 || axis.step != 1 || comparison != Compare::Less {
                return None;
            }
            let step = Predicate {
                body: transition.body(),
                captures,
                first,
            };
            Some(step.span(input)?)
        };
        let ends_loop = if axis.step > 0 {
            matches!(comparison, Compare::Less | Compare::LessEqual)
        } else {
            matches!(comparison, Compare::Greater | Compare::GreaterEqual)
        };
        ends_loop.then_some(Self {
            end,
            span,
            comparison,
            bound,
            guard,
        })
    }
}

/// The enclosing register a fold's continuation bounds its only binder by,
/// when that continuation is exactly `binder <= capture` on an ascending
/// unit-step domain from 1: the fold passes `1..=min(upper, capture)`.
#[must_use]
pub fn fold_rows_through_capture(operation: &Op) -> Option<usize> {
    let limit = FoldLimit::of(operation)?;
    let Op::Fold { domain, .. } = operation else {
        return None;
    };
    let [axis] = domain.binders.as_slice() else {
        return None;
    };
    let Bound {
        operand: Operand::Capture(register),
        adjustment: None,
    } = limit.bound
    else {
        return None;
    };
    (limit.span.is_none()
        && limit.guard.is_none()
        && limit.comparison == Compare::LessEqual
        && (axis.lower, axis.step) == (1, 1))
        .then_some(register)
}

/// A loop with zero passes never evaluates its continuation. An induction
/// variable that cannot advance after the last pass keeps the counted form.
fn loop_end(axis: &StructuredIndexBinder) -> Option<i64> {
    let (start, end, step) = (
        i128::from(axis.lower),
        i128::from(axis.upper),
        i128::from(axis.step),
    );
    let distance = (end - start) * step.signum();
    if distance < 0 || step == 0 {
        return None;
    }
    let passes = distance / step.abs() + 1;
    i64::try_from(start + passes * step).ok()
}

/// For each finite loop axis, certify that its induction variable can advance
/// past the last iteration without overflowing. Empty or extreme spans keep
/// their separate counter, whose last iteration does not advance the index.
pub(super) fn static_axis_ends(operation: &Op) -> Option<Vec<Option<i64>>> {
    let (Op::Map { domain, .. } | Op::Fold { domain, .. }) = operation else {
        return None;
    };
    let ends = domain.binders.iter().map(loop_end).collect::<Vec<_>>();
    ends.iter().any(Option::is_some).then_some(ends)
}

struct Predicate<'a> {
    body: &'a TypedProgram,
    captures: &'a [Register],
    first: usize,
}

impl Predicate<'_> {
    fn limit(&self) -> Option<(Compare, Bound, Option<usize>, usize)> {
        let (store, operations) = self.body.operations().split_last()?;
        let Op::Store { slot, source } = store.operation() else {
            return None;
        };
        if self.body.slots()[slot.index()].storage() != SolveStorageClass::Output {
            return None;
        }
        let mut adjustments = 0;
        for issued in operations {
            match issued.operation() {
                Op::Load { slot, .. } if self.input(*slot).is_some() => {}
                // An assigned-region interface imports all its state captures.
                // A tag used in the predicate would need a separate operation
                // to read it, which this monotone bound proof does not admit.
                Op::AssignedState {
                    operation: crate::SolveAssignedStateOperation::Input { .. },
                } => {}
                Op::Constant { .. } | Op::Compare { .. } | Op::Select { .. } => {}
                Op::Binary {
                    operator: Binary::Add | Binary::Subtract,
                    ..
                } => adjustments += 1,
                _ => return None,
            }
        }
        let (test, guard) = self.test(*source)?;
        let (comparison, bound, input) = self.comparison(test)?;
        // The adjustment, even under an eager Select, can fail. Refuse any
        // extra arithmetic, including arithmetic whose result is unread.
        (adjustments == usize::from(bound.adjustment.is_some()))
            .then_some((comparison, bound, guard, input))
    }

    fn test(&self, source: Register) -> Option<(Register, Option<usize>)> {
        match self.definition(source)? {
            Op::Select {
                condition,
                if_true,
                if_false,
                ..
            } if self.literal(*if_false) == Some(SolveValueKind::Boolean(false)) => {
                Some((*if_true, Some(self.capture(*condition)?)))
            }
            Op::Compare { .. } => Some((source, None)),
            _ => None,
        }
    }

    fn comparison(&self, test: Register) -> Option<(Compare, Bound, usize)> {
        let Op::Compare {
            operator, lhs, rhs, ..
        } = self.definition(test)?
        else {
            return None;
        };
        let varying = |r| {
            self.loaded_input(r)
                .filter(|&i| i < self.first || i == self.first + self.captures.len())
        };
        if let Some(input) = varying(*lhs) {
            Some((*operator, self.bound(*rhs)?, input))
        } else {
            Some((reverse(*operator), self.bound(*lhs)?, varying(*rhs)?))
        }
    }

    fn bound(&self, register: Register) -> Option<Bound> {
        let ty = &self.body.register_types()[register.index()];
        if !ty.dimensions().is_empty()
            || ty.element_type() != SolveScalarType::Integer(SolveIntegerDomain::FULL)
        {
            return None;
        }
        if let Op::Binary {
            operator, lhs, rhs, ..
        } = self.definition(register)?
        {
            let SolveValueKind::Integer(amount) = self.literal(*rhs)? else {
                return None;
            };
            return Some(Bound {
                operand: self.operand(*lhs)?,
                adjustment: Some(Adjustment {
                    operator: *operator,
                    amount,
                }),
            });
        }
        Some(Bound {
            operand: self.operand(register)?,
            adjustment: None,
        })
    }

    fn operand(&self, register: Register) -> Option<Operand> {
        if let Some(SolveValueKind::Integer(value)) = self.literal(register) {
            Some(Operand::Literal(value))
        } else {
            self.capture(register).map(Operand::Capture)
        }
    }

    fn capture(&self, register: Register) -> Option<usize> {
        let index = self.loaded_input(register)?.checked_sub(self.first)?;
        self.captures.get(index).map(|capture| capture.index())
    }

    fn literal(&self, register: Register) -> Option<SolveValueKind> {
        let Op::Constant { value, .. } = self.definition(register)? else {
            return None;
        };
        Some(value.kind())
    }

    fn loaded_input(&self, register: Register) -> Option<usize> {
        let Op::Load { slot, .. } = self.definition(register)? else {
            return None;
        };
        self.input(*slot)
    }

    fn input(&self, slot: SolveSlotId) -> Option<usize> {
        // Region construction validates a leading, ordered input interface.
        (self.body.slots().get(slot.index())?.storage() == SolveStorageClass::Input)
            .then_some(slot.index())
    }

    fn definition(&self, register: Register) -> Option<&Op> {
        self.body.operations().iter().find_map(|issued| {
            let operation = issued.operation();
            let mut found = false;
            operation.visit_output_registers(|output| found |= output == register);
            found.then_some(operation)
        })
    }
}

fn reverse(operator: Compare) -> Compare {
    match operator {
        Compare::Less => Compare::Greater,
        Compare::LessEqual => Compare::GreaterEqual,
        Compare::Greater => Compare::Less,
        Compare::GreaterEqual => Compare::LessEqual,
        Compare::Equal | Compare::NotEqual => operator,
    }
}
