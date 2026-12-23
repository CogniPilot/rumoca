//! Exact linear dependence of a block's residual rows (the LC conversion).
//!
//! Matching decides a block's regularity from incidence alone. When one row is
//! an exact linear combination of the others in the block's unknowns, the block
//! is regular by structure and singular in value: the model's index is higher
//! than structural analysis found. This module proves such a dependence exactly
//! and gives the combination, so index reduction can be handed the lower-order
//! constraint the combination states.
//!
//! Only exactly provable dependence is reported. A row is read as an affine
//! form in the block's unknowns whose coefficients are rationals built from
//! literals: a decimal literal is its written value (the shortest decimal that
//! round-trips the stored f64, so `0.1` is `1/10`), and a coefficient that is a
//! parameter, or any other non-literal term, makes the row not exact. A row
//! that is not exact, or arithmetic that overflows, reports nothing, which can
//! only miss a repair; it can never invent a dependence.
//!
//! The reader is vector-aware: `x[k]` with a literal subscript is the column
//! of scalar `k` of `x`, and `sum(...)` of an array literal or of a whole
//! vector coordinate is the sum of its elements. A subexpression that reads
//! only states, parameters, inputs and time (such as `m*i0`) is one opaque
//! outside term with coefficient one: only the coefficients of the block
//! unknowns must be exact, and the term is placed as its own source
//! expression, never recomputed.
//!
//! Reference: G. Tan, N. S. Nedialkov and J. D. Pryce, "Conversion methods for
//! improving structural analysis of differential-algebraic equation systems",
//! BIT Numerical Mathematics 57 (2017) 845-865, doi:10.1007/s10543-017-0655-z.

pub(super) use rumoca_core::ClockRational as Rational;
use rumoca_ir_dae as dae;

/// A row as `constant + Σ coefficient·unknown + Σ coefficient·term`, where each
/// `term` is outside the block: a state, parameter or input coordinate, held
/// by one source expression that reads it, or one source subexpression that
/// reads only such coordinates and time.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct AffineRow<'dae> {
    pub(super) constant: Rational,
    /// One coefficient per block unknown, in block column order.
    pub(super) unknowns: Vec<Rational>,
    /// Terms outside the block with their exact coefficients, merged by key;
    /// each keeps one source expression that reads it.
    pub(super) terms: Vec<(OutsideTerm<'dae>, dae::ExprId<'dae>, Rational)>,
}

/// How a coordinate scalar enters a row: as the block column it is, or as a
/// known value outside the block (an earlier block's unknown). A coordinate
/// with no answer is outside only when it is a state, parameter or input.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Read {
    Unknown(usize),
    Known,
}

/// The key an outside term merges by: a coordinate, read wherever it appears,
/// or an opaque subexpression, merged only with itself.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum OutsideTerm<'dae> {
    Coordinate(dae::CoordinateView<'dae>),
    Expression(dae::ExprId<'dae>),
}

impl<'dae> AffineRow<'dae> {
    pub(super) fn zero(columns: usize) -> Self {
        Self {
            constant: Rational::ZERO,
            unknowns: vec![Rational::ZERO; columns],
            terms: Vec::new(),
        }
    }

    fn scaled(mut self, factor: Rational) -> Option<Self> {
        self.constant = self.constant.checked_mul(factor).ok()?;
        for coefficient in &mut self.unknowns {
            *coefficient = coefficient.checked_mul(factor).ok()?;
        }
        for (_, _, coefficient) in &mut self.terms {
            *coefficient = coefficient.checked_mul(factor).ok()?;
        }
        Some(self)
    }

    fn plus(mut self, other: Self) -> Option<Self> {
        self.constant = self.constant.checked_add(other.constant).ok()?;
        for (mine, theirs) in self.unknowns.iter_mut().zip(other.unknowns) {
            *mine = mine.checked_add(theirs).ok()?;
        }
        for (key, source, coefficient) in other.terms {
            match self
                .terms
                .iter_mut()
                .find(|(existing, _, _)| *existing == key)
            {
                Some((_, _, existing)) => *existing = existing.checked_add(coefficient).ok()?,
                None => self.terms.push((key, source, coefficient)),
            }
        }
        self.terms
            .retain(|(_, _, coefficient)| !coefficient.is_zero());
        Some(self)
    }

    /// The exact constant this row is, when it has no unknown and no term.
    fn as_constant(&self) -> Option<Rational> {
        (self.terms.is_empty() && self.unknowns.iter().all(|c| c.is_zero()))
            .then_some(self.constant)
    }
}

/// The exact affine form of `root` in the block unknowns that `column` names
/// (the block column of a coordinate's scalar, or `None` for one outside the
/// block). `None` when the row is not exactly affine in those unknowns.
pub(super) fn exact_affine_row<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    let expression = view.expression(root)?;
    if expression.binder_domain().is_some() || expression.function_scope().is_some() {
        return None;
    }
    match expression.operation() {
        dae::ExpressionOperation::Literal(literal) => {
            let mut row = AffineRow::zero(columns);
            row.constant = exact_literal(literal)?;
            Some(row)
        }
        dae::ExpressionOperation::Coordinate(coordinate) => {
            if !expression.value_type().is_scalar() {
                return None;
            }
            coordinate_row(root, (coordinate, 0, false), columns, column)
        }
        dae::ExpressionOperation::Index { base, subscripts } => {
            let (coordinate, scalar) = vector_element(view, base, subscripts)?;
            coordinate_row(root, (coordinate, scalar, true), columns, column)
        }
        dae::ExpressionOperation::Builtin {
            builtin: dae::PureBuiltin::Sum,
            arguments,
        } => {
            let mut arguments = arguments.iter();
            let (Some(argument), None) = (arguments.next(), arguments.next()) else {
                return None;
            };
            sum_row(view, root, argument, columns, column)
        }
        dae::ExpressionOperation::Unary { operator, operand } => {
            let inner = exact_affine_row(view, operand, columns, column)?;
            match operator {
                dae::UnaryOperator::Plus => Some(inner),
                dae::UnaryOperator::Negate => inner.scaled(Rational::integer(-1)),
                dae::UnaryOperator::Not => None,
            }
        }
        dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
            binary_row(view, operator, (lhs, rhs), columns, column)
                .or_else(|| opaque_row(view, root, columns, column))
        }
        _ => None,
    }
}

/// The exact affine form of element `element` of the one-dimensional vector
/// `root`, read element-wise: a vector coordinate's scalar, element-wise
/// sums and negations, scaling by a literal, an array literal's operand, and
/// `fill`/`zeros`. An element of an outside vector has no source expression of
/// its own to place, so it is not exact.
pub(super) fn exact_affine_element<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    element: u32,
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    use dae::BinaryOperator::{Add, Divide, Multiply, Subtract};
    let expression = view.expression(root)?;
    if expression.binder_domain().is_some()
        || expression.function_scope().is_some()
        || expression.value_type().dimensions().len() != 1
        || element as usize >= expression.value_type().scalar_count()?
    {
        return None;
    }
    let vector = |operand| exact_affine_element(view, operand, element, columns, column);
    let scalar_factor = |operand: dae::ExprId<'dae>| {
        view.expression(operand)?
            .value_type()
            .is_scalar()
            .then(|| exact_affine_row(view, operand, columns, column)?.as_constant())
            .flatten()
    };
    match expression.operation() {
        dae::ExpressionOperation::Coordinate(coordinate) => {
            let Read::Unknown(index) = column(coordinate, element)? else {
                return None;
            };
            let mut row = AffineRow::zero(columns);
            *row.unknowns.get_mut(index)? = Rational::integer(1);
            Some(row)
        }
        dae::ExpressionOperation::Array(operands) => exact_affine_row(
            view,
            operands.iter().nth(element as usize)?,
            columns,
            column,
        ),
        dae::ExpressionOperation::Unary { operator, operand } => match operator {
            dae::UnaryOperator::Plus => vector(operand),
            dae::UnaryOperator::Negate => vector(operand)?.scaled(Rational::integer(-1)),
            dae::UnaryOperator::Not => None,
        },
        dae::ExpressionOperation::Binary { operator, lhs, rhs } => match operator {
            Add | Subtract => {
                let right = vector(rhs)?;
                let right = if operator == Subtract {
                    right.scaled(Rational::integer(-1))?
                } else {
                    right
                };
                vector(lhs)?.plus(right)
            }
            Multiply => match (scalar_factor(lhs), scalar_factor(rhs)) {
                (Some(factor), _) => vector(rhs)?.scaled(factor),
                (_, Some(factor)) => vector(lhs)?.scaled(factor),
                _ => None,
            },
            Divide => {
                let divisor = scalar_factor(rhs).filter(|divisor| !divisor.is_zero())?;
                vector(lhs)?.scaled(Rational::integer(1).checked_div(divisor).ok()?)
            }
            _ => None,
        },
        dae::ExpressionOperation::Builtin {
            builtin: dae::PureBuiltin::Fill,
            arguments,
        } => {
            let value = arguments.iter().next()?;
            view.expression(value)?
                .value_type()
                .is_scalar()
                .then(|| exact_affine_row(view, value, columns, column))
                .flatten()
        }
        dae::ExpressionOperation::Builtin {
            builtin: dae::PureBuiltin::Zeros,
            ..
        } => Some(AffineRow::zero(columns)),
        _ => None,
    }
}

/// One coordinate scalar read by `root`: its block column, or an outside term.
/// A whole scalar coordinate merges with its other reads; an element of an
/// outside vector is an opaque term held by its own read.
fn coordinate_row<'dae>(
    root: dae::ExprId<'dae>,
    (coordinate, scalar, element): (dae::CoordinateView<'dae>, u32, bool),
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    let mut row = AffineRow::zero(columns);
    match column(coordinate, scalar) {
        Some(Read::Unknown(index)) => *row.unknowns.get_mut(index)? = Rational::integer(1),
        Some(Read::Known) => {
            let key = if element {
                OutsideTerm::Expression(root)
            } else {
                OutsideTerm::Coordinate(coordinate)
            };
            row.terms.push((key, root, Rational::integer(1)));
        }
        None if is_outside_term(coordinate) => {
            let key = if element {
                OutsideTerm::Expression(root)
            } else {
                OutsideTerm::Coordinate(coordinate)
            };
            row.terms.push((key, root, Rational::integer(1)));
        }
        None => return None,
    }
    Some(row)
}

/// `sum(argument)`: the sum of an array literal's scalar operands, or of every
/// scalar of a whole vector coordinate; an outside-only sum is one opaque term.
fn sum_row<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    argument: dae::ExprId<'dae>,
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    let node = view.expression(argument)?;
    if node.value_type().dimensions().len() != 1 {
        return None;
    }
    let mut total = AffineRow::zero(columns);
    match node.operation() {
        dae::ExpressionOperation::Array(operands) => {
            for operand in operands.iter() {
                total = total.plus(exact_affine_row(view, operand, columns, column)?)?;
            }
            Some(total)
        }
        dae::ExpressionOperation::Coordinate(coordinate) => {
            let count = u32::try_from(node.value_type().scalar_count()?).ok()?;
            let mut outside = false;
            for scalar in 0..count {
                match column(coordinate, scalar) {
                    Some(Read::Unknown(index)) => {
                        let coefficient = total.unknowns.get_mut(index)?;
                        *coefficient = coefficient.checked_add(Rational::integer(1)).ok()?;
                    }
                    Some(Read::Known) => outside = true,
                    None if is_outside_term(coordinate) => outside = true,
                    None => return None,
                }
            }
            if !outside {
                return Some(total);
            }
            // Part of the vector is outside the block: exact only when all of it is.
            (total.as_constant() == Some(Rational::ZERO))
                .then(|| opaque_row(view, root, columns, column))
                .flatten()
        }
        _ => opaque_row(view, root, columns, column),
    }
}

/// The scalar a literal subscript reads from a one-dimensional coordinate.
fn vector_element<'dae>(
    view: dae::DaeView<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<(dae::CoordinateView<'dae>, u32)> {
    let node = view.expression(base)?;
    if node.value_type().dimensions().len() != 1 || subscripts.len() != 1 {
        return None;
    }
    let dae::ExpressionOperation::Coordinate(coordinate) = node.operation() else {
        return None;
    };
    let dae::SubscriptView::Index { expression, .. } = subscripts.iter().next()? else {
        return None;
    };
    let dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(index)) =
        view.expression(expression)?.operation()
    else {
        return None;
    };
    let offset = u32::try_from(index.checked_sub(1)?).ok()?;
    ((offset as usize) < node.value_type().scalar_count()?).then_some((coordinate, offset))
}

/// Whether every one of `count` scalars of `coordinate` is a known read.
fn every_scalar_known<'dae>(
    coordinate: dae::CoordinateView<'dae>,
    count: Option<usize>,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> bool {
    count.is_some_and(|count| {
        (0..count).all(|scalar| {
            u32::try_from(scalar)
                .is_ok_and(|scalar| column(coordinate, scalar) == Some(Read::Known))
        })
    })
}

/// `root` as one opaque outside term, when it is a scalar arithmetic
/// expression that reads only states, parameters, inputs, time and values
/// `column` calls known.
fn opaque_row<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    if !view.expression(root)?.value_type().is_scalar() {
        return None;
    }
    let mut outside = true;
    dae::for_each_expression(view, root, |_, node| {
        outside &= node.binder_domain().is_none()
            && node.function_scope().is_none()
            && match node.operation() {
                dae::ExpressionOperation::Literal(_) => true,
                dae::ExpressionOperation::Coordinate(coordinate) => {
                    is_outside_term(coordinate)
                        || coordinate == dae::CoordinateView::Time
                        || every_scalar_known(coordinate, node.value_type().scalar_count(), column)
                }
                dae::ExpressionOperation::Unary { operator, .. } => {
                    operator != dae::UnaryOperator::Not
                }
                dae::ExpressionOperation::Binary { operator, .. } => matches!(
                    operator,
                    dae::BinaryOperator::Add
                        | dae::BinaryOperator::Subtract
                        | dae::BinaryOperator::Multiply
                        | dae::BinaryOperator::Divide
                ),
                _ => false,
            };
    });
    outside.then(|| {
        let mut row = AffineRow::zero(columns);
        row.terms
            .push((OutsideTerm::Expression(root), root, Rational::integer(1)));
        row
    })
}

fn binary_row<'dae>(
    view: dae::DaeView<'dae>,
    operator: dae::BinaryOperator,
    (lhs, rhs): (dae::ExprId<'dae>, dae::ExprId<'dae>),
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    use dae::BinaryOperator::{Add, Divide, Multiply, Subtract};
    match operator {
        Add | Subtract => {
            let left = exact_affine_row(view, lhs, columns, column)?;
            let right = exact_affine_row(view, rhs, columns, column)?;
            let right = if operator == Subtract {
                right.scaled(Rational::integer(-1))?
            } else {
                right
            };
            left.plus(right)
        }
        Multiply => {
            let left = exact_affine_row(view, lhs, columns, column)?;
            let right = exact_affine_row(view, rhs, columns, column)?;
            match (left.as_constant(), right.as_constant()) {
                (Some(factor), _) => right.scaled(factor),
                (_, Some(factor)) => left.scaled(factor),
                // A product of two non-constant factors is not an exact affine
                // form; the row is left as today.
                _ => None,
            }
        }
        Divide => {
            let left = exact_affine_row(view, lhs, columns, column)?;
            let divisor = exact_affine_row(view, rhs, columns, column)?.as_constant();
            match divisor {
                Some(divisor) if !divisor.is_zero() => {
                    let inverse = Rational::integer(1).checked_div(divisor).ok()?;
                    left.scaled(inverse)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

/// A coordinate outside the block that a repaired row may keep as a term: a
/// state, a parameter or an input, each the same at every evaluation of the
/// row. Anything else makes the row not exact.
fn is_outside_term(coordinate: dae::CoordinateView<'_>) -> bool {
    matches!(
        coordinate,
        dae::CoordinateView::State(_)
            | dae::CoordinateView::Parameter(_)
            | dae::CoordinateView::Input(_)
    )
}

/// A literal's exact value: an Integer as itself, a Real as its written
/// decimal, read as the shortest decimal that round-trips the stored f64 (so
/// `0.1` is `1/10` and `0.3333333333333333` is that decimal, not `1/3`).
pub(super) fn exact_literal(literal: &dae::DaeLiteral) -> Option<Rational> {
    match literal {
        dae::DaeLiteral::Integer(value) => Some(Rational::integer(i128::from(*value))),
        dae::DaeLiteral::Real(value) => exact_decimal(*value),
        _ => None,
    }
}

/// `value` as `digits · 10^exponent` from its shortest round-trip scientific
/// form; `None` when that does not fit the rational's range.
fn exact_decimal(value: f64) -> Option<Rational> {
    if !value.is_finite() {
        return None;
    }
    let written = format!("{value:e}");
    let (mantissa, exponent) = written.split_once('e')?;
    let exponent: i32 = exponent.parse().ok()?;
    // The mantissa is `d` or `d.ddd` (with an optional sign): its digits with
    // the decimal point removed, and how many of them follow the point.
    let fraction_digits = mantissa
        .find('.')
        .map_or(0, |point| mantissa.len() - point - 1);
    let digits: i128 = mantissa.replace('.', "").parse().ok()?;
    let scale = exponent.checked_sub(i32::try_from(fraction_digits).ok()?)?;
    let power = 10_i128.checked_pow(scale.unsigned_abs())?;
    if scale >= 0 {
        Some(Rational::integer(digits.checked_mul(power)?))
    } else {
        Rational::new(digits, power).ok()
    }
}

/// An exact left null vector of the rows' unknown-coefficient matrix, when the
/// rows are linearly dependent in the unknowns: `Σ cᵢ·rowᵢ` then reaches no
/// unknown. `None` when the rows are independent or the arithmetic overflows.
pub(super) fn exact_dependence(rows: &[AffineRow<'_>]) -> Option<Vec<Rational>> {
    let columns = rows.first()?.unknowns.len();
    // Eliminate on [A | I]; a zero row of the reduced A gives its combination.
    let mut reduced: Vec<(Vec<Rational>, Vec<Rational>)> = rows
        .iter()
        .enumerate()
        .map(|(index, row)| {
            let mut identity = vec![Rational::ZERO; rows.len()];
            identity[index] = Rational::integer(1);
            (row.unknowns.clone(), identity)
        })
        .collect();
    let mut pivot_row = 0;
    for pivot_column in 0..columns {
        let Some(found) = (pivot_row..reduced.len())
            .find(|&candidate| !reduced[candidate].0[pivot_column].is_zero())
        else {
            continue;
        };
        reduced.swap(pivot_row, found);
        let pivot = reduced[pivot_row].0[pivot_column];
        for other in 0..reduced.len() {
            if other == pivot_row || reduced[other].0[pivot_column].is_zero() {
                continue;
            }
            let factor = reduced[other].0[pivot_column].checked_div(pivot).ok()?;
            let (source_coefficients, source_combination) = reduced[pivot_row].clone();
            let (coefficients, combination) = &mut reduced[other];
            for (target, source) in coefficients.iter_mut().zip(&source_coefficients) {
                *target = target.checked_sub(source.checked_mul(factor).ok()?).ok()?;
            }
            for (target, source) in combination.iter_mut().zip(&source_combination) {
                *target = target.checked_sub(source.checked_mul(factor).ok()?).ok()?;
            }
        }
        pivot_row += 1;
    }
    reduced
        .into_iter()
        .skip(pivot_row)
        .find(|(coefficients, _)| coefficients.iter().all(|c| c.is_zero()))
        .map(|(_, combination)| combination)
}

/// `Σ cᵢ·rowᵢ`, which reaches no unknown when `combination` is a dependence.
pub(super) fn combined_row<'dae>(
    rows: &[AffineRow<'dae>],
    combination: &[Rational],
) -> Option<AffineRow<'dae>> {
    let columns = rows.first()?.unknowns.len();
    let mut sum = AffineRow::zero(columns);
    for (row, &factor) in rows.iter().zip(combination) {
        if !factor.is_zero() {
            sum = sum.plus(row.clone().scaled(factor)?)?;
        }
    }
    sum.unknowns.iter().all(|c| c.is_zero()).then_some(sum)
}

#[cfg(test)]
mod tests {
    use super::{Rational, exact_decimal};

    fn ratio(num: i128, den: i128) -> Rational {
        Rational::new(num, den).unwrap()
    }

    #[test]
    fn a_real_literal_is_its_written_decimal() {
        assert_eq!(exact_decimal(0.1), Some(ratio(1, 10)));
        assert_eq!(exact_decimal(-2.5e-3), Some(ratio(-1, 400)));
        assert_eq!(
            exact_decimal(3.0e10),
            Some(Rational::integer(30_000_000_000))
        );
        assert_eq!(exact_decimal(0.0), Some(Rational::integer(0)));
        // The shortest round-trip decimal, never the simplest nearby rational.
        assert_eq!(
            exact_decimal(0.333_333_333_333_333_3),
            Some(ratio(3_333_333_333_333_333, 10_000_000_000_000_000))
        );
        assert_ne!(exact_decimal(1.0 / 3.0), Some(ratio(1, 3)));
        assert_eq!(exact_decimal(f64::NAN), None);
        assert_eq!(exact_decimal(1e300), None);
    }
}
