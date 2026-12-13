//! Expose a scalar state fixed to zero by unconditional current balances.
//!
//! A source constraint can couple a state to the sum of a continuous vector
//! even when independent algebraic rows prove that sum is identically zero.
//! Formal offsets obtained from incidence alone may leave the constraint at
//! order zero. Replace the constraint by its isolated state before constructing
//! offsets. The replaced owner has coefficient one in the combination.
//! The proof uses algebraic rows alone, so they also recover the original owner.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_core::ComprehensionScalarView::RowMajorProjection;
use rumoca_ir_dae as dae;
use rumoca_ir_dae::ExpressionOperation as Op;

use super::exact_linear::{Rational, exact_literal};
use super::lc_repair::PlacedRepair;
use super::reconstruction::rebuild_with_replaced_row;
use crate::StructuralError;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Coordinate {
    Scalar(u32),
    Element(u32, u32),
    Sum(u32),
}

type Terms = BTreeMap<Coordinate, Rational>;

/// Make a hidden zero balance explicit for formal state selection, if the
/// checked source owns a reversible linear combination proving it.
pub fn expose_conserved_balance(model: &dae::Dae) -> Result<Option<dae::Dae>, StructuralError> {
    model
        .inspect(find_balance)
        .map(|repair| rebuild_with_replaced_row(model, &repair))
        .transpose()
}

fn find_balance(view: dae::DaeView<'_>) -> Option<PlacedRepair> {
    let candidates: Vec<_> = view
        .continuous_owners()
        .enumerate()
        .filter_map(|(ordinal, owner)| candidate(view, ordinal, owner))
        .collect();
    if candidates.is_empty() {
        return None;
    }
    let equations: Vec<_> = view
        .continuous_owners()
        .filter_map(|owner| algebraic_balance(view, owner))
        .collect();
    let mut reads = BTreeMap::<_, Vec<_>>::new();
    for (index, row) in equations.iter().enumerate() {
        for term in row.keys() {
            reads.entry(*term).or_default().push(index);
        }
    }
    candidates
        .into_iter()
        .find_map(|(repair, terms)| proved_zero(terms, &equations, &reads).then_some(repair))
}

fn candidate<'dae>(
    view: dae::DaeView<'dae>,
    owner_ordinal: usize,
    owner: dae::ContinuousOwnerView<'dae>,
) -> Option<(PlacedRepair, Terms)> {
    let dae::ContinuousOwnerView::Residual { equation, .. } = owner else {
        return None;
    };
    let provenance = equation.provenance();
    if provenance.origin() != dae::DaeProvenanceOrigin::Source {
        return None;
    }
    let residual = equation.residual();
    let Op::Binary { lhs, rhs, operator } = view.expression(residual)?.operation() else {
        return None;
    };
    if !matches!(
        operator,
        dae::BinaryOperator::Add | dae::BinaryOperator::Subtract
    ) {
        return None;
    }
    let (state, balance) = scalar_state(view, lhs)
        .map(|state| (state, rhs))
        .or_else(|| scalar_state(view, rhs).map(|state| (state, lhs)))?;
    let terms = affine_terms(view, balance, false)?;
    let terms = combine_complete_vectors(view, terms)?;
    if terms.is_empty() {
        return None;
    }
    Some((
        PlacedRepair {
            owner_ordinal,
            residual: residual.index(),
            owner_span: provenance.span(),
            constant: 0.0,
            terms: vec![(state.index(), 1.0)],
        },
        terms,
    ))
}

fn scalar_state<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let node = view.expression(root)?;
    if !node.value_type().is_scalar() || node.value_type().scalar_type() != dae::ScalarType::Real {
        return None;
    }
    match node.operation() {
        Op::Coordinate(dae::CoordinateView::State(_)) => Some(root),
        Op::Unary {
            operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
            operand,
        } => scalar_state(view, operand),
        Op::Binary {
            operator: dae::BinaryOperator::Multiply,
            lhs,
            rhs,
        } => nonzero_literal(view, lhs)
            .and_then(|_| scalar_state(view, rhs))
            .or_else(|| nonzero_literal(view, rhs).and_then(|_| scalar_state(view, lhs))),
        _ => None,
    }
}

fn nonzero_literal<'dae>(view: dae::DaeView<'dae>, expr: dae::ExprId<'dae>) -> Option<Rational> {
    let Op::Literal(value) = view.expression(expr)?.operation() else {
        return None;
    };
    exact_literal(value).filter(|value| !value.is_zero())
}

fn algebraic_balance<'dae>(
    view: dae::DaeView<'dae>,
    owner: dae::ContinuousOwnerView<'dae>,
) -> Option<Terms> {
    let (root, sum) = match owner {
        dae::ContinuousOwnerView::Residual { equation, .. } => (equation.residual(), false),
        dae::ContinuousOwnerView::Structured { family, .. } => {
            let domain = view.domain(family.domain())?;
            if family.scalar_view() != RowMajorProjection
                || domain.parent().is_some()
                || family.bodies().len() != 1
                || family.scalar_rows() != domain.scalar_count()
            {
                return None;
            }
            let body = family.bodies().iter().next()?;
            let node = view.expression(body)?;
            if node.value_type().dimensions().len() != 1
                || node.value_type().scalar_count() != Some(domain.scalar_count() as usize)
            {
                return None;
            }
            (body, true)
        }
    };
    let terms = combine_complete_vectors(view, affine_terms(view, root, sum)?)?;
    (!terms.is_empty()).then_some(terms)
}

fn affine_terms<'dae>(
    view: dae::DaeView<'dae>,
    expr: dae::ExprId<'dae>,
    sum: bool,
) -> Option<Terms> {
    let node = view.expression(expr)?;
    if node.binder_domain().is_some()
        || node.function_scope().is_some()
        || (sum && node.value_type().dimensions().len() != 1)
        || (!sum && !node.value_type().is_scalar())
    {
        return None;
    }
    match node.operation() {
        Op::Literal(dae::DaeLiteral::Integer(0) | dae::DaeLiteral::Real(0.0)) => Some(Terms::new()),
        Op::Coordinate(dae::CoordinateView::Algebraic(variable))
            if node.value_type().scalar_type() == dae::ScalarType::Real =>
        {
            let term = if sum {
                Coordinate::Sum(variable.index())
            } else {
                Coordinate::Scalar(variable.index())
            };
            Some(Terms::from([(term, Rational::ONE)]))
        }
        Op::Index { base, subscripts } if !sum => {
            let term = vector_element(view, base, subscripts)?;
            Some(Terms::from([(term, Rational::ONE)]))
        }
        Op::Unary { operator, operand } => {
            let mut terms = affine_terms(view, operand, sum)?;
            match operator {
                dae::UnaryOperator::Plus => {}
                dae::UnaryOperator::Negate => scale(&mut terms, Rational::integer(-1))?,
                dae::UnaryOperator::Not => return None,
            }
            Some(terms)
        }
        Op::Binary { operator, lhs, rhs } => combine_operands(view, sum, operator, [lhs, rhs]),
        Op::Builtin {
            builtin: dae::PureBuiltin::Sum,
            arguments,
        } if !sum => affine_terms(view, arguments.iter().next()?, true),
        Op::Builtin {
            builtin: dae::PureBuiltin::Zeros,
            arguments,
        } if sum => {
            // Only a checked vector of a literal extent is a removable zero.
            let [dimension] = node.value_type().dimensions() else {
                return None;
            };
            let extent = arguments.iter().next()?;
            let Op::Literal(dae::DaeLiteral::Integer(extent)) =
                view.expression(extent)?.operation()
            else {
                return None;
            };
            (u32::try_from(*extent).ok()? == *dimension).then(Terms::new)
        }
        Op::Array(operands) if sum => {
            let mut terms = Terms::new();
            for operand in operands.iter() {
                add_scaled(
                    &mut terms,
                    &affine_terms(view, operand, false)?,
                    Rational::ONE,
                )?;
            }
            Some(terms)
        }
        _ => None,
    }
}

fn combine_operands<'dae>(
    view: dae::DaeView<'dae>,
    sum: bool,
    operator: dae::BinaryOperator,
    [lhs, rhs]: [dae::ExprId<'dae>; 2],
) -> Option<Terms> {
    use dae::BinaryOperator::{Add, Divide, Multiply, Subtract};
    let factor = match operator {
        Add | Subtract => {
            let mut terms = affine_terms(view, lhs, sum)?;
            let factor = if operator == Add {
                Rational::ONE
            } else {
                Rational::integer(-1)
            };
            add_scaled(&mut terms, &affine_terms(view, rhs, sum)?, factor)?;
            return Some(terms);
        }
        Multiply if !sum => {
            if let Some(factor) = nonzero_literal(view, lhs) {
                let mut terms = affine_terms(view, rhs, false)?;
                scale(&mut terms, factor)?;
                return Some(terms);
            }
            nonzero_literal(view, rhs)?
        }
        Divide if !sum => Rational::ONE
            .checked_div(nonzero_literal(view, rhs)?)
            .ok()?,
        _ => return None,
    };
    let mut terms = affine_terms(view, lhs, false)?;
    scale(&mut terms, factor)?;
    Some(terms)
}

fn vector_element<'dae>(
    view: dae::DaeView<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<Coordinate> {
    let node = view.expression(base)?;
    if node.value_type().dimensions().len() != 1
        || node.value_type().scalar_type() != dae::ScalarType::Real
    {
        return None;
    }
    let Op::Coordinate(dae::CoordinateView::Algebraic(variable)) = node.operation() else {
        return None;
    };
    if subscripts.len() != 1 {
        return None;
    }
    let dae::SubscriptView::Index { expression, .. } = subscripts.iter().next()? else {
        return None;
    };
    let Op::Literal(dae::DaeLiteral::Integer(index)) = view.expression(expression)?.operation()
    else {
        return None;
    };
    let offset = u32::try_from(index.checked_sub(1)?).ok()?;
    ((offset as usize) < node.value_type().scalar_count()?)
        .then_some(Coordinate::Element(variable.index(), offset))
}

/// Coalesce exactly one read of each component, with one coefficient, into the
/// whole-vector sum. No tensor equation is expanded to discover terms.
fn combine_complete_vectors(view: dae::DaeView<'_>, mut terms: Terms) -> Option<Terms> {
    let mut vectors = BTreeMap::<_, Vec<_>>::new();
    for (&term, &coefficient) in &terms {
        if let Coordinate::Element(variable, _) = term {
            vectors
                .entry(variable)
                .or_default()
                .push((term, coefficient));
        }
    }
    for (variable, elements) in vectors {
        let declaration = view.variable(view.variable_id(variable as usize)?)?;
        let coefficient = elements.first()?.1;
        if declaration.value_type().scalar_count() != Some(elements.len())
            || elements.iter().any(|(_, factor)| *factor != coefficient)
        {
            continue;
        }
        for (element, _) in elements {
            terms.remove(&element);
        }
        add_scaled(
            &mut terms,
            &Terms::from([(Coordinate::Sum(variable), coefficient)]),
            Rational::ONE,
        )?;
    }
    Some(terms)
}

fn scale(terms: &mut Terms, factor: Rational) -> Option<()> {
    for coefficient in terms.values_mut() {
        *coefficient = coefficient.checked_mul(factor).ok()?;
    }
    Some(())
}

fn add_scaled(terms: &mut Terms, source: &Terms, factor: Rational) -> Option<()> {
    for (&term, &coefficient) in source {
        let addition = coefficient.checked_mul(factor).ok()?;
        let coefficient = terms.get(&term).copied().unwrap_or(Rational::ZERO);
        let combined = coefficient.checked_add(addition).ok()?;
        if combined.is_zero() {
            terms.remove(&term);
        } else {
            terms.insert(term, combined);
        }
    }
    Some(())
}

fn proved_zero(
    terms: Terms,
    equations: &[Terms],
    reads: &BTreeMap<Coordinate, Vec<usize>>,
) -> bool {
    reduction(terms, equations, reads).is_some_and(|remaining| remaining.is_empty())
}

fn reduction(
    terms: Terms,
    equations: &[Terms],
    reads: &BTreeMap<Coordinate, Vec<usize>>,
) -> Option<Terms> {
    let mut pending: Vec<_> = terms.keys().copied().collect();
    let mut visited = BTreeSet::new();
    let mut connected = BTreeSet::new();
    while let Some(term) = pending.pop() {
        if !visited.insert(term) {
            continue;
        }
        for &index in reads.get(&term).into_iter().flatten() {
            if connected.insert(index) {
                pending.extend(equations[index].keys().copied());
            }
        }
    }
    let mut pivots = BTreeMap::new();
    for index in connected {
        let row = reduce(equations[index].clone(), &pivots)?;
        if let Some((&pivot, _)) = row.last_key_value() {
            pivots.insert(pivot, row);
        }
    }
    reduce(terms, &pivots)
}

fn reduce(mut terms: Terms, pivots: &BTreeMap<Coordinate, Terms>) -> Option<Terms> {
    while let Some((&pivot, &coefficient)) = terms.last_key_value() {
        let Some(reference) = pivots.get(&pivot) else {
            break;
        };
        let factor = Rational::integer(-1)
            .checked_mul(coefficient)
            .ok()?
            .checked_div(reference[&pivot])
            .ok()?;
        add_scaled(&mut terms, reference, factor)?;
    }
    Some(terms)
}
