//! Same-tick definitions of algebraic coordinates from their matched rows.
//!
//! The shape-driven derivation in [`SameTickDefinitions`] recognises exact
//! definitions it can orient by form alone. A coordinate it does not recognise
//! is still written: the structural matching names the one row that solves
//! each algebraic scalar. Inside an event every equation holds at once (MLS
//! §8.6) and an ordinary same-instant read consumes this instant's value
//! (SPEC_0046 SDO-001/SDO-002), so such a coordinate must never be assumed
//! current at tick entry.
//!
//! This module admits a coordinate's matched rows as its exact definition when
//! every scalar has one row that states it explicitly (`x = value`, with
//! `value` not reading `x`), each at the row's own domain point. Every other
//! matched coordinate is recorded as
//! opaque with the reads of its rows, so a producer that reaches it fails
//! construction with [`SameTickOrderError::UnrefreshableRead`] instead of
//! observing a stale value. Admitted definitions that read one another form an
//! algebraic loop; the same-tick schedule rejects that cycle as it rejects any
//! cycle among exact definitions.

use super::*;
use crate::residual_normalization::equation_sides;

/// One ephemeral scalar view of the structurally matched row of an algebraic
/// scalar: the row's source expression, the selected component of it, and the
/// enclosing structured domain point.
#[derive(Clone)]
pub struct MatchedAlgebraicSource<'dae> {
    pub variable: dae::AlgebraicId<'dae>,
    pub scalar: usize,
    pub expression: dae::ExprId<'dae>,
    pub expression_scalar: usize,
    pub domain_point: Option<(dae::DomainId<'dae>, Vec<i64>)>,
}

/// Admit the matched rows of every algebraic coordinate the shape-driven
/// derivation left without a writer: exact where the row is explicit, opaque
/// otherwise.
pub(super) fn admit_matched_algebraic<'dae>(
    view: dae::DaeView<'dae>,
    sources: &DerivativeSources<'dae>,
    matched: impl IntoIterator<Item = MatchedAlgebraicSource<'dae>>,
    exact: &mut BTreeMap<u32, ExactDefinition<'dae>>,
    opaque: &mut BTreeMap<u32, OwnerReadViews>,
) -> Result<(), SameTickOrderError> {
    let mut rows = BTreeMap::<u32, Vec<MatchedAlgebraicSource<'dae>>>::new();
    for source in matched {
        let variable = dae::VariableId::from(source.variable).index();
        if !exact.contains_key(&variable) && !opaque.contains_key(&variable) {
            rows.entry(variable).or_default().push(source);
        }
    }
    for (variable, rows) in rows {
        match explicit_coordinate_definition(view, &rows) {
            Some(definition) => {
                exact.insert(variable, definition);
            }
            None => {
                let mut reads = OwnerReadViews::default();
                for row in &rows {
                    collect_writer_reads(view, row.expression, sources, &mut reads)?;
                }
                opaque.insert(variable, reads);
            }
        }
    }
    Ok(())
}

/// The exact definition of a coordinate whose every scalar has exactly one
/// explicit matched row: a plain definition for a scalar coordinate, one
/// element definition per scalar for an array.
fn explicit_coordinate_definition<'dae>(
    view: dae::DaeView<'dae>,
    rows: &[MatchedAlgebraicSource<'dae>],
) -> Option<ExactDefinition<'dae>> {
    let variable = rows.first()?.variable;
    let scalars = view
        .variable(dae::VariableId::from(variable))?
        .scalar_count();
    let mut elements = vec![None; scalars];
    for row in rows {
        let slot = elements.get_mut(row.scalar)?;
        if slot.is_some() {
            return None;
        }
        *slot = Some(explicit_element(view, row)?);
    }
    let elements = elements.into_iter().collect::<Option<Vec<_>>>()?;
    let first = *elements.first()?;
    Some(ExactDefinition {
        value: first.value,
        domain: first.domain,
        point: first.point,
        elements: (scalars > 1).then(|| elements.into()),
    })
}

/// The definition one matched row states for its scalar, if explicit: one
/// side is exactly that scalar and the other does not read its coordinate.
fn explicit_element<'dae>(
    view: dae::DaeView<'dae>,
    row: &MatchedAlgebraicSource<'dae>,
) -> Option<ElementDefinition<'dae>> {
    let residual = scalar_component(view, row.expression, row.expression_scalar)?;
    let (lhs, rhs) = equation_sides(view, residual)?;
    let (domain, binders) = match &row.domain_point {
        Some((domain, binders)) => (Some(*domain), binders.as_slice()),
        None => (None, &[][..]),
    };
    let target = (row.variable, row.scalar);
    let value = if selected_scalar(view, lhs, domain, binders) == Some(target) {
        rhs
    } else if selected_scalar(view, rhs, domain, binders) == Some(target) {
        lhs
    } else {
        return None;
    };
    let mut reads = BTreeSet::new();
    collect_same_instant_reads(view, value, &mut reads);
    if reads.contains(&dae::VariableId::from(row.variable).index()) {
        return None;
    }
    let point = match domain {
        Some(domain) => domain_ordinal(view, domain, binders)?,
        None => 0,
    };
    Some(ElementDefinition {
        value,
        domain,
        point,
    })
}

/// The scalar component `scalar` of a row expression: the expression itself
/// when it is scalar, or the matching element of a list of scalar rows (the
/// row-major projection of a `for` family).
fn scalar_component<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
) -> Option<dae::ExprId<'dae>> {
    let node = view.expression(expression)?;
    if node.value_type().scalar_count()? == 1 {
        return (scalar == 0).then_some(expression);
    }
    let dae::ExpressionOperation::Array(elements) = node.operation() else {
        return None;
    };
    let mut remaining = scalar;
    for element in elements.iter() {
        let count = view.expression(element)?.value_type().scalar_count()?;
        if remaining < count {
            return scalar_component(view, element, remaining);
        }
        remaining -= count;
    }
    None
}

/// The algebraic scalar a row side is exactly, at the row's domain point:
/// a coordinate, or one reached by integer subscripts of the domain binders
/// through lists of coordinates (`{a, b}[k]`) and array coordinates
/// (`x[k]`, `{p.x, q.x}[k][m]`). Returns the coordinate and its row-major
/// scalar.
fn selected_scalar<'dae>(
    view: dae::DaeView<'dae>,
    side: dae::ExprId<'dae>,
    domain: Option<dae::DomainId<'dae>>,
    binders: &[i64],
) -> Option<(dae::AlgebraicId<'dae>, usize)> {
    let (variable, subscripts) = selection(view, side, domain, binders)?;
    let dimensions = view
        .variable(dae::VariableId::from(variable))?
        .value_type()
        .dimensions();
    if subscripts.len() != dimensions.len() {
        return None;
    }
    subscripts
        .iter()
        .zip(dimensions)
        .try_fold(0usize, |flat, (&subscript, &extent)| {
            let index = usize::try_from(subscript.checked_sub(1)?).ok()?;
            let extent = usize::try_from(extent).ok()?;
            (index < extent).then(|| flat * extent + index)
        })
        .map(|flat| (variable, flat))
}

/// The coordinate an expression selects and the subscripts applied to it.
fn selection<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    domain: Option<dae::DomainId<'dae>>,
    binders: &[i64],
) -> Option<(dae::AlgebraicId<'dae>, Vec<i64>)> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
            Some((variable, Vec::new()))
        }
        dae::ExpressionOperation::Index { base, subscripts } => {
            let mut indices = subscripts
                .iter()
                .map(|subscript| match subscript {
                    dae::SubscriptView::Index { expression, .. } => {
                        binder_integer(view, domain, expression, binders)
                    }
                    _ => None,
                })
                .collect::<Option<std::collections::VecDeque<_>>>()?;
            let mut base = base;
            while let Some(dae::ExpressionOperation::Array(elements)) =
                view.expression(base).map(|node| node.operation())
            {
                let index = indices.pop_front()?;
                base = elements.get(usize::try_from(index.checked_sub(1)?).ok()?)?;
            }
            let (variable, mut applied) = selection(view, base, domain, binders)?;
            applied.extend(indices);
            Some((variable, applied))
        }
        _ => None,
    }
}

/// An integer subscript built from literals and the domain's own binders.
fn binder_integer<'dae>(
    view: dae::DaeView<'dae>,
    domain: Option<dae::DomainId<'dae>>,
    expression: dae::ExprId<'dae>,
    binders: &[i64],
) -> Option<i64> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => Some(*value),
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder))
            if Some(binder.domain()) == domain =>
        {
            binders
                .get(usize::try_from(binder.ordinal()).ok()?)
                .copied()
        }
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus,
            operand,
        } => binder_integer(view, domain, operand, binders),
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            operand,
        } => binder_integer(view, domain, operand, binders)?.checked_neg(),
        dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
            let lhs = binder_integer(view, domain, lhs, binders)?;
            let rhs = binder_integer(view, domain, rhs, binders)?;
            match operator {
                dae::BinaryOperator::Add => lhs.checked_add(rhs),
                dae::BinaryOperator::Subtract => lhs.checked_sub(rhs),
                dae::BinaryOperator::Multiply => lhs.checked_mul(rhs),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Row-major ordinal of a binder tuple in its structured domain.
fn domain_ordinal<'dae>(
    view: dae::DaeView<'dae>,
    domain: dae::DomainId<'dae>,
    binders: &[i64],
) -> Option<usize> {
    let structured = view.domain(domain)?.structured();
    let strides = structured.ordinal_strides().ok()?;
    if strides.len() != binders.len() || structured.binders.len() != binders.len() {
        return None;
    }
    structured
        .binders
        .iter()
        .zip(binders)
        .zip(strides)
        .try_fold(0usize, |ordinal, ((binder, value), stride)| {
            let offset = value.checked_sub(binder.lower)?;
            if binder.step == 0 || offset % binder.step != 0 {
                return None;
            }
            let position = usize::try_from(offset / binder.step).ok()?;
            ordinal.checked_add(position.checked_mul(stride)?)
        })
}
