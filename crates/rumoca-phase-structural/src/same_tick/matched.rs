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
//! This module admits a matched row as an exact definition when the row states
//! the matched scalar explicitly (`x = value`, with `value` not reading `x`),
//! at the row's own domain point. Every other matched coordinate is recorded as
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
        let scalar_coordinate = view
            .variable(dae::VariableId::from(rows[0].variable))
            .is_some_and(|node| node.scalar_count() == 1);
        let definition = match rows.as_slice() {
            [row] if scalar_coordinate && row.scalar == 0 => explicit_definition(view, row),
            _ => None,
        };
        match definition {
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

/// The exact definition a matched row states for its scalar, if explicit.
fn explicit_definition<'dae>(
    view: dae::DaeView<'dae>,
    row: &MatchedAlgebraicSource<'dae>,
) -> Option<ExactDefinition<'dae>> {
    let residual = scalar_component(view, row.expression, row.expression_scalar)?;
    let (lhs, rhs) = equation_sides(view, residual)?;
    let (domain, binders) = match &row.domain_point {
        Some((domain, binders)) => (Some(*domain), binders.as_slice()),
        None => (None, &[][..]),
    };
    let value = if denotes(view, lhs, row.variable, domain, binders) {
        rhs
    } else if denotes(view, rhs, row.variable, domain, binders) {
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
    Some(ExactDefinition {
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

/// Whether a row side is exactly the scalar coordinate `variable` at the
/// row's domain point: the coordinate itself, or a list of coordinates indexed
/// by integer subscripts of the domain binders.
fn denotes<'dae>(
    view: dae::DaeView<'dae>,
    side: dae::ExprId<'dae>,
    variable: dae::AlgebraicId<'dae>,
    domain: Option<dae::DomainId<'dae>>,
    binders: &[i64],
) -> bool {
    let mut selected = side;
    if let Some(dae::ExpressionOperation::Index { base, subscripts }) =
        view.expression(side).map(|node| node.operation())
    {
        selected = base;
        for subscript in subscripts.iter() {
            let dae::SubscriptView::Index { expression, .. } = subscript else {
                return false;
            };
            let Some(position) = binder_integer(view, domain, expression, binders) else {
                return false;
            };
            let Some(dae::ExpressionOperation::Array(elements)) =
                view.expression(selected).map(|node| node.operation())
            else {
                return false;
            };
            let Some(element) = position
                .checked_sub(1)
                .and_then(|index| usize::try_from(index).ok())
                .and_then(|index| elements.get(index))
            else {
                return false;
            };
            selected = element;
        }
    }
    matches!(
        view.expression(selected).map(|node| node.operation()),
        Some(dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(target)))
            if target == variable
    )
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
