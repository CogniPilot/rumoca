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
        elements: Some(elements.into()),
    })
}

/// The definition one matched row states for its scalar, if explicit: one
/// side is exactly that scalar and the other does not read its coordinate.
fn explicit_element<'dae>(
    view: dae::DaeView<'dae>,
    row: &MatchedAlgebraicSource<'dae>,
) -> Option<ElementDefinition<'dae>> {
    let (residual, scalar) = expression_component(view, row.expression, row.expression_scalar)?;
    let (lhs, rhs) = equation_sides(view, residual)?;
    let shape = |expression| view.expression(expression).map(|node| node.value_type());
    if shape(lhs)?.dimensions() != shape(rhs)?.dimensions() {
        return None;
    }
    let domain_point = row
        .domain_point
        .as_ref()
        .map(|(domain, binders)| (*domain, binders.as_slice()));
    let target = (row.variable, row.scalar);
    let value = if selected_scalar(view, lhs, scalar, domain_point) == Some(target) {
        rhs
    } else if selected_scalar(view, rhs, scalar, domain_point) == Some(target) {
        lhs
    } else {
        return None;
    };
    let mut reads = BTreeSet::new();
    collect_same_instant_reads(view, value, &mut reads);
    if reads.contains(&dae::VariableId::from(row.variable).index()) {
        return None;
    }
    let point = match domain_point {
        Some((domain, binders)) => view
            .domain(domain)?
            .structured()
            .ordinal_of(binders)
            .ok()??,
        None => 0,
    };
    Some(ElementDefinition {
        value,
        domain: domain_point.map(|(domain, _)| domain),
        point,
        expression_scalar: scalar,
    })
}

/// The leaf expression and local component of an explicit list or tensor row.
fn expression_component<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
) -> Option<(dae::ExprId<'dae>, usize)> {
    let node = view.expression(expression)?;
    if scalar >= node.value_type().scalar_count()? {
        return None;
    }
    let dae::ExpressionOperation::Array(elements) = node.operation() else {
        return Some((expression, scalar));
    };
    let mut remaining = scalar;
    for element in elements.iter() {
        let count = view.expression(element)?.value_type().scalar_count()?;
        if remaining < count {
            return expression_component(view, element, remaining);
        }
        remaining -= count;
    }
    None
}

/// The exact algebraic coordinate and row-major scalar selected by a row side.
fn selected_scalar<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
    domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
) -> Option<(dae::AlgebraicId<'dae>, usize)> {
    let (expression, scalar) = expression_component(view, expression, scalar)?;
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
            Some((variable, scalar))
        }
        dae::ExpressionOperation::Index { .. } => {
            let (base, scalar) =
                rumoca_eval_dae::project_indexed_scalar(view, expression, scalar, domain_point)
                    .ok()?;
            selected_scalar(view, base, scalar, domain_point)
        }
        _ => None,
    }
}
