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
//! `value` not reading that scalar of `x`), each at the row's own domain point.
//! A row may read other scalars of its own coordinate (`m[2,:] = m[1,:] + v`):
//! the coordinate then carries a scalar order in which each scalar is refreshed
//! after every scalar it reads, and rows that read one another in a cycle are
//! not admitted. Every other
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
    scalar_orders: &mut BTreeMap<u32, std::rc::Rc<[usize]>>,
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
            Some((definition, order)) => {
                exact.insert(variable, definition);
                if let Some(order) = order {
                    scalar_orders.insert(variable, order);
                }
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
/// element definition per scalar for an array. A row may read other scalars of
/// its own coordinate (`m[2,:] = m[1,:] + v`): the scalars are then refreshed
/// in the returned order, each after every scalar it reads. Rows that read one
/// another in a cycle form an algebraic loop and are not admitted.
fn explicit_coordinate_definition<'dae>(
    view: dae::DaeView<'dae>,
    rows: &[MatchedAlgebraicSource<'dae>],
) -> Option<(ExactDefinition<'dae>, Option<std::rc::Rc<[usize]>>)> {
    let variable = rows.first()?.variable;
    let scalars = view
        .variable(dae::VariableId::from(variable))?
        .scalar_count();
    let mut elements = vec![None; scalars];
    let mut own_reads = vec![BTreeSet::new(); scalars];
    for row in rows {
        let slot = elements.get_mut(row.scalar)?;
        if slot.is_some() {
            return None;
        }
        let (element, reads) = explicit_element(view, row)?;
        *slot = Some(element);
        own_reads[row.scalar] = reads;
    }
    let elements = elements.into_iter().collect::<Option<Vec<_>>>()?;
    let order = if own_reads.iter().all(BTreeSet::is_empty) {
        None
    } else {
        Some(dependency_order(&own_reads)?.into())
    };
    let first = *elements.first()?;
    Some((
        ExactDefinition {
            value: first.value,
            domain: first.domain,
            point: first.point,
            elements: Some(elements.into()),
        },
        order,
    ))
}

/// The scalars in an order where each follows every scalar it reads, lowest
/// index first among those ready; `None` when the reads form a cycle.
fn dependency_order(reads: &[BTreeSet<usize>]) -> Option<Vec<usize>> {
    let mut waiting = reads.iter().map(BTreeSet::len).collect::<Vec<_>>();
    let mut readers = vec![Vec::new(); reads.len()];
    for (scalar, read) in reads.iter().enumerate() {
        for &source in read {
            readers.get_mut(source)?.push(scalar);
        }
    }
    let mut ready = (0..reads.len())
        .filter(|&scalar| waiting[scalar] == 0)
        .collect::<BTreeSet<_>>();
    let mut order = Vec::with_capacity(reads.len());
    while let Some(scalar) = ready.pop_first() {
        order.push(scalar);
        for &reader in &readers[scalar] {
            waiting[reader] -= 1;
            if waiting[reader] == 0 {
                ready.insert(reader);
            }
        }
    }
    (order.len() == reads.len()).then_some(order)
}

/// The scalars of `variable` that `value` reads in this instant. An index whose
/// every scalar projects statically onto `variable` reads exactly those; any
/// other read of `variable` (a whole-coordinate read or a subscript known only
/// at run time) reads all of its scalars, so it can never pass for a read of
/// someone else's scalar.
fn own_scalar_reads<'dae>(
    view: dae::DaeView<'dae>,
    value: dae::ExprId<'dae>,
    variable: dae::AlgebraicId<'dae>,
    domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
) -> Option<BTreeSet<usize>> {
    let total = view
        .variable(dae::VariableId::from(variable))?
        .scalar_count();
    let mut scalars = BTreeSet::new();
    dae::ExpressionTraversal::new().visit_pruned(view, [value], |id, node| {
        match node.operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(read))
                if read == variable =>
            {
                scalars.extend(0..total);
                false
            }
            dae::ExpressionOperation::Index { .. } => {
                match static_own_scalars(view, id, node, variable, domain_point) {
                    Some(projected) => {
                        scalars.extend(projected);
                        false
                    }
                    None => true,
                }
            }
            _ => true,
        }
    });
    Some(scalars)
}

/// Every scalar of index `id` projected onto `variable`, when all of them are.
fn static_own_scalars<'dae>(
    view: dae::DaeView<'dae>,
    id: dae::ExprId<'dae>,
    node: dae::ExpressionView<'dae>,
    variable: dae::AlgebraicId<'dae>,
    domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
) -> Option<Vec<usize>> {
    (0..node.value_type().scalar_count()?)
        .map(
            |scalar| match selected_scalar(view, id, scalar, domain_point) {
                Some((read, read_scalar)) if read == variable => Some(read_scalar),
                _ => None,
            },
        )
        .collect()
}

/// The definition one matched row states for its scalar, if explicit: one
/// side is exactly that scalar and the other does not read it, with the other
/// scalars of its coordinate the other side reads.
fn explicit_element<'dae>(
    view: dae::DaeView<'dae>,
    row: &MatchedAlgebraicSource<'dae>,
) -> Option<(ElementDefinition<'dae>, BTreeSet<usize>)> {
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
    let own_reads = if reads.contains(&dae::VariableId::from(row.variable).index()) {
        let own_reads = own_scalar_reads(view, value, row.variable, domain_point)?;
        if own_reads.contains(&row.scalar) {
            return None;
        }
        own_reads
    } else {
        BTreeSet::new()
    };
    let point = match domain_point {
        Some((domain, binders)) => view
            .domain(domain)?
            .structured()
            .ordinal_of(binders)
            .ok()??,
        None => 0,
    };
    Some((
        ElementDefinition {
            value,
            domain: domain_point.map(|(domain, _)| domain),
            point,
            expression_scalar: scalar,
        },
        own_reads,
    ))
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
