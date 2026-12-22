//! Exact linear dependence inside an algebraic loop (the LC conversion on a
//! block).
//!
//! Matching proves an algebraic loop regular by incidence. Its rows can still
//! be linearly dependent in value: an exact left null vector `y` of the
//! block's coefficients in its unknowns makes `Σ yᵢ·rowᵢ` a row that reads no
//! block unknown, a constraint on the states that index reduction never saw,
//! so the block is singular and the model's index is higher than structural
//! analysis found. A floating star of an m ≥ 4 phase winding with a
//! zero-sequence inductor is one: `m*i0 = sum(i)` and `sum(i) = 0` share their
//! coefficients in the currents, and together state `m*i0 = 0`.
//!
//! The prepared block only nominates `y`. Only rows that are exact in the
//! block unknowns take part, which is sound: a `y` supported on them is a
//! dependence of the whole block. A row is a scalar residual, or one element
//! of a structured family whose single body is a one-dimensional vector read
//! row-major (a connection or vector equation), read element-wise. A row may
//! read an earlier block's unknown, "earlier" in this prepared system's block
//! order: it is known there, so it is an outside term like a state (a
//! floating star's pin current is one). The placed row then relates states to
//! earlier unknowns, the general LC case of Tan, Nedialkov and Pryce, and the
//! next preparation differentiates it.
//!
//! Every row of the support must be an unchanged source owner
//! ([`super::lc_repair::unchanged_source_owner`]). The rows are read again
//! from the source with exactly the block's unknowns as columns, and only a
//! dependence the source proves there, whose combination reads a state, is
//! placed. Soundness rests on that re-proof alone: with `y_r ≠ 0` the replaced
//! row `r` is `(combined − Σ_{i≠r} yᵢ·rowᵢ) / y_r`, whatever the outside terms
//! read and however the prepared scan nominated the rows. The replaced row is
//! a scalar row of the support, a connection row before a written one and then
//! the lowest ordinal; a support whose only nonzero rows are structured
//! elements is left as it is.

use std::collections::HashMap;

use rumoca_ir_dae as dae;

use super::PreparedDae;
use super::exact_linear::{
    AffineRow, OutsideTerm, Read, combined_row, exact_affine_element, exact_affine_row,
    exact_dependence,
};
use super::lc_repair::{PlacedRepair, residual_provenance, structural_of, unchanged_source_owner};
use crate::{BltBlock, UnknownId};

/// One scalar equation row: its continuous owner and, for a structured
/// family, the element of the family's vector body.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct RowRef {
    pub(super) ordinal: usize,
    pub(super) element: Option<u32>,
}

/// A block unknown or a coordinate scalar as `(derivative, id, scalar)`.
type ScalarKey = (bool, u32, u32);

/// A dependence's support in a prepared system: its rows with their owners'
/// provenance, and the block's unknowns.
pub(super) struct Support {
    rows: Vec<(RowRef, dae::DaeProvenance)>,
    unknowns: Vec<ScalarKey>,
}

/// How a coordinate scalar enters a block over `positions`: its column, or a
/// known value when it is any other algebraic or derivative.
fn block_read(
    positions: &HashMap<ScalarKey, usize>,
    coordinate: dae::CoordinateView<'_>,
    scalar: u32,
) -> Option<Read> {
    let key = coordinate_key(coordinate, scalar)?;
    Some(
        positions
            .get(&key)
            .map_or(Read::Known, |&index| Read::Unknown(index)),
    )
}

/// What a readable row reads: its root expression and its owner's provenance.
fn readable_row<'dae>(
    view: dae::DaeView<'dae>,
    row: RowRef,
) -> Option<(dae::ExprId<'dae>, dae::DaeProvenance)> {
    match (view.continuous_owner(row.ordinal)?, row.element) {
        (dae::ContinuousOwnerView::Residual { equation, .. }, None) => {
            let scalar = view
                .expression(equation.residual())?
                .value_type()
                .scalar_count()
                == Some(1);
            scalar.then(|| (equation.residual(), residual_provenance(view, equation)))
        }
        (dae::ContinuousOwnerView::Structured { family, .. }, Some(_)) => {
            let body = vector_family_body(view, family)?;
            Some((body, family.provenance()))
        }
        _ => None,
    }
}

/// The single one-dimensional body of a family read row-major over a root
/// domain, one row per body element.
fn vector_family_body<'dae>(
    view: dae::DaeView<'dae>,
    family: dae::StructuredFamilyView<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let domain = view.domain(family.domain())?;
    let mut bodies = family.bodies().iter();
    let (Some(body), None) = (bodies.next(), bodies.next()) else {
        return None;
    };
    let node = view.expression(body)?;
    (family.scalar_view() == rumoca_core::ComprehensionScalarView::RowMajorProjection
        && domain.parent().is_none()
        && node.value_type().dimensions().len() == 1
        && node.value_type().scalar_count() == Some(family.scalar_rows() as usize))
    .then_some(body)
}

/// Every scalar equation row's [`RowRef`], when the row is readable.
pub(super) fn row_refs(view: dae::DaeView<'_>) -> Vec<Option<RowRef>> {
    let mut rows = Vec::new();
    for (ordinal, owner) in view.continuous_owners().enumerate() {
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                let count = view
                    .expression(equation.residual())
                    .and_then(|node| node.value_type().scalar_count())
                    .unwrap_or(1);
                let row = (count == 1).then_some(RowRef {
                    ordinal,
                    element: None,
                });
                rows.extend(std::iter::repeat_n(row, count));
            }
            dae::ContinuousOwnerView::Structured { family, .. } => {
                let vector = vector_family_body(view, family).is_some();
                rows.extend((0..family.scalar_rows()).map(|element| {
                    vector.then_some(RowRef {
                        ordinal,
                        element: Some(element),
                    })
                }));
            }
        }
    }
    rows
}

/// The exact affine form of `row`, whose root `root` is.
fn read_row<'dae>(
    view: dae::DaeView<'dae>,
    (row, root): (RowRef, dae::ExprId<'dae>),
    columns: usize,
    column: &impl Fn(dae::CoordinateView<'dae>, u32) -> Option<Read>,
) -> Option<AffineRow<'dae>> {
    match row.element {
        None => exact_affine_row(view, root, columns, column),
        Some(element) => exact_affine_element(view, root, element, columns, column),
    }
}

/// One support per algebraic loop of `prepared` whose exact rows are linearly
/// dependent in its unknowns.
pub(super) fn dependent_supports(prepared: &PreparedDae<'_>) -> Vec<Support> {
    let structural = structural_of(prepared);
    prepared.as_dae().inspect(|view| {
        let Some(sorted) = structural.bind(view) else {
            return Vec::new();
        };
        let rows = row_refs(view);
        sorted
            .blocks
            .iter()
            .filter_map(|block| {
                let BltBlock::AlgebraicLoop {
                    equations,
                    unknowns,
                    ..
                } = block
                else {
                    return None;
                };
                let keys = unknowns
                    .iter()
                    .map(|unknown| unknown_key(*unknown))
                    .collect::<Option<Vec<_>>>()?;
                let positions: HashMap<_, _> = keys
                    .iter()
                    .enumerate()
                    .map(|(index, key)| (*key, index))
                    .collect();
                let column = |coordinate: dae::CoordinateView<'_>, scalar: u32| {
                    block_read(&positions, coordinate, scalar)
                };
                let (support, affine): (Vec<_>, Vec<_>) = equations
                    .iter()
                    .filter_map(|equation| {
                        let row = (*rows.get(equation.0)?)?;
                        let (root, provenance) = readable_row(view, row)?;
                        let affine = read_row(view, (row, root), unknowns.len(), &column)?;
                        Some(((row, provenance), affine))
                    })
                    .unzip();
                if affine.len() < 2 {
                    return None;
                }
                let combination = exact_dependence(&affine)?;
                Some(Support {
                    rows: support
                        .into_iter()
                        .zip(combination)
                        .filter(|(_, factor)| !factor.is_zero())
                        .map(|(row, _)| row)
                        .collect(),
                    unknowns: keys,
                })
            })
            .collect()
    })
}

/// A block unknown's derivative or algebraic scalar as `(kind, id, scalar)`.
fn unknown_key(unknown: UnknownId<'_>) -> Option<ScalarKey> {
    match unknown {
        UnknownId::Derivative { state, scalar } => Some((true, state.index(), scalar)),
        UnknownId::Algebraic { variable, scalar } => Some((false, variable.index(), scalar)),
        _ => None,
    }
}

/// The key [`unknown_key`] gives the same scalar when a row reads it.
fn coordinate_key(coordinate: dae::CoordinateView<'_>, scalar: u32) -> Option<ScalarKey> {
    match coordinate {
        dae::CoordinateView::Derivative(state) => Some((true, state.index(), scalar)),
        dae::CoordinateView::Algebraic(variable) => Some((false, variable.index(), scalar)),
        _ => None,
    }
}

/// The repairs the source proves for `supports`, at most one per support and
/// never two for one owner.
pub(super) fn source_repairs(view: dae::DaeView<'_>, supports: &[Support]) -> Vec<PlacedRepair> {
    let placed: Vec<PlacedRepair> = supports
        .iter()
        .filter_map(|support| source_repair(view, support))
        .collect();
    // Supports come from distinct blocks, so their rows are disjoint, and each
    // replaced row is one scalar owner of its own support: no owner is replaced
    // twice.
    debug_assert!(
        placed
            .iter()
            .enumerate()
            .all(|(index, repair)| placed[..index]
                .iter()
                .all(|other| other.owner_ordinal != repair.owner_ordinal)),
        "each repair replaces a distinct owner"
    );
    placed
}

fn source_repair(view: dae::DaeView<'_>, support: &Support) -> Option<PlacedRepair> {
    let mut roots = Vec::with_capacity(support.rows.len());
    for &(row, prepared) in &support.rows {
        let (root, provenance) = readable_row(view, row)?;
        if !unchanged_source_owner(prepared, provenance) {
            return None;
        }
        roots.push((row, root, provenance));
    }
    let positions: HashMap<_, _> = support
        .unknowns
        .iter()
        .enumerate()
        .map(|(index, key)| (*key, index))
        .collect();
    let column = |coordinate: dae::CoordinateView<'_>, scalar: u32| {
        block_read(&positions, coordinate, scalar)
    };
    let rows = roots
        .iter()
        .map(|(row, root, _)| read_row(view, (*row, *root), positions.len(), &column))
        .collect::<Option<Vec<_>>>()?;
    let combination = exact_dependence(&rows)?;
    let combined = combined_row(&rows, &combination)?;
    if !combined
        .terms
        .iter()
        .any(|(key, source, _)| reads_state(view, *key, *source))
    {
        return None;
    }
    let (row, residual, provenance) = roots
        .iter()
        .zip(&combination)
        .filter(|((row, _, _), factor)| !factor.is_zero() && row.element.is_none())
        .map(|(root, _)| *root)
        .min_by_key(|(row, _, provenance)| (!connection_row(provenance.origin()), row.ordinal))?;
    Some(PlacedRepair {
        owner_ordinal: row.ordinal,
        residual: residual.index(),
        owner_span: provenance.span(),
        constant: combined.constant.to_f64(),
        terms: combined
            .terms
            .iter()
            .map(|(_, source, coefficient)| (source.index(), coefficient.to_f64()))
            .collect(),
    })
}

/// A row flattening made from a connection.
fn connection_row(origin: dae::DaeProvenanceOrigin) -> bool {
    matches!(
        origin,
        dae::DaeProvenanceOrigin::Generated(
            dae::DaeGeneration::ConnectionEquation | dae::DaeGeneration::FlowBalanceEquation
        )
    )
}

/// Whether an outside term reads a state.
fn reads_state<'dae>(
    view: dae::DaeView<'dae>,
    key: OutsideTerm<'dae>,
    source: dae::ExprId<'dae>,
) -> bool {
    match key {
        OutsideTerm::Coordinate(coordinate) => matches!(coordinate, dae::CoordinateView::State(_)),
        OutsideTerm::Expression(_) => {
            let mut state = false;
            dae::for_each_expression(view, source, |_, node| {
                state |= matches!(
                    node.operation(),
                    dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(_))
                );
            });
            state
        }
    }
}
