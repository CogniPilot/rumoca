//! Repair a state constraint whose derivative cancels in value.
//!
//! Index reduction differentiates a state constraint `Σ cᵢ·xᵢ + c₀ = 0` and
//! substitutes the derivative definitions, then matches the row to an unknown
//! the substituted definitions reach. When that unknown cancels exactly (the
//! definitions' terms in it sum to zero), the row is regular by structure and
//! singular in value, and the model's index is one higher than structural
//! analysis found: the row is a lower-order constraint, and the unknown is
//! determined only by differentiating it again.
//!
//! The repair proves the cancellation exactly in the source model: the
//! constraint's derivative `Σ cᵢ·der(xᵢ)` and the rows defining each `der(xᵢ)`
//! are linearly dependent in the derivatives and the algebraic variables. A
//! definition row with a nonzero factor is replaced by the combination, which
//! reaches no derivative and no algebraic variable, and the model is prepared
//! again so index reduction sees the constraint. The replaced definition is
//! recoverable from the constraint's derivative and the other rows, so the two
//! systems are equivalent (the LC conversion of Tan, Nedialkov and Pryce; see
//! [`super::exact_linear`]).
//!
//! Only an exactly provable cancellation is repaired; anything else is left as
//! it is, and the runtime names a block that is still singular.

use super::exact_linear::{
    AffineRow, OutsideTerm, Read, combined_row, exact_affine_row, exact_dependence,
};
use super::{
    InitialValuePin, PreparedDae, PreparedStructuralAnalysis, ReducedSelectionMaps,
    ReductionObserver, SourceRound, prepare_with_source_round, reconstruction,
};
use crate::{BltBlock, StructuralError, UnknownId};
use rumoca_ir_dae as dae;

type Owners<'dae> = Vec<(dae::ExprId<'dae>, dae::DaeProvenance)>;

/// [`prepare_with_source_round`](super::prepare_with_source_round), then, while the prepared system shows an
/// exact linear dependence index reduction could not see, the same on the
/// source model with that dependence handed over as a constraint (see
/// this module).
pub(super) fn prepare_with_dependence_repair<'source>(
    model: &'source dae::Dae,
    source_round: Option<SourceRound>,
    observer: &mut impl ReductionObserver,
) -> Result<PreparedDae<'source>, StructuralError> {
    let prepared = prepare_with_source_round(model, source_round, observer)?;
    let Some(mut repaired) = repaired_source(model, &prepared)? else {
        return Ok(prepared);
    };
    // Each repair replaces a source row by a lower-order constraint, so the
    // number of continuous owners bounds how many can apply.
    let mut remaining = model.inspect(|view| view.continuous_owners().count());
    loop {
        let prepared = prepare_with_source_round(&repaired, None, observer)?;
        let next = repaired_source(&repaired, &prepared)?;
        if let Some(further) = next.filter(|_| remaining > 1) {
            remaining -= 1;
            drop(prepared);
            repaired = further;
            continue;
        }
        return Ok(match detached(prepared) {
            Ok(owned) => owned,
            Err((pins, structural)) => PreparedDae::Transformed {
                dae: Box::new(repaired),
                manifold: Box::new([]),
                manifold_redundant: Box::new([]),
                pins,
                structural,
                reduced: ReducedSelectionMaps::default(),
            },
        });
    }
}

/// A transformed `prepared` system, which already owns its DAE; or, for one
/// that borrows its DAE, the parts its owner keeps.
fn detached(
    prepared: PreparedDae<'_>,
) -> Result<PreparedDae<'static>, (Box<[InitialValuePin]>, PreparedStructuralAnalysis)> {
    match prepared {
        PreparedDae::Borrowed {
            pins, structural, ..
        } => Err((pins, structural)),
        PreparedDae::Transformed {
            dae,
            manifold,
            manifold_redundant,
            pins,
            structural,
            reduced,
        } => Ok(PreparedDae::Transformed {
            dae,
            manifold,
            manifold_redundant,
            pins,
            structural,
            reduced,
        }),
    }
}

fn structural_of<'a>(prepared: &'a PreparedDae<'_>) -> &'a PreparedStructuralAnalysis {
    match prepared {
        PreparedDae::Borrowed { structural, .. } | PreparedDae::Transformed { structural, .. } => {
            structural
        }
    }
}

/// The source model with one definition row replaced by the lower-order
/// constraint its prepared system shows, or `None` when no prepared row has an
/// exactly cancelled unknown whose cancellation the source proves.
pub(super) fn repaired_source(
    source: &dae::Dae,
    prepared: &PreparedDae<'_>,
) -> Result<Option<dae::Dae>, StructuralError> {
    let Some((ordinal, span)) = cancelled_row(prepared) else {
        return Ok(None);
    };
    let Some(placed) = source.inspect(|view| source_repair(view, ordinal, span)) else {
        return Ok(None);
    };
    reconstruction::rebuild_with_replaced_row(source, &placed).map(Some)
}

/// The repair in the source model: the replaced owner, its residual
/// expression ordinal, and the constant and terms of the replacement, each term
/// a source expression reading a state or parameter. The proof is exact; the
/// placed row's constant and coefficients are rounded once to f64, as the same
/// constraint written in source would be.
pub(super) struct PlacedRepair {
    pub(super) owner_ordinal: usize,
    pub(super) residual: u32,
    pub(super) owner_span: rumoca_core::Span,
    pub(super) constant: f64,
    pub(super) terms: Vec<(u32, f64)>,
}

/// The ordinal and span of the first prepared row matched to an unknown whose
/// exact coefficient in it is zero.
fn cancelled_row(prepared: &PreparedDae<'_>) -> Option<(usize, rumoca_core::Span)> {
    let structural = structural_of(prepared);
    prepared.as_dae().inspect(|view| {
        let sorted = structural.bind(view)?;
        let owners = scalar_residual_owners(view)?;
        sorted.blocks.iter().find_map(|block| {
            let BltBlock::Scalar { equation, unknown } = block else {
                return None;
            };
            let (residual, provenance) = *owners.get(equation.0)?;
            let row = cancellation_row(view, residual, *unknown)?;
            row.unknowns[0]
                .is_zero()
                .then(|| (equation.0, provenance.span()))
        })
    })
}

fn cancellation_row<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    unknown: UnknownId<'dae>,
) -> Option<AffineRow<'dae>> {
    let column = |coordinate: dae::CoordinateView<'dae>, scalar: u32| {
        reads_unknown(unknown, coordinate, scalar).then_some(Read::Unknown(0))
    };
    exact_affine_row(view, residual, 1, &column)
}

/// Every continuous owner's residual and provenance, when each owner is one
/// scalar residual row (so equation row `i` is owner `i`); `None` otherwise.
fn scalar_residual_owners(view: dae::DaeView<'_>) -> Option<Owners<'_>> {
    view.continuous_owners()
        .map(|owner| match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                let scalar = view
                    .expression(equation.residual())?
                    .value_type()
                    .scalar_count()
                    == Some(1);
                scalar.then(|| (equation.residual(), equation.provenance()))
            }
            dae::ContinuousOwnerView::Structured { .. } => None,
        })
        .collect()
}

/// Whether scalar `scalar` of `coordinate` is the block unknown `unknown`.
fn reads_unknown<'dae>(
    unknown: UnknownId<'dae>,
    coordinate: dae::CoordinateView<'dae>,
    scalar: u32,
) -> bool {
    match (unknown, coordinate) {
        (UnknownId::Derivative { state, scalar: at }, dae::CoordinateView::Derivative(read)) => {
            state == read && at == scalar
        }
        (
            UnknownId::Algebraic {
                variable,
                scalar: at,
            },
            dae::CoordinateView::Algebraic(read),
        ) => variable == read && at == scalar,
        _ => false,
    }
}

/// The source row at `ordinal` with `span` is a state constraint; its
/// derivative stacked on the rows defining the derivatives it reaches is
/// exactly dependent; a definition with a nonzero factor is replaced.
fn source_repair<'dae>(
    view: dae::DaeView<'dae>,
    ordinal: usize,
    span: rumoca_core::Span,
) -> Option<PlacedRepair> {
    let owners = scalar_residual_owners(view)?;
    let (residual, provenance) = *owners.get(ordinal)?;
    if provenance.span() != span || provenance.origin() != dae::DaeProvenanceOrigin::Source {
        return None;
    }
    let none = |_: dae::CoordinateView<'dae>, _: u32| None::<Read>;
    let constraint = exact_affine_row(view, residual, 0, &none)?;
    let mut states = Vec::new();
    for (key, _, coefficient) in &constraint.terms {
        match key {
            OutsideTerm::Coordinate(dae::CoordinateView::State(state)) => {
                states.push((*state, *coefficient));
            }
            OutsideTerm::Coordinate(dae::CoordinateView::Parameter(_)) => {}
            _ => return None,
        }
    }
    if states.is_empty() {
        return None;
    }
    let algebraics = algebraic_coordinates(view);
    let columns = states.len() + algebraics.len();
    let column = |coordinate: dae::CoordinateView<'dae>, scalar: u32| match coordinate {
        _ if scalar != 0 => None,
        dae::CoordinateView::Derivative(read) => states
            .iter()
            .position(|(state, _)| *state == read)
            .map(Read::Unknown),
        dae::CoordinateView::Algebraic(read) => algebraics
            .iter()
            .position(|algebraic| *algebraic == read)
            .map(|index| Read::Unknown(states.len() + index)),
        _ => None,
    };
    let rows_of = |ordinal: usize| exact_affine_row(view, owners[ordinal].0, columns, &column);
    let definitions = (0..states.len())
        .map(|index| {
            (0..owners.len()).rev().find(|&candidate| {
                candidate != ordinal
                    && rows_of(candidate).is_some_and(|row| !row.unknowns[index].is_zero())
            })
        })
        .collect::<Option<Vec<_>>>()?;
    let mut rows = definitions
        .iter()
        .map(|&definition| rows_of(definition))
        .collect::<Option<Vec<_>>>()?;
    let mut derivative = AffineRow::zero(columns);
    for (index, (_, coefficient)) in states.iter().enumerate() {
        derivative.unknowns[index] = *coefficient;
    }
    rows.push(derivative);
    let combination = exact_dependence(&rows)?;
    if combination.last()?.is_zero() {
        return None;
    }
    let replaced = definitions
        .iter()
        .zip(&combination)
        .find(|(definition, factor)| {
            !factor.is_zero() && owners[**definition].1.origin() == dae::DaeProvenanceOrigin::Source
        })
        .map(|(definition, _)| *definition)?;
    let combined = combined_row(&rows, &combination)?;
    let (replaced_residual, replaced_provenance) = owners[replaced];
    Some(PlacedRepair {
        owner_ordinal: replaced,
        residual: replaced_residual.index(),
        owner_span: replaced_provenance.span(),
        constant: combined.constant.to_f64(),
        terms: combined
            .terms
            .iter()
            .map(|(_, expression, coefficient)| (expression.index(), coefficient.to_f64()))
            .collect(),
    })
}

/// Every scalar algebraic coordinate some source expression reads, once each.
fn algebraic_coordinates(view: dae::DaeView<'_>) -> Vec<dae::AlgebraicId<'_>> {
    let mut found = Vec::new();
    for ordinal in 0..view.expression_count() {
        let Some(expression) = view
            .expression_id(ordinal)
            .and_then(|id| view.expression(id))
        else {
            continue;
        };
        if let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(read)) =
            expression.operation()
            && !found.contains(&read)
        {
            found.push(read);
        }
    }
    found
}
