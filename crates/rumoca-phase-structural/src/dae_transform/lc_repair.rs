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
    ReductionObserver, SourceStructuralAnalysis, prepare_with_source_round, reconstruction,
};
use crate::{BltBlock, StructuralError, UnknownId};
use rumoca_ir_dae as dae;
use std::ops::ControlFlow;

/// Per continuous owner, its residual and provenance when it is one scalar
/// residual row; `None` for a structured or non-scalar owner.
pub(super) type Owners<'dae> = Vec<Option<(dae::ExprId<'dae>, dae::DaeProvenance)>>;

/// [`prepare_with_source_round`](super::prepare_with_source_round), then, while the prepared system shows an
/// exact linear dependence index reduction could not see, the same on the
/// source model with that dependence handed over as a constraint (see
/// this module).
pub(super) fn prepare_with_dependence_repair<'source>(
    source: SourceStructuralAnalysis<'source>,
    observer: &mut impl ReductionObserver,
    before_pass_b: &mut dyn FnMut() -> ControlFlow<()>,
) -> Result<PreparedDae<'source>, StructuralError> {
    let model = source.model();
    let prepared = prepare_with_source_round(source, observer, before_pass_b)?;
    let Some(mut repaired) = repaired_source(model, &prepared)? else {
        return Ok(prepared);
    };
    // Each repair turns a row a repair may use into a placed row, so their
    // number bounds how many can apply.
    let mut remaining = repairable_owner_count(model);
    loop {
        let prepared = prepare_with_source_round(
            SourceStructuralAnalysis::of(&repaired),
            observer,
            before_pass_b,
        )?;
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

pub(super) fn structural_of<'a>(prepared: &'a PreparedDae<'_>) -> &'a PreparedStructuralAnalysis {
    match prepared {
        PreparedDae::Borrowed { structural, .. } | PreparedDae::Transformed { structural, .. } => {
            structural
        }
    }
}

/// The source model with the lower-order constraints its prepared system
/// shows placed, or `None` when the source proves none. A scalar row whose
/// matched unknown cancels is repaired alone; otherwise every algebraic loop
/// with an exact dependence the source re-proves gives one repair, and all of
/// them are placed in one rebuild (see [`super::block_dependence`]).
pub(super) fn repaired_source(
    source: &dae::Dae,
    prepared: &PreparedDae<'_>,
) -> Result<Option<dae::Dae>, StructuralError> {
    let repaired = placed_repairs(source, prepared)?;
    debug_assert!(
        repaired.as_ref().is_none_or(|repaired| {
            repairable_owner_count(repaired) < repairable_owner_count(source)
        }),
        "a repair replaces a row a repair may use"
    );
    Ok(repaired)
}

fn placed_repairs(
    source: &dae::Dae,
    prepared: &PreparedDae<'_>,
) -> Result<Option<dae::Dae>, StructuralError> {
    if let Some((ordinal, provenance)) = cancelled_row(prepared)
        && let Some(placed) = source.inspect(|view| source_repair(view, ordinal, provenance))
    {
        return reconstruction::rebuild_with_replaced_row(source, &placed).map(Some);
    }
    let supports = super::block_dependence::dependent_supports(prepared);
    if supports.is_empty() {
        return Ok(None);
    }
    let placed = source.inspect(|view| super::block_dependence::source_repairs(view, &supports));
    if placed.is_empty() {
        return Ok(None);
    }
    reconstruction::rebuild_with_replaced_rows(source, &placed).map(Some)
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
fn cancelled_row(prepared: &PreparedDae<'_>) -> Option<(usize, dae::DaeProvenance)> {
    let structural = structural_of(prepared);
    prepared.as_dae().inspect(|view| {
        let sorted = structural.bind(view)?;
        let owners = scalar_residual_owners(view);
        let rows = super::block_dependence::row_refs(view);
        sorted.blocks.iter().find_map(|block| {
            let BltBlock::Scalar { equation, unknown } = block else {
                return None;
            };
            let row = (*rows.get(equation.0)?)?;
            let (ordinal, None) = (row.ordinal, row.element) else {
                return None;
            };
            let (residual, provenance) = (*owners.get(ordinal)?)?;
            let row = cancellation_row(view, residual, *unknown)?;
            row.unknowns[0].is_zero().then_some((ordinal, provenance))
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

/// Every continuous owner's residual and provenance, by owner ordinal, when
/// the owner is one scalar residual row; `None` for any other owner.
pub(super) fn scalar_residual_owners(view: dae::DaeView<'_>) -> Owners<'_> {
    view.continuous_owners()
        .map(|owner| match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                let scalar = view
                    .expression(equation.residual())?
                    .value_type()
                    .scalar_count()
                    == Some(1);
                scalar.then(|| (equation.residual(), residual_provenance(view, equation)))
            }
            dae::ContinuousOwnerView::Structured { .. } => None,
        })
        .collect()
}

/// The test for a prepared row that stands for a source row in a block's
/// support: the prepared row is that source owner, unchanged (the same
/// provenance, so neither differentiated nor aliased), and the source row is
/// the model's own, not one a transform made (an earlier repair's included).
/// Every repair turns one row a repair may use into a placed row, so those
/// rows strictly decrease.
pub(super) fn unchanged_source_owner(
    prepared: dae::DaeProvenance,
    source: dae::DaeProvenance,
) -> bool {
    prepared == source && !made_by_transform(source)
}

/// A row a structural transform made, never one of the model itself: index
/// reduction (which also places every repair) or alias elimination. Read
/// through [`residual_provenance`]. The match is exhaustive, so a new kind of
/// generated row is classified before it can reach a repair.
pub(super) fn made_by_transform(provenance: dae::DaeProvenance) -> bool {
    use dae::DaeGeneration as G;
    match provenance.origin() {
        dae::DaeProvenanceOrigin::Source => false,
        dae::DaeProvenanceOrigin::Generated(generation) => match generation {
            G::IndexReduction | G::AliasElimination => true,
            G::SyntheticResidual
            | G::BindingEquation
            | G::ConnectionEquation
            | G::FlowBalanceEquation
            | G::AlgorithmEquation
            | G::DiscreteUpdate
            | G::ConditionLowering
            | G::PreValueLowering
            | G::ClockLowering
            | G::DelayLowering
            | G::SemiLinearLowering
            | G::TerminalLowering
            | G::EventActionLowering
            | G::InitializationEquation
            | G::DefaultStart
            | G::ArrayEquationProjection
            | G::RecordEquationProjection
            | G::FunctionLoopLowering
            | G::FunctionConditionLowering
            | G::FunctionAggregateLowering
            | G::DerivedParameterLowering
            | G::RuntimeDiscontinuity => false,
        },
    }
}

/// The continuous owners of `model` a repair may still replace; each repair
/// lowers it by at least one.
pub fn repairable_owner_count(model: &dae::Dae) -> usize {
    model.inspect(|view| {
        view.continuous_owners()
            .filter(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => {
                    !made_by_transform(residual_provenance(view, *equation))
                }
                dae::ContinuousOwnerView::Structured { family, .. } => {
                    !made_by_transform(family.provenance())
                }
            })
            .count()
    })
}

/// A residual owner's provenance as row classification needs it. A repair
/// replaces an owner's residual and keeps the owner's own provenance, so the
/// residual's provenance, when a transform made it, is the one that holds.
pub(super) fn residual_provenance<'dae>(
    view: dae::DaeView<'dae>,
    equation: dae::ResidualEquationView<'dae>,
) -> dae::DaeProvenance {
    view.expression(equation.residual())
        .map(|node| node.provenance())
        .filter(|provenance| made_by_transform(*provenance))
        .unwrap_or_else(|| equation.provenance())
}

/// Whether scalar `scalar` of `coordinate` is the block unknown `unknown`.
pub(super) fn reads_unknown<'dae>(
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
    prepared: dae::DaeProvenance,
) -> Option<PlacedRepair> {
    let owners = scalar_residual_owners(view);
    let (residual, provenance) = (*owners.get(ordinal)?)?;
    if provenance.span() != prepared.span() || made_by_transform(provenance) {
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
    let rows_of = |ordinal: usize| exact_affine_row(view, owners[ordinal]?.0, columns, &column);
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
            !factor.is_zero()
                && owners[**definition]
                    .is_some_and(|(_, provenance)| !made_by_transform(provenance))
        })
        .map(|(definition, _)| *definition)?;
    let combined = combined_row(&rows, &combination)?;
    let (replaced_residual, replaced_provenance) = owners[replaced]?;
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
