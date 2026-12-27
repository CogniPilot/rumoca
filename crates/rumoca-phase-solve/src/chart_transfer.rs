//! Lower the projection's exact coordinate selection in the common chart layout.

use crate::{LowerError, solve};
use rumoca_phase_structural::{PreparedDae, PreparedReducedChart};

/// Rebind the reduced state-selection charts from finalized-DAE variable
/// ordinals onto solver-Y indices. Each chart coordinate is a reconstructed or
/// integrated source scalar of a reduced first-integral group, so it resolves to
/// solver state storage; a coordinate that does not is a construction fault.
pub(super) fn lower_charts(
    charts: &[PreparedReducedChart],
    solve_layout: &solve::SolveLayout,
) -> Result<solve::ReducedChartSet, LowerError> {
    let to_y = |coordinates: &[(u32, u32)]| {
        coordinates
            .iter()
            .map(|&(variable, scalar)| {
                match solve_layout.variable_scalar_slot(variable as usize, scalar as usize) {
                    Some(solve::ScalarSlot::Y { index, .. }) => Ok(index),
                    _ => Err(LowerError::unspanned_non_computable(
                        "reduced chart coordinate has no solver state slot",
                    )),
                }
            })
            .collect::<Result<Vec<_>, _>>()
    };
    let charts = charts
        .iter()
        .map(|chart| {
            Ok(solve::ReducedChart {
                generated_state_sources: Vec::new(),
                independent_y_indices: to_y(&chart.independent)?,
                dependent_y_indices: to_y(&chart.dependent)?,
                trial_rcond: chart.trial_rcond,
                trial_singular_threshold: chart.trial_singular_threshold,
                // The primary basis and every partition-only chart carry no
                // separate plan; alternate plans are attached after lowering.
                plan: None,
            })
        })
        .collect::<Result<Vec<_>, LowerError>>()?;
    Ok(solve::ReducedChartSet {
        charts,
        exchanges: Vec::new(),
    })
}

pub(super) fn bind(
    problem: &mut solve::SolveProblem,
    index: usize,
    prepared: &PreparedDae<'_>,
) -> Result<(), LowerError> {
    let layout = &problem.solve_layout;
    let unbound = || {
        LowerError::unspanned_non_computable(
            "reduced chart has no generated state projection in the shared layout",
        )
    };
    let chart = problem
        .continuous
        .reduced_chart_set
        .charts
        .get_mut(index)
        .ok_or_else(unbound)?;
    chart.generated_state_sources = prepared.inspect(|system| {
        let map = system.state_coordinates.ok_or_else(unbound)?;
        let state = map.state(system.view).ok_or_else(unbound)?;
        let Some(solve::ScalarSlot::Y { index: first, .. }) =
            layout.variable_scalar_slot(state.index() as usize, 0)
        else {
            return Err(unbound());
        };
        if first.checked_add(map.coordinates().len()) != Some(layout.state_scalar_count()) {
            return Err(unbound());
        }
        map.coordinates()
            .iter()
            .map(|coordinate| {
                match layout
                    .variable_scalar_slot(coordinate.value as usize, coordinate.scalar as usize)
                {
                    Some(solve::ScalarSlot::Y { index, .. }) => Ok(index),
                    _ => Err(unbound()),
                }
            })
            .collect::<Result<Vec<_>, _>>()
    })?;
    Ok(())
}
