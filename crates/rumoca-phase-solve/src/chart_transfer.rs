//! Lower the projection's exact coordinate selection in the common chart layout.

use crate::{LowerError, solve};
use rumoca_phase_structural::PreparedDae;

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
