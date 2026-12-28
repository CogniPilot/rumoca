//! Transfer the state basis without recovering assignments from a numerical
//! Jacobian. Only the appended state suffix has projection equations.

use crate::{ReducedChart, ReducedChartSet, SolveLayout, SolveProblemShapeContractError};
use std::collections::BTreeSet;

type Error = SolveProblemShapeContractError;

fn invalid(reason: &str) -> Error {
    Error::ContinuousRefreshOwner {
        detail: format!("reduced chart transfer {reason}"),
    }
}

/// A checked target chart, in the primary's physical solver-Y space.
pub struct ChartStateTransfer<'a> {
    retained: usize,
    primary: &'a [usize],
    target: &'a [usize],
}

impl ChartStateTransfer<'_> {
    /// Physical source of every state, in integration order. A retained
    /// declaration is its own source, including a reinitialization target.
    pub fn sources(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.retained).chain(self.target.iter().copied())
    }

    /// Keep each primary nominal unless that state changes physical source.
    pub fn nominal_sources(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.retained).chain(self.primary.iter().zip(self.target).enumerate().map(
            move |(offset, (&primary, &target))| {
                if primary == target {
                    self.retained + offset
                } else {
                    target
                }
            },
        ))
    }
}

impl ReducedChartSet {
    pub(crate) fn validate_transfers(&self, layout: &SolveLayout) -> Result<(), Error> {
        for (index, chart) in self.charts.iter().enumerate() {
            if chart.plan.is_some() {
                self.state_transfer(index, layout)?;
            }
        }
        Ok(())
    }

    /// Bind a chart only after checking both the primary and target maps
    /// against the shared layout. Decoded maps follow the same path.
    pub fn state_transfer(
        &self,
        index: usize,
        layout: &SolveLayout,
    ) -> Result<ChartStateTransfer<'_>, Error> {
        let target = self
            .charts
            .get(index)
            .ok_or_else(|| invalid("index is out of range"))?;
        let primary = &self.charts[0];
        if index != 0 && target.plan.is_none() {
            return Err(invalid("target has no executable plan"));
        }
        let primary = checked_sources(primary, layout)?;
        let target = if index == 0 {
            primary
        } else {
            checked_sources(target, layout)?
        };
        if primary.len() != target.len() {
            return Err(invalid("changes the retained state prefix"));
        }
        Ok(ChartStateTransfer {
            retained: layout.state_scalar_count() - target.len(),
            primary,
            target,
        })
    }
}

fn checked_sources<'a>(
    chart: &'a ReducedChart,
    layout: &SolveLayout,
) -> Result<&'a [usize], Error> {
    let sources = &chart.generated_state_sources;
    let states = layout.state_scalar_count();
    if sources.is_empty() || sources.len() > states {
        return Err(invalid("has an invalid generated state extent"));
    }
    let physical = states..layout.solver_scalar_count();
    let mut selected = BTreeSet::new();
    for &source in sources {
        if !physical.contains(&source) || !selected.insert(source) {
            return Err(invalid("requires distinct physical source coordinates"));
        }
    }
    if !chart
        .independent_y_indices
        .iter()
        .all(|y| selected.contains(y))
        || chart
            .dependent_y_indices
            .iter()
            .any(|y| selected.contains(y))
    {
        return Err(invalid("disagrees with the chart partition"));
    }
    Ok(sources)
}
