//! Proof of clock refreshes whose value is fixed by an initialization equation.
use std::collections::BTreeMap;

use crate::{
    InitialSeedSource, ScalarSlot, SolveProblem, SolveProblemShapeContractError,
    SolveVariableStorageRole,
};

/// An initialized discrete parameter slot with an exactly known clock value.
#[derive(Debug, Clone, Copy, PartialEq, serde::Serialize)]
pub struct SeededClockLiteral {
    pub target: usize,
    pub value: f64,
}

impl SolveProblem {
    /// Parameter slots and exact literals an executor may retain between clock
    /// ticks if it seeds the issued rows and owns every intervening write.
    /// An executor exposing raw storage can republish these values after a write.
    /// A computed row or a competing equation, importer or history lane refuses
    /// the proof for this partition.
    pub fn seeded_clock_literals(
        &self,
    ) -> Result<Option<Vec<SeededClockLiteral>>, SolveProblemShapeContractError> {
        let discrete = &self.discrete;
        discrete.validate_clock_partition_order()?;
        if discrete.clock_partition_intermediate_targets.is_empty() {
            return Ok(Some(Vec::new()));
        }
        let Some(excluded) = self.writes_outside_discrete_rows() else {
            return Ok(None);
        };
        let seeds: BTreeMap<_, _> = self
            .initial_seed_rows()
            .into_iter()
            .filter(|seed| seed.source == InitialSeedSource::DiscreteEquation)
            .map(|seed| (seed.target, seed.row))
            .collect();
        Ok(discrete
            .clock_partition_intermediate_targets
            .iter()
            .enumerate()
            .map(|(row, target)| {
                let ScalarSlot::P { index, .. } = *target else {
                    return None;
                };
                if excluded.contains(&index)
                    || !self.has_unique_discrete_clock_owner(*target, index)
                {
                    return None;
                }
                let value = discrete
                    .clock_partition_intermediates
                    .finite_literal_output(row)?;
                let seed = discrete.rhs.finite_literal_output(*seeds.get(&index)?)?;
                (seed.to_bits() == value.to_bits()).then_some(SeededClockLiteral {
                    target: index,
                    value,
                })
            })
            .collect())
    }

    fn has_unique_discrete_clock_owner(&self, target: ScalarSlot, index: usize) -> bool {
        let mut roles = self
            .solve_layout
            .variable_storage_runs
            .iter()
            .filter_map(|run| {
                let ScalarSlot::P { index: base, .. } = run.base else {
                    return None;
                };
                index
                    .checked_sub(base)
                    .filter(|&offset| offset < run.scalar_count)?;
                Some(run.role)
            });
        roles.next() == Some(SolveVariableStorageRole::DiscreteValue)
            && roles.next().is_none()
            && self
                .discrete
                .update_targets
                .iter()
                .filter(|&&slot| slot == target)
                .count()
                == 1
    }
}
