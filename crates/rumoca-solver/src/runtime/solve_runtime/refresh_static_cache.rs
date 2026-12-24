//! One parameter-static cache shared by every refresh family.
//!
//! Separate numeric and presence buffers permit a complete compiled operation
//! to borrow the same cache without assuming Rust's `Option<f64>` layout.
use std::ops::Range;

use rumoca_ir_solve::{RefreshRows, RefreshSequenceId};
use rustc_hash::FxHashMap;

#[cfg(test)]
mod tests;

#[derive(Clone, Default)]
pub(super) struct StaticRefreshCache {
    pub(super) valid: bool,
    pub(super) params: Vec<f64>,
    pub(super) values: StaticRefreshValues,
    copy_plans: FxHashMap<RefreshSequenceId, Box<[Range<usize>]>>,
}

#[derive(Clone, Default)]
pub(super) struct StaticRefreshValues {
    numbers: Vec<f64>,
    present: Vec<u8>,
}

impl StaticRefreshValues {
    pub(super) fn reset(&mut self, extent: usize) {
        self.numbers.clear();
        self.numbers.resize(extent, 0.0);
        self.present.clear();
        self.present.resize(extent, 0);
    }

    #[cfg(test)]
    pub(super) fn get(&self, index: usize) -> Option<f64> {
        if self.present.get(index).copied()? == 0 {
            return None;
        }
        self.numbers.get(index).copied()
    }

    fn copy_cached_runs(&self, runs: &[Range<usize>], solver_y: &mut [f64]) -> bool {
        if runs.iter().any(|range| {
            range.end > solver_y.len()
                || self
                    .present
                    .get(range.clone())
                    .is_none_or(|present| present.contains(&0))
        }) {
            return false;
        }
        let _span = tracing::debug_span!("me_static_refresh_hit").entered();
        for range in runs {
            solver_y[range.clone()].copy_from_slice(&self.numbers[range.clone()]);
        }
        true
    }

    pub(super) fn set(&mut self, index: usize, value: f64) {
        self.numbers[index] = value;
        self.present[index] = 1;
    }
}

impl StaticRefreshCache {
    pub(super) fn replay(
        &mut self,
        sequence: RefreshSequenceId,
        rows: RefreshRows<'_>,
        solver_y: &mut [f64],
    ) -> bool {
        // The issued sequence identifies the same row selection on every call.
        // Rebuilding numeric cache values does not change its write footprint.
        let runs = self.copy_plans.entry(sequence).or_insert_with(|| {
            copy_runs(rows.iter().map(|row| row.target_index()).collect()).into_boxed_slice()
        });
        self.values.copy_cached_runs(runs, solver_y)
    }

    pub(super) fn prepare_operation_storage(
        &mut self,
        extent: usize,
        keys: usize,
    ) -> Result<(), String> {
        self.params
            .try_reserve_exact(keys)
            .map_err(|error| error.to_string())?;
        self.values
            .numbers
            .try_reserve_exact(extent)
            .map_err(|error| error.to_string())?;
        self.values
            .present
            .try_reserve_exact(extent)
            .map_err(|error| error.to_string())?;
        self.params.resize(keys, 0.0);
        self.values.numbers.resize(extent, 0.0);
        self.values.present.resize(extent, 0);
        Ok(())
    }

    pub(super) fn operation_view(&mut self) -> super::SolveDerivativeCacheView<'_> {
        super::SolveDerivativeCacheView {
            valid: &mut self.valid,
            key_parameters: &mut self.params,
            values: &mut self.values.numbers,
            present: &mut self.values.present,
        }
    }
}

fn copy_runs(mut targets: Vec<usize>) -> Vec<Range<usize>> {
    targets.sort_unstable();
    targets.dedup();
    let mut runs: Vec<Range<usize>> = Vec::new();
    for target in targets {
        match runs.last_mut() {
            Some(last) if last.end == target => last.end += 1,
            _ => runs.push(target..target + 1),
        }
    }
    runs
}
