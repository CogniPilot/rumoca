//! The parameter coordinates that stay fixed while an importer remains in
//! continuous-time mode.

use crate::{IndexIntervals, SolveLayout};

/// Parameter coordinates whose values a continuous refresh may cache.
///
/// Declared parameters occupy the immutable prefix and external inputs follow
/// it. A value that reads only these slots (and no time, state or seed) is a
/// pure function of them: the runtime caches it keyed by the exact bits of
/// every slot static rows read, so an input write recomputes it and an
/// unchanged input reuses it. The hidden homotopy slot is outside that prefix
/// because initialization sweeps it, but every exit from initialization pins it
/// to the actual-system endpoint (`lambda = 1`). It is therefore equally
/// static.
///
/// Static is about caching, not about time. An importer may move an input
/// inside an accepted interval, so root search fixes only the static values
/// that read no input (`RefreshPlan::input_free_static_targets`), and every
/// slot but an external input is fixed within an accepted interval there
/// (`root_search.rs` `static_root`).
#[derive(Clone, Copy, Debug)]
pub struct ContinuousStaticParameters {
    pub immutable_prefix: usize,
    pub homotopy_endpoint: Option<usize>,
}

impl ContinuousStaticParameters {
    pub fn from_layout(layout: &SolveLayout) -> Self {
        Self {
            immutable_prefix: layout.parameter_count + layout.input_scalar_names().len(),
            homotopy_endpoint: layout.initial_homotopy_parameter_index,
        }
    }

    pub fn contains(self, index: usize) -> bool {
        index < self.immutable_prefix || self.homotopy_endpoint == Some(index)
    }

    /// Test the complete read set without enumerating the scalars of each tensor.
    pub fn contains_intervals(self, reads: &IndexIntervals) -> bool {
        reads.intervals().all(|read| {
            let (first, last) = (*read.start(), *read.end());
            last < self.immutable_prefix
                || (self.homotopy_endpoint == Some(last)
                    && (first == last || last == self.immutable_prefix))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every subset of eight coordinates is covered as its members are.
    fn assert_coverage_matches_membership(parameters: ContinuousStaticParameters) {
        for mask in 0u16..256 {
            let reads = IndexIntervals::of((0..8).filter(|index| mask & (1 << index) != 0));
            assert_eq!(
                parameters.contains_intervals(&reads),
                reads.iter().all(|index| parameters.contains(index))
            );
        }
    }

    #[test]
    fn compact_read_coverage_matches_scalar_membership_with_or_without_a_gap() {
        for immutable_prefix in 0..8 {
            for homotopy_endpoint in (0..8).map(Some).chain([None]) {
                assert_coverage_matches_membership(ContinuousStaticParameters {
                    immutable_prefix,
                    homotopy_endpoint,
                });
            }
        }
    }
}
