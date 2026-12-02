//! The parameter coordinates that stay fixed while an importer remains in
//! continuous-time mode.

use crate::SolveLayout;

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
}
