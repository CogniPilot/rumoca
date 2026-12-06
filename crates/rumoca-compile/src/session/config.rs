use rumoca_phase_flatten::ConnectorQuantityPolicy;
use rumoca_phase_instantiate::{DEFAULT_INSTANTIATION_DEPTH_LIMIT, InstantiateOptions};
use rumoca_phase_typecheck::UnitMetadataPolicy;
use std::sync::Once;

static RAYON_INIT: Once = Once::new();

/// Configuration for a compilation session.
#[derive(Debug, Clone)]
pub struct SessionConfig {
    /// Enable parallel compilation.
    pub parallel: bool,
    /// Maximum concrete class/component nesting allowed during instantiation.
    pub instantiation_depth_limit: usize,
    /// Keep an equation conditional whose guard reads a tunable parameter as a
    /// run-time branch also where its arms read different unknowns by value
    /// but differentiate the same ones (`rumoca compile
    /// --retain-parameter-guards`, `rumoca_phase_dae::ToDaeOptions`).
    pub retain_parameter_guards: bool,
    /// Policy for invalid `unit` and `displayUnit` metadata strings.
    pub unit_metadata_policy: UnitMetadataPolicy,
    /// Policy for connector quantity mismatches during flattening.
    pub connector_quantity_policy: ConnectorQuantityPolicy,
    /// Let a user document load the embedded numerics packages it names
    /// (`rumoca --numerics`). Off by default: the numerics serve rumoca's own
    /// compilations, and a user's path has them only when asked for, or when a
    /// source root such as MODELICAPATH provides `Rumoca` (SPEC_0055 NUM-030).
    pub user_numerics: bool,
}

impl Default for SessionConfig {
    fn default() -> Self {
        Self {
            parallel: false,
            instantiation_depth_limit: DEFAULT_INSTANTIATION_DEPTH_LIMIT,
            retain_parameter_guards: false,
            unit_metadata_policy: UnitMetadataPolicy::Strict,
            connector_quantity_policy: ConnectorQuantityPolicy::Strict,
            user_numerics: false,
        }
    }
}

impl SessionConfig {
    pub(super) fn instantiate_options(&self) -> InstantiateOptions {
        InstantiateOptions {
            depth_limit: self.instantiation_depth_limit,
            ..InstantiateOptions::default()
        }
    }

    pub(super) fn dae_options(&self) -> rumoca_phase_dae::ToDaeOptions {
        rumoca_phase_dae::ToDaeOptions {
            retain_parameter_guards: self.retain_parameter_guards,
        }
    }
}

/// Initialize rayon thread pool with shared compiler worker sizing and 16MB stack per thread.
///
/// The large stack size is needed for deep MSL class hierarchies.
pub(super) fn init_rayon_pool() {
    RAYON_INIT.call_once(|| {
        let num_threads = crate::parallelism::default_worker_threads();
        rayon::ThreadPoolBuilder::new()
            .num_threads(num_threads)
            .stack_size(16 * 1024 * 1024) // 16 MB per thread for deep class hierarchies
            .build_global()
            .ok(); // Ignore error if pool already initialized
    });
}
