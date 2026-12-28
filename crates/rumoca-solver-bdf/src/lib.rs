//! Variable-order BDF and NDF integration over the opaque Model Exchange interface.
//! The host owns model preparation, events, trace recording and session lifecycle.

// Byte-for-byte Rust target output checked by numerics_codegen.
#[rustfmt::skip]
mod kernels;
mod me_integrator;
mod options;

#[cfg(feature = "automatic")]
pub use me_integrator::automatic_integrator;
pub use me_integrator::{
    model_exchange_integrator, model_exchange_integrator_with_observation,
    model_exchange_integrator_with_work_counts,
};
pub use options::{BdfMethod, BdfOptions};
