//! Every integration test of this crate, built as one binary so the
//! test build links the crate's dependency graph once.

mod galec_c_arrays;
mod galec_c_bound_equalization;
mod galec_c_error_signal;
mod galec_c_formatting;
mod galec_c_marshalling;
mod galec_c_output_defaults;
mod galec_c_solve_routing;
mod galec_c_working_memory;
mod rust_fixed_ode_event_runtime;
mod rust_fixed_ode_event_runtime_mock;
mod support;
