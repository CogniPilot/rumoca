//! Every integration test of this crate, built as one binary so the
//! test build links the crate's dependency graph once.

mod compute_kernels;
mod exact_assignments;
mod extrema_semantics;
mod matrix_kernels;
mod native_array_assignments;
mod native_program;
mod retained_native_program;
mod retained_native_source;
mod sign_semantics;
mod support;
mod typed_calls;
