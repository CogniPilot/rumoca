//! Umbrella binary for GALEC-family integration suites. The compiler and
//! differential-execution checks run without optional features; the eFMU
//! container members are enabled only by `fmu-packaging`.
//!
//! Both container members define identically named tests (they pin the same container
//! invariants for the Algorithm Code and Production Code tracks); the module
//! prefix keeps the two sets distinct inside the shared binary.

mod cc_support;
mod cli_support;
mod cli_target_embedded_c_galec;
mod galec_branch_element_drop;
mod galec_call_boundary;
mod galec_emission_policy;
mod galec_enumeration_status;
mod galec_equation_pre;
mod galec_equivalence;
mod galec_fold_carry_in_place;
mod galec_guarded_element_writes;
mod galec_index_function_faults;
mod galec_integer_sign;
mod galec_loop_step;
mod galec_parameter_ranges;
mod galec_periodic_real;
mod galec_signed_zero;
mod galec_single_element_index;
mod galec_slice_value_bounds;
mod galec_solve_c_else_arms;
mod galec_solve_c_faults;
mod galec_solve_c_inline_fp;
mod galec_solve_digest_routing;
mod galec_solve_refinement;
mod galec_store_order;
#[cfg(feature = "fmu-packaging")]
mod galec_tiled_product;

#[cfg(feature = "fmu-packaging")]
mod cli_target_galec;
#[cfg(feature = "fmu-packaging")]
mod cli_target_galec_production;
#[cfg(feature = "fmu-packaging")]
mod container_xml_support;
#[cfg(feature = "fmu-packaging")]
mod metadata_support;
