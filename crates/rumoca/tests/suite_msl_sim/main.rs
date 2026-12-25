//! Umbrella binary for the suites gated behind `msl-sim-tests`, which simulate
//! the pinned Modelica Standard Library tree. See `suite_core/main.rs` for the
//! grouping rules.

mod fixed_delay_stepped;
mod fourbar_connect_order;
mod friction_mode_robot_axis;
mod if97_boiling_curve_fields;
mod move_supplied_derivative;
mod msl_sim_regression;
mod post_commit_projection;
mod selected_medium_through_alias_chain;
mod state_jacobian_oracle;
mod trace_substances_room;
mod trajectory_sensitivity_msl;
