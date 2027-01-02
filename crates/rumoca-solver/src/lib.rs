//! Backend-neutral simulation contracts and runtime helpers for Rumoca.
#![cfg_attr(coverage_nightly, feature(coverage_attribute))]

#[cfg(not(kani))]
mod backend_options;

#[cfg(not(kani))]
pub use backend_options::{BackendOptions, BackendOptionsError, NumericalBackend};
#[cfg(not(kani))]
pub mod fixed_step;
#[cfg(not(kani))]
pub mod fmi_me;
#[cfg(not(kani))]
mod input_schedule;
#[cfg(not(kani))]
mod numerics;
#[cfg(rumoca_qualification)]
mod qualification;
#[cfg(not(kani))]
pub mod report_payload;
#[cfg(not(kani))]
pub mod runtime;
#[cfg(kani)]
mod runtime;
#[cfg(not(kani))]
pub mod solver;
#[cfg(not(kani))]
pub mod sparse_lu;
#[cfg(all(test, not(kani)))]
mod test_fixtures;
#[cfg(not(kani))]
pub mod timeline;
mod verification;

#[cfg(not(kani))]
pub use input_schedule::{InputBreakpoint, InputSchedule};
#[cfg(not(kani))]
pub use report_payload::{
    SimulationRequestSummary, SimulationRunMetrics, build_simulation_metrics_value,
    build_simulation_payload, projection_fallbacks_value,
};
/// The elementary Real functions, for the kernels generated into this crate. A
/// numerical driver may not name the compiler core.
#[cfg(not(kani))]
pub(crate) use rumoca_core::real_math;
#[cfg(not(kani))]
pub use runtime::derivative_timing::{DerivativeRhsTiming, measure_derivative_rhs};
#[cfg(not(kani))]
pub use runtime::eval_at::{EvalAtReport, EvalAtSlot};
#[cfg(not(kani))]
pub use runtime::event_newton::{CoupledEventNewtonModel, solve_coupled_event_newton};
#[cfg(not(kani))]
pub use runtime::fallbacks::{
    ProjectionFallback, ProjectionFallbackCounts, ProjectionFallbackReport, ProjectionSite,
    projection_fallbacks, reset_projection_fallbacks, shared_value_proof_failures,
};
#[cfg(not(kani))]
pub use runtime::hotpath_stats::{
    AffineLinearizationCounts, HotpathStatsSnapshot, affine_linearization_counts, note_integrator,
    reset as reset_step_counts, reset_affine_linearization_counts, snapshot as step_counts,
};
#[cfg(not(kani))]
pub use runtime::jacobian::{
    JacobianReport, ObjectiveGradientReport, ParameterJacobianReport, SteadyStateSensitivityReport,
};
#[cfg(not(kani))]
pub use runtime::mass_matrix::{PreparedMassMatrix, solve_mass_matrix};
#[cfg(not(kani))]
pub use runtime::pre_params::{
    clear_scheduled_root_relation_memory, commit_pre_params_after_event,
    commit_pre_params_after_event_at, update_slot, write_pre_params_from_sources,
};
#[cfg(not(kani))]
pub use runtime::prepared_vectors::settle_prepared_runtime_vectors;
#[cfg(not(kani))]
pub use runtime::report::{
    DRIVER_TRACE_TARGET, RuntimeProgressSnapshot, RuntimeTraceContext, runtime_progress_snapshot,
    trace_runtime_done, trace_runtime_progress, trace_runtime_start, trace_runtime_step_fail,
    trace_runtime_timeout,
};
#[cfg(not(kani))]
pub use runtime::schedule::{
    CoincidentScheduledEvent, RuntimeEventStop, RuntimeStopSchedule, SolveStopSchedule, StopPhases,
    coincident_scheduled_event, initial_runtime_event_stop, initial_static_event_pre_mode,
    merge_runtime_event_stops,
};
#[cfg(not(kani))]
pub use runtime::solve_events::{
    apply_discrete_slot_values, current_dynamic_time_event_stop, eval_event_actions_with_context,
    next_runtime_event_stop, visible_values_with_context,
};
#[cfg(not(kani))]
pub use runtime::solve_ops::{
    EventActionOutcome, EventPreMode, EventPreSources, RootCrossing, RuntimeSolveError,
    apply_discrete_slot_value, convert_variable_meta, discrete_row_active_at,
    discrete_row_pre_mode, event_eval_params_for_pre_mode, event_eval_params_for_row_pre_mode,
    first_root_crossing, orient_typed_root_zeros, push_visible_values,
    relation_memory_value_from_root, replace_last_visible_values, root_crossed, root_crossings,
    root_crossings_with_relation_memory, root_value_crossed, row_reads_solver_or_time,
    runtime_value_changed, runtime_values_changed, update_relation_memory_slots,
};
#[cfg(not(kani))]
pub use runtime::solve_runtime::{
    AlgebraicLinearization, AlgebraicSettle, BlockResidualSplitCounts, CompileRefusal,
    CompiledProgramsCommitting, CompiledSolveAssignmentSchedule, CompiledSolveDerivativeOperation,
    CompiledSolveEventObservation, CompiledSolveEventTransaction, CompiledSolveExpression,
    CompiledSolveJacobianExpression, CompiledSolveModelStateJacobian,
    CompiledSolveProjectionJacobian, CompiledSolveTargetValues, EventTransactionExecution,
    EventUpdateRowFilter, InitialEventObservation, ModelStateJacobianPreparation,
    ModelStateJacobianRequest, PrecompiledSolveBackend, PrecompiledSolveBackendBuilder,
    ProgramOutputCommit, ProjectedEventUpdateInput, ProjectedInitialEventInput,
    ProjectedInitialEventOutcome, ProjectedPostInitialEventInput, ReferenceReverseExecution,
    RepeatedStartSolves, ScalarExecutionView, SolveDerivativeCacheView,
    SolveDerivativeOperationFailure, SolveExecutionBackend, SolveRuntime, SolveRuntimeModel,
    block_residual_split_counts, reset_block_residual_split_counts, take_repeated_start_solves,
};
#[cfg(not(kani))]
pub use runtime::time::{
    event_solver_step_cap, stop_time_reached_with_tol, time_advanced_with_tol, time_match_with_tol,
};
#[cfg(not(kani))]
pub use runtime::timeout::{
    SolverDeadlineGuard, TimeoutBudget, TimeoutExceeded, is_solver_timeout_panic,
    panic_on_expired_solver_deadline, run_timeout_result, run_timeout_step,
    run_timeout_step_result,
};
#[cfg(not(kani))]
pub use runtime::trajectory::{
    ForwardSensitivityTrajectory, PluginBuilder, QuadratureIntegrand, TrajectoryConfig,
    TrajectoryError, TrajectoryProblem, forward_sensitivity_trajectory,
};
#[cfg(not(kani))]
pub use runtime::trajectory_objective::{
    DataSeries, ObjectiveGradient, ResolvedObjective, RunningKind, RunningTerm, TerminalTerm,
    TrajectoryObjective, adjoint_objective_gradient, forward_objective_gradient,
};
#[cfg(not(kani))]
pub use solver::{
    DEFAULT_CHECKPOINT_BUDGET_BYTES, MODEL_MESSAGE_CODE, SimBackend, SimDiagnostic,
    SimExecutionEngine, SimExecutionPolicy, SimExecutionReceipt, SimMatrixOutput, SimMatrixOutputs,
    SimNativeDecline, SimNativeRefusal, SimOptions, SimPacingMode, SimProgramAdoption, SimResult,
    SimSolverMode, SimTermination, SimVariableMeta, WARNING_ASSERTION_CODE,
};

#[cfg(test)]
mod fixture_layout;
