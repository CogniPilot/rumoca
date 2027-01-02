//! The shared numerical owner of a frozen-event initial coordinate.
//! Callers needing runtime event iteration use the FMI event protocol instead.
use crate::runtime::pre_params::commit_pre_params_after_event;
use crate::runtime::solve_ops::RuntimeSolveError;
use crate::runtime::solve_runtime::SolveRuntime;

const SETTLE_TOL: f64 = 1e-9;
const SETTLE_MAX_ITERS: usize = 64;

/// Re-settle the already prepared immutable model's initial coordinate with
/// the supplied parameter point. This does not grant sensitivity admission;
/// that adapter accepts only its root-issued proof and chosen parameter tuple.
pub fn settle_prepared_runtime_vectors(
    runtime: &SolveRuntime,
    t_start: f64,
    mut params: Vec<f64>,
) -> Result<(Vec<f64>, Vec<f64>), RuntimeSolveError> {
    let model = runtime.model();
    if !t_start.is_finite()
        || params.len() != model.problem.layout.p_scalars()
        || params.iter().any(|value| !value.is_finite())
    {
        return Err(RuntimeSolveError::solve_ir(
            "initial parameter coordinates must match the finite prepared layout",
        ));
    }
    let mut y = model.initial_y.to_vec();
    // Starts overwritten by the seeded discrete rows retain their pre values.
    let seed_starts = runtime.initial_seed_pre_starts(&params)?;
    runtime.settle_initialization_system(
        &mut y,
        &mut params,
        t_start,
        SETTLE_TOL,
        SETTLE_MAX_ITERS,
    )?;
    let state_count = model.state_scalar_count();
    let state = &y[..state_count.min(y.len())];
    runtime.update_relation_memory_from_state(
        t_start,
        state,
        &mut params,
        SETTLE_TOL,
        SETTLE_MAX_ITERS,
    )?;
    runtime.refresh_algebraic_and_output_slots(
        t_start,
        &mut y,
        &params,
        SETTLE_TOL,
        SETTLE_MAX_ITERS,
    )?;
    commit_pre_params_after_event(model, &y, &mut params, SETTLE_TOL);
    runtime.keep_initial_seed_pre_params(&mut params, &seed_starts)?;
    if y.iter().chain(&params).any(|value| !value.is_finite()) {
        return Err(RuntimeSolveError::solve_ir(
            "settled initial coordinate is not finite",
        ));
    }
    Ok((y, params))
}
