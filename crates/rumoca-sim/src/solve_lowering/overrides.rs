//! Solver-neutral simulation overrides over checked declarations.

use std::collections::{HashMap, HashSet};

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use rumoca_ir_solve::RefreshProfile;
use rumoca_solver::SimOptions;

use super::diagnostics::SimulationDiagnosticError;

pub fn lower_for_simulation_with_overrides(
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<solve::SolveModel, SimulationDiagnosticError> {
    let overrides = tunable_param_overrides(model, opts)?;
    let mut solve_model =
        super::entry::lower_dae_for_simulation_with_stage_timing_and_param_overrides(
            model,
            opts,
            &overrides,
            |_| {},
        )?
        .0;
    apply_state_overrides(&mut solve_model, opts)?;
    Ok(solve_model)
}

/// Lower one simulation model while retaining the phase-owned DAE/Solve
/// correlation needed for FMI construction or canonical component wire.
pub fn lower_correlated_for_simulation_with_overrides<'source>(
    model: &'source dae::Dae,
    opts: &SimOptions,
) -> Result<rumoca_phase_solve::LoweredSolveModel<'source>, SimulationDiagnosticError> {
    lower_correlated_for_lanes(model, opts, solve::SolveArithmeticProfile::BINARY64)
}

/// [`lower_correlated_for_simulation_with_overrides`] with the rows and the
/// typed call owners issued in `arithmetic`, the profile a lane target prints
/// (WGSL: binary32 Real, 32-bit Integer). A constant or an owner the profile
/// cannot represent is refused at its source.
pub fn lower_correlated_for_lanes<'source>(
    model: &'source dae::Dae,
    opts: &SimOptions,
    arithmetic: solve::SolveArithmeticProfile,
) -> Result<rumoca_phase_solve::LoweredSolveModel<'source>, SimulationDiagnosticError> {
    lower_correlated_for_profile(model, opts, RefreshProfile::Scalar, arithmetic.into())
}

/// [`lower_correlated_for_simulation_with_overrides`] whose retained typed
/// calls use `call_arithmetic`, as a device target selects it.
pub fn lower_correlated_for_simulation_with_call_arithmetic<'source>(
    model: &'source dae::Dae,
    opts: &SimOptions,
    call_arithmetic: rumoca_ir_solve::SolveArithmeticProfile,
) -> Result<rumoca_phase_solve::LoweredSolveModel<'source>, SimulationDiagnosticError> {
    lower_correlated_for_profile(
        model,
        opts,
        RefreshProfile::Scalar,
        rumoca_phase_solve::SolveModelArithmetic {
            rows: solve::SolveArithmeticProfile::BINARY64,
            calls: call_arithmetic,
        },
    )
}

/// Lower one model for the retained native owner, whose refresh owners may be
/// compact (see [`RefreshProfile`]). The scalar runtime refuses such a model.
pub fn lower_correlated_for_native_execution_with_overrides<'source>(
    model: &'source dae::Dae,
    opts: &SimOptions,
) -> Result<rumoca_phase_solve::LoweredSolveModel<'source>, SimulationDiagnosticError> {
    lower_correlated_for_profile(
        model,
        opts,
        RefreshProfile::NativeCompact,
        solve::SolveArithmeticProfile::BINARY64.into(),
    )
}

fn lower_correlated_for_profile<'source>(
    model: &'source dae::Dae,
    opts: &SimOptions,
    profile: RefreshProfile,
    arithmetic: rumoca_phase_solve::SolveModelArithmetic,
) -> Result<rumoca_phase_solve::LoweredSolveModel<'source>, SimulationDiagnosticError> {
    let overrides = tunable_param_overrides(model, opts)?;
    let (mut lowered, _) = super::entry::lower_correlated_for_simulation_with_profile(
        model,
        opts,
        &overrides,
        profile,
        arithmetic,
        |_| {},
    )?;
    apply_correlated_simulation_overrides(&mut lowered, model, opts)?;
    Ok(lowered)
}

pub fn lower_for_differentiation_with_overrides(
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<solve::SolveModel, SimulationDiagnosticError> {
    lower_for_simulation_with_overrides(model, opts)
}

pub(crate) fn tunable_param_overrides(
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<HashMap<String, f64>, SimulationDiagnosticError> {
    if opts.param_overrides.is_empty() {
        return Ok(HashMap::new());
    }
    model.inspect(|view| {
        let mut tunable_names = HashSet::new();
        let mut structural_names = HashSet::new();
        for (_, variable) in view.variables().filter(|(_, variable)| {
            matches!(
                variable.role(),
                dae::VariableRole::Parameter | dae::VariableRole::Constant
            )
        }) {
            record_parameter_names(variable, &mut tunable_names, &mut structural_names);
        }

        let mut overrides = HashMap::with_capacity(opts.param_overrides.len());
        for (name, value) in &opts.param_overrides {
            if !value.is_finite() {
                return Err(invalid(format!("override for `{name}` must be finite")));
            }
            if tunable_names.contains(name) {
                overrides.insert(name.clone(), *value);
            } else if structural_names.contains(name) {
                return Err(invalid(format!(
                    "`{name}` is structural or constant; change it by recompiling"
                )));
            } else {
                return Err(invalid(format!(
                    "`{name}` is not a tunable parameter of this model"
                )));
            }
        }
        Ok(overrides)
    })
}

/// Scalar names of every declared input of `model`.
pub(crate) fn input_scalar_names(model: &dae::Dae) -> HashSet<String> {
    model.inspect(|view| {
        view.variables()
            .filter(|(_, variable)| variable.role() == dae::VariableRole::Input)
            .flat_map(|(_, variable)| {
                (0..variable.scalar_count()).filter_map(move |scalar| variable.scalar_name(scalar))
            })
            .collect()
    })
}

/// Scalar names of the declared inputs of `model` that carry no default
/// binding, so that only a runtime value can fix them.
pub(crate) fn inputs_without_default(model: &dae::Dae) -> Vec<String> {
    model.inspect(|view| {
        view.variables()
            .filter(|(_, variable)| {
                variable.role() == dae::VariableRole::Input && variable.binding().is_none()
            })
            .flat_map(|(_, variable)| {
                (0..variable.scalar_count()).filter_map(move |scalar| variable.scalar_name(scalar))
            })
            .collect()
    })
}

pub(super) fn initial_input_values(
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<HashMap<String, f64>, SimulationDiagnosticError> {
    if opts.initial_inputs.is_empty() {
        return Ok(HashMap::new());
    }
    let input_names = input_scalar_names(model);
    let mut values = HashMap::with_capacity(opts.initial_inputs.len());
    for (name, value) in &opts.initial_inputs {
        if !value.is_finite() {
            return Err(invalid(format!("initial input `{name}` must be finite")));
        }
        if !input_names.contains(name) {
            return Err(invalid(format!("`{name}` is not an input of this model")));
        }
        values.insert(name.clone(), *value);
    }
    Ok(values)
}

/// The options a run with an input schedule lowers with: the values the
/// schedule holds at `t_start` join the initial inputs, an explicit initial
/// input winning over a scheduled one. A name the schedule writes only mid-run
/// is rejected here, before any solve, rather than at the input event that
/// would first apply it.
#[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
pub(crate) fn options_with_scheduled_start_inputs(
    model: &dae::Dae,
    opts: &SimOptions,
    schedule: &rumoca_solver::InputSchedule,
) -> Result<SimOptions, SimulationDiagnosticError> {
    let input_names = input_scalar_names(model);
    if let Some(name) = schedule
        .input_names()
        .find(|name| !input_names.contains(*name))
    {
        return Err(invalid(format!("`{name}` is not an input of this model")));
    }
    let mut initial_inputs = schedule.values_at_start(opts.t_start);
    initial_inputs.extend(opts.initial_inputs.iter().cloned());
    Ok(SimOptions {
        initial_inputs,
        ..opts.clone()
    })
}

fn record_parameter_names(
    variable: dae::VariableView<'_>,
    tunable_names: &mut HashSet<String>,
    structural_names: &mut HashSet<String>,
) {
    let names = (0..variable.scalar_count()).map(|scalar| {
        variable
            .scalar_name(scalar)
            .expect("checked scalar variable has a name")
    });
    if variable.role() == dae::VariableRole::Parameter && variable.is_tunable() {
        tunable_names.extend(names);
    } else {
        structural_names.extend(names);
    }
}

fn verify_parameter_overrides(
    solve_model: &solve::SolveModel,
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<(), SimulationDiagnosticError> {
    // Parameter overrides must be incorporated while evaluating dependent
    // bindings, so rebuilding in place here would be incorrect. Verify that
    // callers supplied a model assembled through the override-aware entry.
    let expected = tunable_param_overrides(model, opts)?;
    for (name, value) in expected {
        let Some(solve::ScalarSlot::P { index, .. }) = solve_model.problem.layout.binding(&name)
        else {
            return Err(invalid(format!(
                "`{name}` has no runtime parameter slot and cannot be overridden"
            )));
        };
        let Some(actual) = solve_model.parameters.value(index) else {
            return Err(invalid(format!(
                "runtime parameter slot for `{name}` is outside the parameter vector"
            )));
        };
        if actual != value {
            return Err(invalid(format!(
                "override for `{name}` was not applied while evaluating dependent bindings"
            )));
        }
    }
    Ok(())
}

/// Apply experiment overrides through the phase-owned correlated aggregate,
/// without exposing mutable Solve IR before FMI construction.
pub(crate) fn apply_correlated_simulation_overrides(
    lowered: &mut rumoca_phase_solve::LoweredSolveModel<'_>,
    model: &dae::Dae,
    opts: &SimOptions,
) -> Result<(), SimulationDiagnosticError> {
    verify_parameter_overrides(lowered.model(), model, opts)?;
    for (name, value) in &opts.start_overrides {
        lowered
            .set_initial_state(name, *value)
            .map_err(super::entry::model_lowering_error)?;
    }
    Ok(())
}

fn apply_state_overrides(
    solve_model: &mut solve::SolveModel,
    opts: &SimOptions,
) -> Result<(), SimulationDiagnosticError> {
    let state_count = solve_model.state_scalar_count();
    for (name, value) in &opts.start_overrides {
        if !value.is_finite() {
            return Err(invalid(format!(
                "start override for `{name}` must be finite"
            )));
        }
        let index = solve_model
            .problem
            .solver_index(name)
            .filter(|index| *index < state_count)
            .ok_or_else(|| invalid(format!("`{name}` is not a state of this model")))?;
        solve_model.initial_y.set(index, *value).map_err(|_| {
            invalid(format!(
                "state `{name}` has no initial-value slot in the checked Solve model"
            ))
        })?;
    }
    Ok(())
}

fn invalid(message: impl Into<String>) -> SimulationDiagnosticError {
    SimulationDiagnosticError::InvalidOverride {
        message: message.into(),
    }
}
