//! Check each storage run against its declaration and runtime ownership.

use super::*;

pub(super) fn validate_variable_storage_runs(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    if problem.solve_layout.variable_storage_runs.len()
        != problem.solve_layout.variable_declarations.len()
    {
        return Err(variable_storage_contract(
            0,
            "storage and declaration catalogs have different lengths",
        ));
    }
    for (variable, storage) in problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .copied()
        .enumerate()
    {
        let declaration = problem.solve_layout.variable_declarations[variable];
        if storage.role != declaration.role() || storage.value_kind != declaration.value_kind() {
            return Err(variable_storage_contract(
                variable,
                "storage role or kind disagrees with its immutable declaration",
            ));
        }
        let role_uses_p = matches!(
            storage.role,
            SolveVariableStorageRole::Parameter
                | SolveVariableStorageRole::Constant
                | SolveVariableStorageRole::ExternalInput
                | SolveVariableStorageRole::DiscreteReal
                | SolveVariableStorageRole::DiscreteValue
        );
        let (base, extent, base_uses_p) = match storage.base {
            ScalarSlot::P { index, .. } => (index, problem.layout.p_scalars(), true),
            ScalarSlot::Y { index, .. } => (index, problem.layout.y_scalars(), false),
            ScalarSlot::Time | ScalarSlot::Constant(_) => {
                return Err(variable_storage_contract(
                    variable,
                    "storage base is not a mutable Y/P coordinate",
                ));
            }
        };
        if role_uses_p != base_uses_p {
            return Err(variable_storage_contract(
                variable,
                "storage column disagrees with its typed variable role",
            ));
        }
        if declaration.initialization_input().is_some() {
            validate_host_parameter(problem, variable, base, storage.scalar_count)?;
        }
        let kind_matches_role = match storage.role {
            SolveVariableStorageRole::State
            | SolveVariableStorageRole::Algebraic
            | SolveVariableStorageRole::Output
            | SolveVariableStorageRole::DiscreteReal => {
                storage.value_kind == SolveVariableValueKind::Real
            }
            SolveVariableStorageRole::DiscreteValue => matches!(
                storage.value_kind,
                SolveVariableValueKind::Integer
                    | SolveVariableValueKind::Boolean
                    | SolveVariableValueKind::Enumeration
            ),
            SolveVariableStorageRole::Parameter
            | SolveVariableStorageRole::Constant
            | SolveVariableStorageRole::ExternalInput => true,
        };
        if !kind_matches_role {
            return Err(variable_storage_contract(
                variable,
                "value kind disagrees with its typed variable role",
            ));
        }
        if !variable_time_domain_matches_role(declaration, storage.role) {
            return Err(variable_storage_contract(
                variable,
                "effective time domain disagrees with its typed variable role",
            ));
        }
        let end = base.checked_add(storage.scalar_count).ok_or_else(|| {
            variable_storage_contract(variable, "storage scalar range overflowed")
        })?;
        if end > extent {
            return Err(variable_storage_contract(
                variable,
                "storage scalar range exceeds its Y/P column",
            ));
        }
    }
    Ok(())
}

/// The declaration already requires an Integer parameter and the storage
/// proof has established P membership. Only the host can write this slot.
fn validate_host_parameter(
    problem: &SolveProblem,
    variable: usize,
    index: usize,
    scalar_count: usize,
) -> Result<(), SolveProblemShapeContractError> {
    if scalar_count != 1 || index >= problem.solve_layout.parameter_count {
        return Err(variable_storage_contract(
            variable,
            "host input must own one parameter slot",
        ));
    }
    runtime_flags::validate_writers(problem, index)
        .map_err(|_| variable_storage_contract(variable, "host input has an equation writer"))
}

fn variable_time_domain_matches_role(
    declaration: SolveVariableDeclaration,
    role: SolveVariableStorageRole,
) -> bool {
    match role {
        SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant => {
            declaration.time_domain() == SolveVariableTimeDomain::Static
        }
        SolveVariableStorageRole::DiscreteReal | SolveVariableStorageRole::DiscreteValue => {
            declaration.time_domain() == SolveVariableTimeDomain::EventDiscrete
        }
        SolveVariableStorageRole::Algebraic | SolveVariableStorageRole::Output => matches!(
            declaration.time_domain(),
            SolveVariableTimeDomain::ContinuousTime | SolveVariableTimeDomain::EventDiscontinuous
        ),
        SolveVariableStorageRole::ExternalInput | SolveVariableStorageRole::State => {
            declaration.time_domain() == SolveVariableTimeDomain::ContinuousTime
        }
    }
}

fn variable_storage_contract(
    variable: usize,
    detail: &'static str,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::DiscreteCertificate {
        context: "solve_layout.variable_storage_runs",
        row: variable,
        detail,
        span: None,
    }
}
