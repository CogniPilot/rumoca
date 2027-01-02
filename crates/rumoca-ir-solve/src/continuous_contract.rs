//! Checked continuous Solve shape, exact derivative ownership and projection correlation.

use super::*;

pub(super) fn validate_continuous_system_shape(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.continuous;
    system
        .reduced_chart_set
        .validate_transfers(&problem.solve_layout)?;
    system
        .refresh_owners
        .validate_compact_root(problem)
        .map_err(
            |error| SolveProblemShapeContractError::ContinuousRefreshOwner {
                detail: error.to_string(),
            },
        )?;
    let blocks = [
        ("continuous.implicit_rhs", &system.implicit_rhs),
        ("continuous.residual", &system.residual),
        ("continuous.manifold_residual", &system.manifold_residual),
        ("continuous.derivative_rhs", &system.derivative_rhs),
    ];
    for (context, block) in blocks {
        block.validate_shape_contract(context)?;
    }
    system.derivative_rhs.validate_exact_output_cover(
        "continuous.derivative_rhs",
        problem.solve_layout.state_scalar_count(),
    )?;
    system
        .refresh_owners
        .validate_against(&system.implicit_rhs)
        .and_then(|()| {
            system
                .refresh_owners
                .validate_projection_ownership(&system.algebraic_projection_plan)
        })
        .map_err(
            |error| SolveProblemShapeContractError::ContinuousRefreshOwner {
                detail: error.to_string(),
            },
        )?;
    for (context, block) in blocks {
        variable_bounds::validate_compute_block_variable_bounds(block, context, &problem.layout)?;
    }
    let implicit_count = system
        .implicit_rhs
        .output_count("continuous.implicit_rhs")?;
    validate_count(
        "continuous.implicit_row_targets",
        implicit_count,
        system.implicit_row_targets.len(),
    )?;
    projection_stages::validate_projection_plan(
        "continuous.algebraic_projection_plan",
        &system.algebraic_projection_plan,
        implicit_count,
        problem.solve_layout.solver_scalar_count(),
    )?;
    // The plan shape check covers row and coordinate bounds. The root
    // inventory binds those pairs to their continuous sources and target owner.
    projection_stages::validate_root_inventory(problem)?;
    let manifold_count = system
        .manifold_residual
        .output_count("continuous.manifold_residual")?;
    validate_manifold_projection_plan(
        "continuous.manifold_projection_plan",
        &system.manifold_projection_plan,
        manifold_count,
        problem.solve_layout.state_scalar_count(),
    )
}
