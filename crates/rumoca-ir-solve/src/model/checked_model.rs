//! Immutable execution admission and same-root value/authority checks.

use super::*;

/// An owned model that has passed the complete Solve contract.
pub struct ValidatedSolveModel(SolveModel);

impl ValidatedSolveModel {
    pub fn new(model: SolveModel) -> Result<Self, SolveProblemShapeContractError> {
        model.validate()?;
        Ok(Self(model))
    }

    pub fn model(&self) -> &SolveModel {
        &self.0
    }

    /// Replace one Real initial state without changing its storage shape or program references.
    pub fn set_initial_value(
        &mut self,
        index: usize,
        value: f64,
    ) -> Result<(), SolveInitialValuesError> {
        if !value.is_finite() || index >= self.0.problem.solve_layout.state_scalar_count() {
            return Err(SolveInitialValuesError(
                "initial state override must name a finite state value",
            ));
        }
        self.0.initial_y.set(index, value)
    }

    pub fn into_model(self) -> SolveModel {
        self.0
    }
}

/// Shared layout/value admission used by canonical wire and in-process roots.
/// Read compact initial-value runs directly, never materialize a dense view.
pub fn validate_runtime_value_correlations(
    layout: &VarLayout,
    initial_y: &SolveInitialValues,
    solver_nominals: &[f64],
    parameters: &SolveInitialValues,
) -> Result<(), SolveProblemShapeContractError> {
    let error = |detail: String| SolveProblemShapeContractError::SolverStorage { detail };
    for (field, expected, actual) in [
        ("initial_y", layout.y_scalars(), initial_y.len()),
        ("solver_nominals", layout.y_scalars(), solver_nominals.len()),
        ("parameters", layout.p_scalars(), parameters.len()),
    ] {
        if expected != actual {
            return Err(error(format!(
                "SolveModel {field} contains {actual} entries, expected {expected}"
            )));
        }
    }
    for values in [initial_y, parameters] {
        values.require_finite().map_err(|e| error(e.to_string()))?;
    }
    if solver_nominals
        .iter()
        .any(|&value| !value.is_finite() || value <= 0.0)
    {
        return Err(error(
            "SolveModel solver nominals must be finite and positive".into(),
        ));
    }
    Ok(())
}

impl SolveModel {
    /// Move the already-issued exact decomposition/application owner checks to
    /// the root admission boundary, where raw model assembly is still private
    /// to the candidate. This does not assert semantic AD correctness from
    /// shape or a hash; the artifact constructor still owes its refinement.
    pub(crate) fn validate_existing_artifact_owners(
        &self,
    ) -> Result<(), SolveProblemShapeContractError> {
        let error = |message: String| SolveProblemShapeContractError::ContinuousRefreshOwner {
            detail: message,
        };
        self.validate_structural_source_bindings()?;
        let artifacts = &self.artifacts.continuous;
        let structure = &artifacts.structural;
        if let Some(owner) = structure.checked_assignment() {
            owner
                .check_source(&self.problem)
                .map_err(|error_value| error(error_value.to_string()))?;
        }
        if let [ComputeNode::ScalarPrograms(source)] =
            artifacts.implicit_jacobian_v.nodes.as_slice()
            && let Some(bound) = structure.algebraic_jacobian_source()
            && !source.shares_program_owner(bound)
        {
            return Err(error(
                "projection metadata belongs to a different canonical Jacobian source".into(),
            ));
        }
        if let [ComputeNode::ScalarPrograms(primal)] =
            self.problem.continuous.implicit_rhs.nodes.as_slice()
        {
            for application in structure
                .algebraic_projection()
                .iter()
                .filter_map(ColoredJacobianStructure::jacobian_application)
            {
                if application
                    .primal_source()
                    .is_some_and(|source| !primal.shares_program_owner(source))
                {
                    return Err(error(
                        "projection metadata belongs to a different canonical primal source".into(),
                    ));
                }
            }
        }
        Ok(())
    }

    /// Every edge-omitting relation must have been derived from the actual
    /// immutable JVP owner or a checked composition of those relations. This
    /// admission reads the issued evidence without a second sparsity walk.
    fn validate_structural_source_bindings(&self) -> Result<(), SolveProblemShapeContractError> {
        let p = &self.problem;
        let a = &self.artifacts;
        let c = &a.continuous.structural;
        let solver = p.solve_layout.solver_scalar_count();
        let full = p
            .layout
            .y_scalars()
            .checked_add(p.layout.p_scalars())
            .ok_or_else(|| SolveProblemShapeContractError::SolverStorage {
                detail: "full Jacobian column extent overflow".into(),
            })?;
        let initial_cols = solver.checked_add(p.layout.p_scalars()).ok_or_else(|| {
            SolveProblemShapeContractError::SolverStorage {
                detail: "initial Jacobian column extent overflow".into(),
            }
        })?;
        let error = |context: &str| SolveProblemShapeContractError::ContinuousRefreshOwner {
            detail: format!(
                "{context} structural relation did not issue from this exact Jacobian/placement owner"
            ),
        };
        let check =
            |pattern: &StructuralPattern, rows: usize, cols: usize, owns: bool, context: &str| {
                if pattern.rows() as usize != rows || pattern.columns() as usize != cols || !owns {
                    Err(error(context))
                } else {
                    Ok(())
                }
            };
        if let Some(structure) = c.implicit() {
            let pattern = structure.pattern();
            check(
                pattern,
                p.continuous.implicit_rhs.len()?,
                solver,
                pattern.owns_compute(&a.continuous.implicit_jacobian_v),
                "implicit",
            )?;
        }
        if let Some(structure) = c.manifold() {
            let pattern = structure.pattern();
            check(
                pattern,
                p.continuous.manifold_residual.len()?,
                solver,
                pattern.owns_compute(&a.continuous.manifold_jacobian_v),
                "manifold",
            )?;
        }
        if let Some(structure) = c.derivative() {
            let pattern = structure.pattern();
            let owns = match &a.continuous.compact_full_jacobian_v {
                Some(block) => pattern.owns_compute(block),
                None => pattern.owns_scalar(&a.continuous.full_jacobian_v),
            };
            check(
                pattern,
                p.solve_layout.state_scalar_count(),
                full,
                owns,
                "derivative",
            )?;
        }
        for (source, projections, plan, context) in [
            (
                c.implicit(),
                c.algebraic_projection(),
                &p.continuous.algebraic_projection_plan,
                "algebraic projection",
            ),
            (
                c.manifold(),
                c.manifold_projection(),
                &p.continuous.manifold_projection_plan,
                "manifold projection",
            ),
        ] {
            if projections.is_empty() {
                continue;
            }
            let source = source.ok_or_else(|| error(context))?.pattern();
            let blocks = plan.blocks.scalar_blocks();
            if projections.len() != blocks.len() {
                return Err(error(context));
            }
            for (projection, block) in projections.iter().zip(blocks) {
                let pattern = projection.pattern();
                check(
                    pattern,
                    block.rows.len(),
                    block.y_indices.len(),
                    pattern.owns_projection(source, &block.rows, &block.y_indices),
                    context,
                )?;
                let (directional, full_directional) = if context == "algebraic projection" {
                    (
                        c.algebraic_jacobian_source(),
                        Some(&a.continuous.implicit_jacobian_v_scalar),
                    )
                } else {
                    (
                        match a.continuous.manifold_jacobian_v.nodes.as_slice() {
                            [ComputeNode::ScalarPrograms(source)] => Some(source),
                            _ => None,
                        },
                        None,
                    )
                };
                if !projection
                    .structure
                    .directional_coverage
                    .as_ref()
                    .is_some_and(|proof| proof.matches(directional, full_directional, block))
                {
                    return Err(error(context));
                }
            }
        }
        if let Some(pattern) = c.state_jacobian() {
            let derivative = c
                .derivative()
                .ok_or_else(|| error("state Jacobian"))?
                .pattern();
            let implicit = c.implicit().map(JacobianStructure::pattern);
            let states = p.solve_layout.state_scalar_count();
            check(
                pattern,
                states,
                states,
                pattern.owns_state(
                    derivative,
                    implicit,
                    &p.continuous.algebraic_projection_plan,
                    states,
                    solver,
                ),
                "state Jacobian",
            )?;
        }
        let initialization = &a.initialization.structural;
        if let Some(source) = initialization.residual() {
            let pattern = source.pattern();
            check(
                pattern,
                p.initialization.residual().len()?,
                initial_cols,
                pattern.owns_compute(&a.initialization.residual_jacobian_v),
                "initialization residual",
            )?;
        }
        if !initialization.projection().is_empty() {
            let source = initialization
                .residual()
                .ok_or_else(|| error("initialization projection"))?
                .pattern();
            let blocks = &p.initialization.projection_plan().blocks;
            if initialization.projection().len() != blocks.len() {
                return Err(error("initialization projection"));
            }
            for (projection, block) in initialization.projection().iter().zip(blocks) {
                let pattern = projection.pattern();
                check(
                    pattern,
                    block.rows.len(),
                    block.unknowns.len(),
                    pattern.owns_initialization_projection(source, p, a, block),
                    "initialization projection",
                )?;
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn one_value_model() -> SolveModel {
        let mut model = SolveModel::default();
        model.problem.layout = VarLayout::from_parts(Default::default(), 1, 1);
        model.initial_y = SolveInitialValues::repeat(0., 1).unwrap();
        model.solver_nominals = vec![1.];
        model.parameters = SolveInitialValues::repeat(0., 1).unwrap();
        model
    }

    #[test]
    fn raw_execution_source_cannot_bypass_runtime_value_construction() {
        let source =
            crate::SolveExecutionSource::new(one_value_model()).expect("valid finite layout");
        assert_eq!(source.model().initial_y.value(0), Some(0.));
        let mut bad = one_value_model();
        bad.initial_y = SolveInitialValues::default();
        assert!(crate::SolveExecutionSource::new(bad).is_err());
        let mut bad = one_value_model();
        bad.parameters = SolveInitialValues::repeat(f64::NAN, 1).unwrap();
        assert!(crate::SolveExecutionSource::new(bad).is_err());
        let mut bad = one_value_model();
        bad.solver_nominals = vec![0.];
        assert!(crate::SolveExecutionSource::new(bad).is_err());
    }

    #[test]
    fn independently_minted_equal_jvp_owner_cannot_supply_existing_projection_application() {
        let make = || {
            ScalarProgramBlock::with_source_span(
                vec![vec![
                    LinearOp::Const { dst: 0, value: 1. },
                    LinearOp::StoreOutput { src: 0 },
                ]],
                Span::from_offsets(
                    rumoca_core::SourceId::from_source_name("root_owner.mo"),
                    0,
                    1,
                )
                .require_provenance("root fixture")
                .unwrap(),
            )
            .unwrap()
        };
        let actual = make();
        let foreign = make();
        assert!(!actual.shares_program_owner(&foreign));
        let mut model = SolveModel::default();
        model.artifacts.continuous.implicit_jacobian_v =
            ComputeBlock::from_scalar_program_block(actual.clone()).into();
        model.artifacts.continuous.structural = ContinuousStructuralArtifacts::default()
            .with_algebraic_output_evaluations(
                &AlgebraicProjectionPlan::default(),
                &actual,
                &foreign,
                &actual,
            );
        assert!(model.validate_existing_artifact_owners().is_err());
        model.artifacts.continuous.structural = ContinuousStructuralArtifacts::default()
            .with_algebraic_output_evaluations(
                &AlgebraicProjectionPlan::default(),
                &actual,
                &actual,
                &actual,
            );
        assert!(model.validate_existing_artifact_owners().is_ok());
    }
}

#[cfg(test)]
#[test]
fn stable_root_accepts_its_scalar_derivative_relation_but_rejects_detached_equal_owner() {
    let span = Span::from_offsets(
        rumoca_core::SourceId::from_source_name("detached_derivative.mo"),
        0,
        1,
    );
    let make = |op| {
        ScalarProgramBlock::with_source_span(
            vec![vec![op, LinearOp::StoreOutput { src: 0 }]],
            span.require_provenance("root fixture").unwrap(),
        )
        .unwrap()
    };
    let primal =
        ComputeBlock::from_scalar_program_block(make(LinearOp::LoadY { dst: 0, index: 0 }));
    let layout = VarLayout::from_parts(
        [(String::from("x"), scalar_slot_y(0))]
            .into_iter()
            .collect(),
        1,
        1,
    );
    let problem = SolveProblem::with_derivative_rhs(primal, layout).unwrap();
    let derivative = make(LinearOp::LoadSeed { dst: 0, index: 0 });
    let relation = StructuralPattern::derive_from_scalar_jvp(&derivative, 1, 2, span).unwrap();
    let model = SolveModel {
        problem,
        artifacts: SolveArtifacts {
            continuous: ContinuousSolveArtifacts {
                full_jacobian_v: derivative,
                structural: ContinuousStructuralArtifacts::derived(
                    None,
                    vec![],
                    vec![],
                    None,
                    vec![],
                    Some(relation),
                ),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: SolveInitialValues::repeat(0., 1).unwrap(),
        solver_nominals: vec![1.],
        parameters: SolveInitialValues::repeat(0., 1).unwrap(),
        ..Default::default()
    };
    assert!(ValidatedSolveModel::new(model.clone()).is_ok());
    let mut foreign = model;
    foreign.artifacts.continuous.full_jacobian_v = make(LinearOp::LoadSeed { dst: 0, index: 0 });
    assert!(ValidatedSolveModel::new(foreign).is_err());
}
