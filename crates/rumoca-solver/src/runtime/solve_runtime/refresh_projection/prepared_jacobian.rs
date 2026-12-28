use super::*;

/// Bind the structural selections and the executable directional program
/// together. Scalarizing several compute nodes produces a new owner, so its
/// applications must be derived from that view before backend preparation.
pub(in crate::runtime::solve_runtime) fn projection_programs(
    model: &solve::SolveModel,
    primal: &solve::ScalarProgramBlock,
) -> Result<
    (
        solve::ContinuousStructuralArtifacts,
        solve::ScalarProgramBlock,
    ),
    EvalSolveError,
> {
    let artifacts = &model.artifacts.continuous;
    validate_projection_primal_source(primal, &artifacts.structural)?;
    let directional =
        projection_jacobian_source(&artifacts.implicit_jacobian_v, &artifacts.structural)?;
    let mut structures = artifacts.structural.clone();
    if structures
        .algebraic_jacobian_source()
        .is_some_and(|bound| !directional.shares_program_owner(bound))
    {
        structures = structures.with_algebraic_output_evaluations(
            &model.problem.continuous.algebraic_projection_plan,
            primal,
            &directional,
            &artifacts.implicit_jacobian_v_scalar,
        );
    }
    Ok((structures, directional))
}

pub(crate) fn projection_jacobian_source(
    canonical: &solve::ComputeBlock,
    structures: &solve::ContinuousStructuralArtifacts,
) -> Result<solve::ScalarProgramBlock, EvalSolveError> {
    if let [solve::ComputeNode::ScalarPrograms(source)] = canonical.nodes.as_slice()
        && let Some(bound) = structures.algebraic_jacobian_source()
        && !source.shares_program_owner(bound)
    {
        return Err(EvalSolveError::InvalidRow {
            message: "projection metadata belongs to a different canonical Jacobian source".into(),
            span: source.first_source_span(),
        });
    }
    to_scalar_program_block(canonical).map_err(Into::into)
}

/// Backend preparation follows the issued value-execution paths. A complete
/// causal certificate returns before projection; initialization row probes
/// additionally project their recorded settled-read cones directly.
pub(crate) fn projection_jacobian_demand(
    model: &solve::SolveModel,
    settled_read_cones: Option<&[Box<[usize]>]>,
) -> Result<BTreeSet<usize>, EvalSolveError> {
    let owners = &model.problem.continuous.refresh_owners;
    let mut demanded = BTreeSet::new();
    let plans = owners
        .plans()
        .chain(
            owners
                .root_after_derivative()
                .map(|relation| relation.remainder()),
        )
        .chain(
            owners
                .algebraic_after_derivative()
                .map(|relation| relation.remainder()),
        )
        .chain(
            owners
                .clock_events_after_event()
                .iter()
                .map(|relation| relation.remainder()),
        );
    for plan in plans {
        if !plan.causal_solution_certified {
            demanded.extend(&plan.simultaneous_block_indices);
        }
    }
    if let Some(cones) = settled_read_cones {
        for &position in cones.iter().flat_map(|cone| cone.iter()) {
            let index = owners
                .algebraic()
                .simultaneous_block_indices
                .get(position)
                .ok_or_else(|| EvalSolveError::InvalidRow {
                    message: "initialization read cone is outside its algebraic refresh plan"
                        .into(),
                    span: None,
                })?;
            demanded.insert(*index);
        }
    }
    Ok(demanded)
}

pub(in crate::runtime::solve_runtime) fn prepare_projection_jacobians(
    structures: &solve::ContinuousStructuralArtifacts,
    owner: &DirectionalProgram,
    demanded: &BTreeSet<usize>,
) -> Result<Vec<Option<Rc<dyn CompiledSolveProjectionJacobian>>>, EvalSolveError> {
    let blocks = structures.algebraic_projection();
    if demanded.iter().any(|&slot| slot >= blocks.len()) {
        return Err(EvalSolveError::InvalidRow {
            message: "projection demand is outside its continuous structural owner".into(),
            span: None,
        });
    }
    let mut prepared = vec![None; blocks.len()];
    if !owner.is_compiled() {
        return Ok(prepared);
    }
    let (slots, applications): (Vec<usize>, Vec<&solve::ProjectionJacobianApplication>) = blocks
        .iter()
        .enumerate()
        .filter_map(|(slot, structure)| {
            if !demanded.contains(&slot) {
                return None;
            }
            // A row that also has a reverse gradient is no reason to decline:
            // the compiled runtime never takes the reverse path (see
            // `reverse_row`), so every row of the block is a forward row here.
            let application = structure.jacobian_application()?;
            owner
                .source()
                .shares_program_owner(application.canonical_source())
                .then_some((slot, application))
        })
        .unzip();
    if applications.is_empty() {
        return Ok(prepared);
    }
    // One preparation for every demanded application, so a native backend compiles
    // them into one module and finalizes it once.
    let compiled = owner
        .prepare_projection_entries(&applications)
        .map_err(|message| EvalSolveError::InvalidRow {
            message,
            span: applications
                .first()
                .and_then(|application| application.source().first_source_span()),
        })?;
    for (slot, compiled) in slots.into_iter().zip(compiled) {
        prepared[slot] = compiled;
    }
    Ok(prepared)
}

impl RefreshProjectionModel<'_> {
    pub(super) fn eval_prepared_jacobian(
        &self,
        structure: &solve::ColoredJacobianStructure,
        (rows, y_indices): (&[usize], &[usize]),
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        if !self.jacobian_v.is_solver_y_only() {
            return Ok(false);
        }
        let compiled = structure.jacobian_application().and_then(|application| {
            let compiled = self
                .runtime
                .scalar
                .compiled_algebraic_jacobians
                .get(application.block_index())?
                .as_ref()?;
            Some((application, compiled))
        });
        let Some((application, compiled)) = compiled else {
            return Ok(false);
        };
        let index = application.block_index();
        let owns_structure = self
            .runtime
            .scalar
            .continuous_structural
            .algebraic_projection()
            .get(index)
            .is_some_and(|owned| std::ptr::eq(owned, structure));
        if !owns_structure || application.rows() != rows || application.y_indices() != y_indices {
            return Err(RuntimeSolveError::solve_ir(
                "prepared Jacobian source coordinates differ",
            ));
        }
        compiled.call(y, p, t, self.runtime.model.external_tables.as_slice(), out)?;
        Ok(true)
    }
}

impl RefreshProjectionModel<'_> {
    /// Every structural entry `(row, column, value)` of the block from its
    /// colored tangent plan: one multi-lane evaluation with one lane per color,
    /// when no backend compiled the projection JVP.
    pub(super) fn eval_colored_tangent_entries(
        &self,
        structure: &solve::ColoredJacobianStructure,
        (rows, y_indices): (&[usize], &[usize]),
        (y, p, t): (&[f64], &[f64], f64),
    ) -> Result<Option<crate::runtime::projection::JacobianEntries>, RuntimeSolveError> {
        if !self.jacobian_v.is_solver_y_only() {
            return Ok(None);
        }
        // A backend-compiled JVP evaluates the colors natively; the lanes serve
        // the interpreted runtime.
        if self
            .runtime
            .scalar
            .implicit_projection_scalar_jacobian_v
            .is_compiled()
        {
            return Ok(None);
        }
        let owned = self
            .runtime
            .scalar
            .continuous_structural
            .algebraic_projection();
        let Some(index) = owned
            .iter()
            .position(|owned| std::ptr::eq(owned, structure))
        else {
            return Ok(None);
        };
        let (Some(Some(evaluator)), Some(block)) = (
            self.runtime.scalar.colored_tangents.get(index),
            self.runtime
                .model
                .problem
                .continuous
                .algebraic_projection_plan
                .blocks
                .scalar_blocks()
                .get(index),
        ) else {
            return Ok(None);
        };
        if block.rows != rows || block.y_indices != y_indices {
            return Ok(None);
        }
        let n = rows.len();
        let mut out = vec![0.0; evaluator.plan().output_len()];
        evaluator.eval(
            (y, p, t),
            self.runtime.row_eval_context(),
            y.len() + p.len(),
            &mut out,
        )?;
        let placed = evaluator
            .plan()
            .calls()
            .iter()
            .flat_map(|call| call.placements.iter().map(|placement| placement.2));
        Ok(Some(
            placed
                .map(|destination| (destination % n, destination / n, out[destination]))
                .collect(),
        ))
    }
}

fn validate_projection_primal_source(
    primal: &solve::ScalarProgramBlock,
    structures: &solve::ContinuousStructuralArtifacts,
) -> Result<(), EvalSolveError> {
    for application in structures
        .algebraic_projection()
        .iter()
        .filter_map(solve::ColoredJacobianStructure::jacobian_application)
    {
        if application
            .primal_source()
            .is_some_and(|source| !primal.shares_program_owner(source))
        {
            return Err(EvalSolveError::InvalidRow {
                message: "projection metadata belongs to a different canonical primal source"
                    .into(),
                span: primal.first_source_span(),
            });
        }
    }
    Ok(())
}
