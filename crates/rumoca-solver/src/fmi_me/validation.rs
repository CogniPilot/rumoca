//! Construction-time validation for the linked FMI ME component.
//!
//! A component must reject a continuous system it cannot evaluate from the
//! standard state/parameter surface. Keeping this proof obligation here means
//! every numerical solver sees the same admissible model set.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve as solve;

use super::MeError;

pub(super) fn validate_explicit_solve_model(model: &solve::SolveModel) -> Result<(), MeError> {
    let state_count = model.state_scalar_count();
    if model.initial_y.len() != model.solver_scalar_count() {
        return Err(evaluation(format!(
            "initial vector length {} does not match solver layout {}",
            model.initial_y.len(),
            model.solver_scalar_count()
        )));
    }
    let derivative_count = model
        .problem
        .continuous
        .derivative_rhs
        .len()
        .map_err(|error| evaluation(error.to_string()))?;
    if derivative_count != state_count {
        return Err(unsupported(format!(
            "the model declares {state_count} continuous state(s) but lowers to \
             {derivative_count} state-derivative row(s), so no reduced state-only ODE exists"
        )));
    }
    let derivative_rows =
        rumoca_eval_solve::to_scalar_program_block(&model.problem.continuous.derivative_rhs)
            .map_err(|error| evaluation(error.to_string()))?;
    let direct_dependencies = derivative_non_state_loads(model, &derivative_rows);
    if direct_dependencies.is_empty() {
        return Ok(());
    }
    require_projection_producers(model, direct_dependencies)
}

fn require_projection_producers(
    model: &solve::SolveModel,
    direct_dependencies: BTreeMap<usize, usize>,
) -> Result<(), MeError> {
    let state_count = model.state_scalar_count();
    let solver_count = model.solver_scalar_count();
    let implicit_rows =
        rumoca_eval_solve::to_scalar_program_block(&model.problem.continuous.implicit_rhs)
            .map_err(|error| evaluation(error.to_string()))?;
    let producer_rows = projection_producer_rows(model, implicit_rows.output_count())?;
    let mut visited = BTreeSet::new();
    let mut pending = direct_dependencies.into_iter().collect::<Vec<_>>();
    while let Some((index, state_index)) = pending.pop() {
        if index < state_count || !visited.insert(index) {
            continue;
        }
        let Some(output_index) = producer_rows.get(&index).copied() else {
            return Err(unsupported(format!(
                "der({}) reads solver coordinate '{}' (y[{index}]), which no algebraic \
                 projection block produces; the general/implicit DAE fallback was retired \
                 (SPEC 0038)",
                coordinate_name(model, state_index),
                coordinate_name(model, index),
            )));
        };
        let row = implicit_rows
            .program_index_for_output(output_index)
            .and_then(|program_index| implicit_rows.program(program_index))
            .ok_or_else(|| {
                unsupported(format!(
                    "solver coordinate '{}' (y[{index}]) is projected from implicit residual \
                     output {output_index}, which carries no evaluable scalar program",
                    coordinate_name(model, index),
                ))
            })?;
        pending.extend(
            non_state_y_loads(row, state_count, solver_count)
                .into_iter()
                .map(|dependency| (dependency, state_index)),
        );
    }
    Ok(())
}

fn derivative_non_state_loads(
    model: &solve::SolveModel,
    derivative_rows: &solve::ScalarProgramBlock,
) -> BTreeMap<usize, usize> {
    let state_count = model.state_scalar_count();
    let solver_count = model.solver_scalar_count();
    let mut dependencies = BTreeMap::new();
    for (state_index, row) in derivative_rows
        .programs()
        .iter()
        .take(state_count)
        .enumerate()
    {
        for dependency in non_state_y_loads(row, state_count, solver_count) {
            dependencies.entry(dependency).or_insert(state_index);
        }
    }
    dependencies
}

fn projection_producer_rows(
    model: &solve::SolveModel,
    implicit_output_count: usize,
) -> Result<BTreeMap<usize, usize>, MeError> {
    let mut producer_rows = BTreeMap::new();
    for block in model
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
    {
        for (row_index, target_index) in block
            .rows
            .iter()
            .copied()
            .zip(block.y_indices.iter().copied())
        {
            if row_index >= implicit_output_count {
                return Err(unsupported(format!(
                    "the algebraic projection plan references implicit residual row \
                     {row_index}, but the implicit residual emits only \
                     {implicit_output_count} output(s)"
                )));
            }
            if let Some(previous_row) = producer_rows.insert(target_index, row_index)
                && previous_row != row_index
            {
                return Err(unsupported(format!(
                    "solver coordinate '{}' (y[{target_index}]) is claimed by two algebraic \
                     projection rows ({previous_row} and {row_index})",
                    coordinate_name(model, target_index),
                )));
            }
        }
    }
    Ok(producer_rows)
}

fn non_state_y_loads(
    row: &[solve::LinearOp],
    state_count: usize,
    solver_count: usize,
) -> BTreeSet<usize> {
    row.iter()
        .filter_map(solve::LinearOp::storage_run)
        .filter(|run| run.input == solve::TensorInputKind::Y)
        .flat_map(|run| run.first..run.first.saturating_add(run.count))
        .filter(|index| (state_count..solver_count).contains(index))
        .collect()
}

fn coordinate_name(model: &solve::SolveModel, index: usize) -> String {
    model
        .problem
        .solver_name(index)
        .unwrap_or_else(|| format!("y[{index}]"))
}

fn unsupported(reason: String) -> MeError {
    MeError::UnsupportedModel { reason }
}

fn evaluation(message: String) -> MeError {
    MeError::Evaluation { message }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn block(rows: Vec<Vec<solve::LinearOp>>) -> solve::ComputeBlock {
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("unprojectable_derivative.mo"),
            1,
            2,
        );
        let block = solve::ScalarProgramBlock::with_source_span(
            rows,
            span.require_provenance("FMI ME validation fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable");
        solve::ComputeBlock::from_scalar_program_block(block)
    }

    /// x' = y[n], with y[0] = x and one projection row per y[i] = y[i-1].
    fn derivative_chain(len: usize) -> solve::SolveModel {
        use solve::LinearOp::{Binary, LoadY, StoreOutput};
        let mut model = solve::SolveModel::default();
        model.problem.solve_layout.state_scalar_count = 1;
        model.problem.solve_layout.algebraic_scalar_count = len;
        let names = std::iter::once("x".to_owned())
            .chain((1..=len).map(|i| format!("a{i}")))
            .collect();
        model.problem.layout =
            crate::fixture_layout::named_y_layout(model.problem.layout.clone(), names);
        model.initial_y = vec![0.0; len + 1].into();
        let continuous = &mut model.problem.continuous;
        continuous.derivative_rhs = block(vec![vec![
            LoadY { dst: 0, index: len },
            StoreOutput { src: 0 },
        ]]);
        if len != 0 {
            continuous.implicit_rhs = block(
                (0..len)
                    .map(|row| {
                        vec![
                            LoadY {
                                dst: 0,
                                index: row + 1,
                            },
                            LoadY { dst: 1, index: row },
                            Binary {
                                dst: 2,
                                op: solve::BinaryOp::Sub,
                                lhs: 0,
                                rhs: 1,
                            },
                            StoreOutput { src: 2 },
                        ]
                    })
                    .collect(),
            );
        }
        continuous.algebraic_projection_plan.blocks = (0..len)
            .map(|row| solve::AlgebraicProjectionBlock {
                rows: vec![row],
                y_indices: vec![row + 1],
                ..Default::default()
            })
            .collect::<Vec<_>>()
            .into();
        model
    }

    #[test]
    fn linked_component_accepts_state_only_and_complete_projection_chains() {
        for len in [0, 1, 3, 2048] {
            validate_explicit_solve_model(&derivative_chain(len)).unwrap();
        }
    }

    #[test]
    fn linked_component_rejects_an_unprojectable_derivative_dependency_by_name() {
        for len in [1, 3] {
            let mut model = derivative_chain(len);
            let plan = &mut model.problem.continuous.algebraic_projection_plan;
            plan.blocks = plan.blocks.scalar_blocks()[1..].to_vec().into();
            let error = validate_explicit_solve_model(&model)
                .expect_err("an unproduced derivative dependency must be rejected");
            let MeError::UnsupportedModel { reason } = error else {
                panic!("the missing projection owner must be an unsupported-model error");
            };
            assert!(
                reason.contains("der(x)") && reason.contains("'a1'") && reason.contains("y[1]"),
                "the rejection must name the derivative and missing coordinate: {reason}"
            );
            assert!(
                reason.contains("retired"),
                "the rejection must state that no implicit fallback remains: {reason}"
            );
        }
    }

    /// x0' = a1 and x1' = a2, read by one load of both coordinates.
    #[test]
    fn a_coordinate_read_by_a_packed_load_needs_a_producer_too() {
        use solve::LinearOp::{LoadY, StoreOutput, StoreOutputRange, TensorLoad};
        let mut model = solve::SolveModel::default();
        model.problem.solve_layout.state_scalar_count = 2;
        model.problem.solve_layout.algebraic_scalar_count = 2;
        let names = ["x0", "x1", "a1", "a2"].map(str::to_owned).into();
        model.problem.layout =
            crate::fixture_layout::named_y_layout(model.problem.layout.clone(), names);
        model.initial_y = vec![0.0; 4].into();
        let continuous = &mut model.problem.continuous;
        continuous.derivative_rhs = block(vec![vec![
            TensorLoad {
                dst_start: 0,
                input: solve::TensorInputKind::Y,
                input_start: 2,
                count: 2,
                seed_start: None,
                lanes: 1,
            },
            StoreOutputRange {
                start: 0,
                count: 2,
                stride: 1,
            },
        ]]);
        let zero = |index| vec![LoadY { dst: 0, index }, StoreOutput { src: 0 }];
        continuous.implicit_rhs = block(vec![zero(2), zero(3)]);
        let blocks = [0, 1].map(|row| solve::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![row + 2],
            ..Default::default()
        });
        continuous.algebraic_projection_plan.blocks = blocks.to_vec().into();
        validate_explicit_solve_model(&model).unwrap();

        let plan = &mut model.problem.continuous.algebraic_projection_plan;
        plan.blocks = blocks[..1].to_vec().into();
        let error = validate_explicit_solve_model(&model)
            .expect_err("a coordinate without a producer must be rejected");
        assert!(
            matches!(&error, MeError::UnsupportedModel { reason } if reason.contains("'a2' (y[3])")),
            "the rejection must name the missing coordinate: {error:?}"
        );
    }
}
