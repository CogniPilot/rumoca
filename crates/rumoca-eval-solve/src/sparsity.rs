//! Derive the sparsity pattern of a compute block's Jacobian.
//!
//! Propagating index sets forward through the operation list to obtain, for
//! each output, the inputs it can depend on is the standard sparsity-pattern
//! derivation of A. Griewank and A. Walther, "Evaluating Derivatives:
//! Principles and Techniques of Algorithmic Differentiation", 2nd ed., SIAM
//! 2008, doi:10.1137/1.9780898717761, chapter 7. The pattern this produces is
//! structural, therefore conservative: an entry can be structurally present and
//! numerically zero, never the reverse, which is exactly the guarantee the
//! column coloring in `rumoca_ir_solve::StructuralPattern::with_column_coloring`
//! needs. The bit-vector propagation form is C. H. Bischof, A. Carle, P.
//! Khademi and A. Mauer, "ADIFOR 2.0: automatic differentiation of Fortran 77
//! programs", IEEE Computational Science and Engineering 3(3):18-32, 1996,
//! doi:10.1109/99.537089.

mod execution_order;
#[cfg(test)]
mod kinematic_tests;
mod reverse_invalidations;

use rumoca_core::Span;
use rumoca_ir_solve::{
    ComputeBlock, ComputeNode, LinearOp, ScalarProgramBlock, StructuralPattern,
    StructuralPatternError,
};

use crate::{EvalSolveError, to_scalar_program_block};
pub use execution_order::order_algebraic_projection_by_execution_reads;
use reverse_invalidations::derive_algebraic_reverse_invalidations_with_execution;

/// Lift a pattern-authority failure into this crate's error taxonomy without
/// losing the owner span the authority reported it against.
pub(crate) fn from_pattern_error(
    error: StructuralPatternError,
    owner_span: Option<Span>,
) -> EvalSolveError {
    match error {
        StructuralPatternError::UninitializedRegister { register, span } => {
            EvalSolveError::UninitializedRegister {
                register,
                span: span.or(owner_span),
            }
        }
        StructuralPatternError::DependencyContract { message, span } => {
            EvalSolveError::ShapeContract {
                message,
                span: span.or(owner_span),
            }
        }
        other => sparsity_error(other.to_string(), owner_span),
    }
}

/// Derive structural Jacobian dependencies from a JVP compute block.
pub fn derive_jacobian_pattern_from_jvp(
    block: &ComputeBlock,
    rows: usize,
    columns: usize,
    owner_span: Span,
) -> Result<StructuralPattern, EvalSolveError> {
    if let [node] = block.nodes.as_slice()
        && let ComputeNode::Map {
            domain,
            output_map,
            base_ops,
            load_strides,
            ..
        }
        | ComputeNode::AffineStencil {
            domain,
            output_map,
            base_ops,
            load_strides,
            ..
        } = node
    {
        return StructuralPattern::derive_from_affine_jvp(
            domain,
            output_map,
            base_ops,
            load_strides,
            rows,
            columns,
            owner_span,
        )
        .map_err(|error| from_pattern_error(error, Some(owner_span)));
    }
    if block.nodes.iter().any(|node| {
        matches!(
            node,
            ComputeNode::Map { .. } | ComputeNode::AffineStencil { .. }
        )
    }) {
        // A mixed compact block stacks its nodes' row relations, each affine
        // node kept compact over its own domain (SPEC_0039 `Stacked`).
        return StructuralPattern::derive_from_compute_jvp(block, rows, columns, owner_span)
            .map_err(|error| from_pattern_error(error, Some(owner_span)));
    }
    let scalar = to_scalar_program_block(block)?;
    derive_jacobian_pattern_from_scalar_jvp(&scalar, rows, columns, owner_span)
}

/// Derive structural Jacobian dependencies from a checked scalar JVP block.
///
/// SPEC_0039 / SOLVE-C17: the checked block is the semantic owner, and the
/// pattern authority in `rumoca-ir-solve` performs the exhaustive derivation
/// itself. This crate supplies the owner and the extents, never a dependency
/// row.
pub fn derive_jacobian_pattern_from_scalar_jvp(
    block: &ScalarProgramBlock,
    rows: usize,
    columns: usize,
    owner_span: Span,
) -> Result<StructuralPattern, EvalSolveError> {
    StructuralPattern::derive_from_scalar_jvp(block, rows, columns, owner_span)
        .map_err(|error| from_pattern_error(error, Some(owner_span)))
}

/// Dependencies of the sole output of a scalar row.
pub fn row_seed_dependencies(program: &[LinearOp]) -> Result<Vec<usize>, EvalSolveError> {
    StructuralPattern::derive_row_seed_dependencies(program)
        .map_err(|error| from_pattern_error(error, None))
}

/// Issue the checked pattern owner's canonical coloring for colored construction.
pub fn derive_column_coloring(
    pattern: &StructuralPattern,
) -> rumoca_ir_solve::ColoredStructuralPattern {
    pattern.clone().with_column_coloring()
}

/// Reconstruct all derived structural artifacts from canonical Solve programs.
///
/// This is the sole decode/runtime reconstruction path; canonical wire data
/// does not carry the derived patterns themselves.
pub fn derive_solve_structural_artifacts(
    problem: &rumoca_ir_solve::SolveProblem,
    artifacts: &rumoca_ir_solve::SolveArtifacts,
) -> Result<
    (
        rumoca_ir_solve::ContinuousStructuralArtifacts,
        rumoca_ir_solve::InitializationStructuralArtifacts,
    ),
    EvalSolveError,
> {
    let assignment =
        rumoca_ir_solve::ContinuousStructuralArtifacts::checked_assignment_for_problem(problem)
            .map_err(|reason| sparsity_error(reason, None))?;
    derive_structural_artifacts(problem, artifacts, assignment)
}

/// Derive from the actual finalized source table before model artifacts exist.
pub fn derive_solve_structural_artifacts_with_calls(
    problem: &rumoca_ir_solve::SolveProblem,
    calls: &rumoca_ir_solve::SolvePureCallTable,
    artifacts: &rumoca_ir_solve::SolveArtifacts,
) -> Result<
    (
        rumoca_ir_solve::ContinuousStructuralArtifacts,
        rumoca_ir_solve::InitializationStructuralArtifacts,
    ),
    EvalSolveError,
> {
    let assignment = rumoca_ir_solve::ContinuousStructuralArtifacts::checked_assignment_with_calls(
        problem, calls,
    )
    .map_err(|reason| sparsity_error(reason, None))?;
    derive_structural_artifacts(problem, artifacts, assignment)
}

fn derive_structural_artifacts(
    problem: &rumoca_ir_solve::SolveProblem,
    artifacts: &rumoca_ir_solve::SolveArtifacts,
    assignment: Option<rumoca_ir_solve::ContinuousStructuralArtifacts>,
) -> Result<
    (
        rumoca_ir_solve::ContinuousStructuralArtifacts,
        rumoca_ir_solve::InitializationStructuralArtifacts,
    ),
    EvalSolveError,
> {
    let solver_columns = problem.solve_layout.solver_scalar_count();
    let full_columns = problem
        .layout
        .y_scalars()
        .checked_add(problem.layout.p_scalars())
        .ok_or_else(|| {
            sparsity_error(
                "continuous full Jacobian column count overflows host index range",
                None,
            )
        })?;
    let continuous = if let Some(assignment) = assignment {
        assignment
    } else {
        let implicit = derive_optional_compute_pattern(
            &artifacts.continuous.implicit_jacobian_v,
            problem.continuous.implicit_rhs.len()?,
            solver_columns,
        )?;
        let manifold = derive_optional_compute_pattern(
            &artifacts.continuous.manifold_jacobian_v,
            problem.continuous.manifold_residual.len()?,
            solver_columns,
        )?;
        let algebraic_projection = derive_y_projection_patterns(
            implicit.as_ref(),
            &problem.continuous.algebraic_projection_plan,
        )?;
        let algebraic_invalidates_earlier = derive_algebraic_reverse_invalidations_with_execution(
            implicit.as_ref(),
            &problem.continuous.algebraic_projection_plan,
            Some(&to_scalar_program_block(&problem.continuous.implicit_rhs)?),
        )?;
        let manifold_projection = derive_y_projection_patterns(
            manifold.as_ref(),
            &problem.continuous.manifold_projection_plan,
        )?;
        rumoca_ir_solve::ContinuousStructuralArtifacts::derived(
            implicit,
            algebraic_projection,
            algebraic_invalidates_earlier,
            manifold,
            manifold_projection,
            derive_derivative_pattern(
                &artifacts.continuous,
                problem.continuous.derivative_rhs.len()?,
                full_columns,
            )?,
        )
        .with_algebraic_output_evaluations(
            &problem.continuous.algebraic_projection_plan,
            &to_scalar_program_block(&problem.continuous.implicit_rhs)?,
            &to_scalar_program_block(&artifacts.continuous.implicit_jacobian_v)?,
            &artifacts.continuous.implicit_jacobian_v_scalar,
        )
        .with_manifold_output_evaluations(
            &problem.continuous.manifold_projection_plan,
            &to_scalar_program_block(&artifacts.continuous.manifold_jacobian_v)?,
        )
        .with_state_jacobian(
            &problem.continuous.algebraic_projection_plan,
            problem.solve_layout.state_scalar_count,
            solver_columns,
        )
        .map_err(|error| from_pattern_error(error, None))?
    }
    .with_kinematic_states(derive_kinematic_states(
        &problem.continuous,
        problem.solve_layout.state_scalar_count,
        solver_columns,
    ));
    let initialization_columns = solver_columns
        .checked_add(problem.layout.p_scalars())
        .ok_or_else(|| {
            sparsity_error(
                "initialization Jacobian column count overflows host index range",
                None,
            )
        })?;
    let initialization_residual = derive_optional_compute_pattern(
        &artifacts.initialization.residual_jacobian_v,
        problem.initialization.residual().len()?,
        initialization_columns,
    )?;
    let initialization_projection = derive_initial_projection_patterns(
        initialization_residual.as_ref(),
        problem.initialization.projection_plan(),
        solver_columns,
    )?;
    let initialization = rumoca_ir_solve::InitializationStructuralArtifacts::derived(
        initialization_residual,
        initialization_projection,
    );
    Ok((continuous, initialization))
}

/// Issue the Solve IR kinematic state partition over the scalar rows the
/// runtime executes: each tensor compute node enters as its per-cell rows, so
/// a cell is judged by what that cell reads. A block that does not scalarize
/// issues no partition.
#[must_use]
pub fn derive_kinematic_states(
    continuous: &rumoca_ir_solve::ContinuousSolveSystem,
    state_count: usize,
    solver_count: usize,
) -> rumoca_ir_solve::KinematicStates {
    let (Ok(derivative), Ok(implicit)) = (
        to_scalar_program_block(&continuous.derivative_rhs),
        to_scalar_program_block(&continuous.implicit_rhs),
    ) else {
        return rumoca_ir_solve::KinematicStates::default();
    };
    rumoca_ir_solve::KinematicStates::derive(
        &derivative,
        &implicit,
        &continuous.algebraic_projection_plan,
        state_count,
        solver_count,
    )
}

fn derive_y_projection_patterns(
    source: Option<&StructuralPattern>,
    plan: &rumoca_ir_solve::AlgebraicProjectionPlan,
) -> Result<Vec<StructuralPattern>, EvalSolveError> {
    if source.is_none() && !plan.blocks.is_empty() {
        return Err(sparsity_error(
            "projection plan has blocks but its Jacobian structure is unavailable",
            None,
        ));
    }
    derive_projection_patterns(
        source,
        plan.blocks
            .scalar_blocks()
            .iter()
            .map(|block| (block.rows.as_slice(), block.y_indices.clone())),
    )
}

fn derive_initial_projection_patterns(
    source: Option<&StructuralPattern>,
    plan: &rumoca_ir_solve::InitializationProjectionPlan,
    solver_columns: usize,
) -> Result<Vec<StructuralPattern>, EvalSolveError> {
    if source.is_none() && !plan.blocks.is_empty() {
        return Err(sparsity_error(
            "initial projection plan has blocks but its Jacobian structure is unavailable",
            None,
        ));
    }
    let Some(source) = source else {
        return Ok(Vec::new());
    };
    plan.blocks
        .iter()
        .map(|block| {
            let columns = initial_projection_columns(&block.unknowns, solver_columns, source)?;
            derive_projection_pattern(source, &block.rows, &columns)
        })
        .collect()
}

fn initial_projection_columns(
    unknowns: &[rumoca_ir_solve::ScalarSlot],
    solver_columns: usize,
    source: &StructuralPattern,
) -> Result<Vec<usize>, EvalSolveError> {
    let span = source.provenance().span();
    unknowns
        .iter()
        .map(|slot| match *slot {
            rumoca_ir_solve::ScalarSlot::Y { index, .. } => Ok(index),
            rumoca_ir_solve::ScalarSlot::P { index, .. } => solver_columns
                .checked_add(index)
                .ok_or_else(|| sparsity_error("initial projection column overflows", Some(span))),
            _ => Err(sparsity_error(
                format!("initial projection unknown {slot:?} is neither Y nor P storage"),
                Some(span),
            )),
        })
        .collect()
}

fn derive_projection_patterns<'a>(
    source: Option<&StructuralPattern>,
    blocks: impl Iterator<Item = (&'a [usize], Vec<usize>)>,
) -> Result<Vec<StructuralPattern>, EvalSolveError> {
    let Some(source) = source else {
        return Ok(Vec::new());
    };
    blocks
        .map(|(rows, columns)| derive_projection_pattern(source, rows, &columns))
        .collect()
}

/// SPEC_0039 / SOLVE-C17: the sub-block relation is read out of the certified
/// source pattern by the pattern authority. This crate selects the rows and
/// columns the projection covers; it cannot state what they depend on.
fn derive_projection_pattern(
    source: &StructuralPattern,
    rows: &[usize],
    columns: &[usize],
) -> Result<StructuralPattern, EvalSolveError> {
    let span = source.provenance().span();
    source
        .project(rows, columns)
        .map_err(|error| from_pattern_error(error, Some(span)))
}

fn derive_derivative_pattern(
    artifacts: &rumoca_ir_solve::ContinuousSolveArtifacts,
    rows: usize,
    columns: usize,
) -> Result<Option<StructuralPattern>, EvalSolveError> {
    match &artifacts.compact_full_jacobian_v {
        Some(block) => derive_optional_compute_pattern(block, rows, columns),
        None => derive_optional_scalar_pattern(&artifacts.full_jacobian_v, rows, columns),
    }
}

fn derive_optional_compute_pattern(
    block: &ComputeBlock,
    rows: usize,
    columns: usize,
) -> Result<Option<StructuralPattern>, EvalSolveError> {
    if rows == 0 {
        return Ok(None);
    }
    let span = compute_block_span(block).ok_or_else(|| {
        sparsity_error(
            "non-empty Jacobian program has no source-backed semantic owner",
            None,
        )
    })?;
    derive_jacobian_pattern_from_jvp(block, rows, columns, span).map(Some)
}

fn derive_optional_scalar_pattern(
    block: &ScalarProgramBlock,
    rows: usize,
    columns: usize,
) -> Result<Option<StructuralPattern>, EvalSolveError> {
    if rows == 0 {
        return Ok(None);
    }
    let span = block.first_source_span().ok_or_else(|| {
        sparsity_error(
            "non-empty scalar Jacobian program has no source-backed semantic owner",
            None,
        )
    })?;
    derive_jacobian_pattern_from_scalar_jvp(block, rows, columns, span).map(Some)
}

fn compute_block_span(block: &ComputeBlock) -> Option<Span> {
    block.nodes.iter().find_map(|node| match node {
        rumoca_ir_solve::ComputeNode::ScalarPrograms(programs) => programs.first_source_span(),
        rumoca_ir_solve::ComputeNode::MatMul { span, .. }
        | rumoca_ir_solve::ComputeNode::LinSolve { span, .. }
        | rumoca_ir_solve::ComputeNode::Map { span, .. }
        | rumoca_ir_solve::ComputeNode::AffineStencil { span, .. } => {
            (!span.is_dummy()).then_some(*span)
        }
    })
}

fn sparsity_error(message: impl Into<String>, span: Option<Span>) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: message.into(),
        span,
    }
}

#[cfg(test)]
mod tests {
    use rumoca_core::{StructuredIndexBinder, StructuredIndexDomain};
    use rumoca_ir_solve::{
        AffineStencilIndexStrideTerm, AffineStencilLoadStride, BinaryOp, ComputeBlock, ComputeNode,
        ScalarProgramBlock, StructuralPatternView, TensorNodeMetadata, TensorOutputMap,
    };

    use super::*;

    fn span() -> Span {
        Span::from_offsets(
            rumoca_core::SourceId::from_source_name("jvp_sparsity.mo"),
            1,
            2,
        )
    }

    #[test]
    fn row_seed_dependencies_track_arithmetic_flow() {
        let row = vec![
            LinearOp::LoadSeed { dst: 0, index: 2 },
            LinearOp::Const { dst: 1, value: 4.0 },
            LinearOp::Binary {
                dst: 2,
                op: BinaryOp::Mul,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ];
        assert_eq!(row_seed_dependencies(&row).unwrap(), vec![2]);
    }

    #[test]
    fn register_holes_are_not_silently_independent() {
        let row = vec![
            LinearOp::Const { dst: 7, value: 1.0 },
            LinearOp::Move { dst: 8, src: 0 },
            LinearOp::StoreOutput { src: 8 },
        ];
        assert!(matches!(
            row_seed_dependencies(&row),
            Err(EvalSolveError::UninitializedRegister { register: 0, .. })
        ));
    }

    #[test]
    fn derivation_handles_multiple_outputs_and_colors_them() {
        let block = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadSeed { dst: 0, index: 1 },
                LinearOp::StoreOutput { src: 0 },
                LinearOp::Const { dst: 1, value: 0.0 },
                LinearOp::StoreOutput { src: 1 },
            ]],
            span()
                .require_provenance("sparsity fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("sparsity fixture is computable");
        let pattern = derive_jacobian_pattern_from_jvp(
            &ComputeBlock::from_scalar_program_block(block),
            2,
            3,
            span(),
        )
        .unwrap();
        assert!(matches!(pattern.view(), StructuralPatternView::Csr { .. }));
        assert!(pattern.contains(0, 1));
        assert!(!pattern.contains(1, 1));
        let coloring = derive_column_coloring(&pattern);
        assert_eq!(coloring.coloring().column_count(), 3);
        assert_eq!(coloring.coloring().groups().len(), 1);
    }

    #[test]
    fn out_of_range_seed_is_an_error_not_a_dropped_dependency() {
        let block = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadSeed { dst: 0, index: 3 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            span()
                .require_provenance("sparsity fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("sparsity fixture is computable");
        let error = derive_jacobian_pattern_from_scalar_jvp(&block, 1, 3, span()).unwrap_err();
        assert!(error.to_string().contains("outside 0..3"));
    }

    #[test]
    fn checked_sparse_output_holes_are_structurally_empty() {
        let block = ScalarProgramBlock::with_output_indices(
            vec![vec![
                LinearOp::LoadSeed { dst: 0, index: 1 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            vec![span()],
            vec![2],
        )
        .unwrap();
        let pattern = derive_jacobian_pattern_from_scalar_jvp(&block, 3, 2, span()).unwrap();
        assert!(!pattern.contains(0, 1));
        assert!(!pattern.contains(1, 1));
        assert!(pattern.contains(2, 1));
    }

    #[test]
    fn row_extent_cannot_claim_trailing_unproduced_rows() {
        let block = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadSeed { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            span()
                .require_provenance("sparsity fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("sparsity fixture is computable");
        let error = derive_jacobian_pattern_from_scalar_jvp(&block, 2, 1, span()).unwrap_err();
        assert!(error.to_string().contains("row extent 2"));
    }

    #[test]
    fn affine_jvp_sparsity_stays_compact_and_exact() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 100_000,
                step: 1,
            }],
        };
        let block = ComputeBlock {
            nodes: vec![ComputeNode::AffineStencil {
                output_map: TensorOutputMap::dense_contiguous(0, &domain).unwrap(),
                domain,
                base_ops: vec![
                    LinearOp::LoadSeed { dst: 0, index: 1 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                load_strides: vec![AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: 1,
                    }],
                }],
                const_strides: Vec::new(),
                metadata: TensorNodeMetadata::default(),
                span: span(),
            }],
        };
        let pattern = derive_jacobian_pattern_from_jvp(&block, 100_000, 100_001, span()).unwrap();
        assert!(matches!(
            pattern.view(),
            StructuralPatternView::Affine {
                domain_rank: 1,
                access_count: 1
            }
        ));
        assert!(pattern.contains(0, 1));
        assert!(pattern.contains(99_999, 100_000));
        assert!(!pattern.contains(99_999, 99_999));
        assert_eq!(pattern.nonzero_upper_bound(), Some(100_000));
    }

    /// One scalar row summing the seeds `seeds` (at least one).
    fn seed_sum(seeds: &[usize]) -> Vec<LinearOp> {
        let mut program = vec![LinearOp::LoadSeed {
            dst: 0,
            index: seeds[0],
        }];
        let mut sum = 0;
        for &seed in &seeds[1..] {
            let load = sum + 1;
            program.push(LinearOp::LoadSeed {
                dst: load,
                index: seed,
            });
            program.push(LinearOp::Binary {
                dst: load + 1,
                op: BinaryOp::Add,
                lhs: sum,
                rhs: load,
            });
            sum = load + 1;
        }
        program.push(LinearOp::StoreOutput { src: sum });
        program
    }

    fn scalar_node(rows: &[&[usize]]) -> ComputeNode {
        let programs = rows.iter().map(|seeds| seed_sum(seeds)).collect();
        ComputeNode::ScalarPrograms(
            ScalarProgramBlock::with_source_span(
                programs,
                span()
                    .require_provenance("sparsity fixture")
                    .expect("fixture span is source-backed"),
            )
            .expect("sparsity fixture is computable"),
        )
    }

    fn affine_node(start: usize, upper: i64, seed: usize) -> ComputeNode {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper,
                step: 1,
            }],
        };
        ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(start, &domain).unwrap(),
            domain,
            base_ops: vec![
                LinearOp::LoadSeed {
                    dst: 0,
                    index: seed,
                },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: vec![AffineStencilLoadStride {
                op_position: 0,
                terms: vec![AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: 1,
                }],
            }],
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span: span(),
        }
    }

    /// A block whose scalar rows and affine family rows share one owner stacks
    /// the nodes' exact relations instead of claiming every row reads every
    /// column, and agrees entry for entry with its scalar view.
    #[test]
    fn mixed_compact_jvp_stacks_exact_node_relations() {
        let block = ComputeBlock {
            nodes: vec![
                scalar_node(&[&[0], &[0, 7]]),
                affine_node(2, 4, 1),
                scalar_node(&[&[6]]),
            ],
        };
        let (rows, columns) = (7, 8);
        let pattern = derive_jacobian_pattern_from_jvp(&block, rows, columns, span()).unwrap();
        assert!(matches!(
            pattern.view(),
            StructuralPatternView::Stacked { segments: 3 }
        ));
        let scalar = derive_jacobian_pattern_from_scalar_jvp(
            &to_scalar_program_block(&block).unwrap(),
            rows,
            columns,
            span(),
        )
        .unwrap();
        for row in 0..rows as u32 {
            for column in 0..columns as u32 {
                assert_eq!(
                    pattern.contains(row, column),
                    scalar.contains(row, column),
                    "({row}, {column})"
                );
            }
        }
        assert_eq!(pattern.nonzero_coordinates(), scalar.nonzero_coordinates());
        assert_eq!(pattern.column_rows(), scalar.column_rows());
        assert_eq!(
            pattern.clone().with_column_coloring().coloring(),
            scalar.clone().with_column_coloring().coloring()
        );
        let replayed: StructuralPattern =
            serde_json::from_str(&serde_json::to_string(&pattern).unwrap()).unwrap();
        assert_eq!(replayed, pattern);
    }

    /// The affine segment of a stacked relation keeps its compact domain: a
    /// family of 100000 rows beside one scalar row is never expanded.
    #[test]
    fn stacked_affine_segment_stays_compact() {
        let block = ComputeBlock {
            nodes: vec![scalar_node(&[&[0]]), affine_node(1, 100_000, 1)],
        };
        let pattern = derive_jacobian_pattern_from_jvp(&block, 100_001, 100_001, span()).unwrap();
        assert!(matches!(
            pattern.view(),
            StructuralPatternView::Stacked { segments: 2 }
        ));
        assert!(pattern.contains(0, 0));
        assert!(pattern.contains(100_000, 100_000));
        assert!(!pattern.contains(100_000, 0));
        assert_eq!(pattern.nonzero_upper_bound(), Some(100_001));
    }

    /// A decoded stacked relation whose segments claim one row twice is refused.
    #[test]
    fn stacked_replay_refuses_a_row_owned_twice() {
        let block = ComputeBlock {
            nodes: vec![scalar_node(&[&[0]]), affine_node(1, 3, 1)],
        };
        let pattern = derive_jacobian_pattern_from_jvp(&block, 4, 4, span()).unwrap();
        let mut wire = serde_json::to_value(&pattern).unwrap();
        let segments = wire["representation"]["stacked"]["segments"]
            .as_array_mut()
            .expect("stacked segments");
        let first = segments[0].clone();
        segments.push(first);
        let error = serde_json::from_value::<StructuralPattern>(wire).unwrap_err();
        assert!(error.to_string().contains("owned twice"), "{error}");
    }
}
