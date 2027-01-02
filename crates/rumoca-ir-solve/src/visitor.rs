//! Read-only traversal helpers for Solve IR.
//!
//! These visitors centralize Solve-IR traversal without encoding evaluation,
//! validation, or backend policy in the data crate.

mod typed;
pub(crate) use typed::nested_typed_programs;
pub use typed::{walk_pure_call_table, walk_typed_program};

use crate::{
    ComputeBlock, ComputeNode, ContinuousSolveArtifacts, ContinuousSolveSystem,
    DiscreteSolveArtifacts, DiscreteSolveSystem, EventTransactionProgram,
    InitializationSolveArtifacts, InitializationSolveSystem, LinearOp, ScalarProgramBlock,
    SolveArtifacts, SolveClockPartition, SolveEventPartition, SolveModel, SolveProblem,
    SolvePureCallTable, SolveSpannedOperation, TypedProgram,
};
use rumoca_core::Span;

/// Identifies the op slice currently being visited.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LinearOpSliceKind {
    /// One scalar register program in a `ScalarProgramBlock`.
    ScalarProgram {
        program_index: usize,
        span: Option<Span>,
    },
    /// One compact correlated guarded-assignment program.
    GuardedAssignmentProgram { program_index: usize, span: Span },
    /// The left operand setup stream for `ComputeNode::MatMul`.
    MatMulLhs { node_index: usize, span: Span },
    /// The right operand setup stream for `ComputeNode::MatMul`.
    MatMulRhs { node_index: usize, span: Span },
    /// The matrix/rhs setup stream for `ComputeNode::LinSolve`.
    LinSolveSetup { node_index: usize, span: Span },
    /// The base row for `ComputeNode::Map`.
    MapBase { node_index: usize, span: Span },
    /// The base row for `ComputeNode::AffineStencil`.
    AffineStencilBase { node_index: usize, span: Span },
}

/// Read-only Solve-IR visitor.
///
/// Implementors override the hooks they care about and call the default walker
/// when traversal should continue through children. The associated error type
/// lets phase and backend crates return their native structured errors.
///
/// Every hook is per-node: there is no generic enter/exit pair over an
/// enumerated scope. A visitor that needs to know it is inside a compute block
/// overrides `visit_compute_block` and calls `walk_compute_block` itself, which
/// is the same information without the walk paying to build a scope value at
/// every node whether or not anyone reads it.
pub trait SolveVisitor {
    type Error;

    fn visit_solve_model(&mut self, model: &SolveModel) -> Result<(), Self::Error> {
        walk_solve_model(self, model)
    }

    fn visit_solve_problem(&mut self, problem: &SolveProblem) -> Result<(), Self::Error> {
        walk_solve_problem(self, problem)
    }

    fn visit_solve_artifacts(&mut self, artifacts: &SolveArtifacts) -> Result<(), Self::Error> {
        walk_solve_artifacts(self, artifacts)
    }

    fn visit_continuous_system(
        &mut self,
        system: &ContinuousSolveSystem,
    ) -> Result<(), Self::Error> {
        walk_continuous_system(self, system)
    }

    fn visit_initialization_system(
        &mut self,
        system: &InitializationSolveSystem,
    ) -> Result<(), Self::Error> {
        walk_initialization_system(self, system)
    }

    fn visit_discrete_system(&mut self, system: &DiscreteSolveSystem) -> Result<(), Self::Error> {
        walk_discrete_system(self, system)
    }

    /// An event-transaction program is a leaf of this traversal: its ops are
    /// reached through the transaction's own accessors, not through the walk.
    fn visit_event_transaction_program(
        &mut self,
        _index: usize,
        _program: &EventTransactionProgram,
    ) -> Result<(), Self::Error> {
        Ok(())
    }

    fn visit_event_partition(
        &mut self,
        partition: &SolveEventPartition,
    ) -> Result<(), Self::Error> {
        walk_event_partition(self, partition)
    }

    fn visit_clock_partition(
        &mut self,
        partition: &SolveClockPartition,
    ) -> Result<(), Self::Error> {
        walk_clock_partition(self, partition)
    }

    fn visit_continuous_artifacts(
        &mut self,
        artifacts: &ContinuousSolveArtifacts,
    ) -> Result<(), Self::Error> {
        walk_continuous_artifacts(self, artifacts)
    }

    fn visit_initialization_artifacts(
        &mut self,
        artifacts: &InitializationSolveArtifacts,
    ) -> Result<(), Self::Error> {
        walk_initialization_artifacts(self, artifacts)
    }

    fn visit_compute_block(&mut self, block: &ComputeBlock) -> Result<(), Self::Error> {
        walk_compute_block(self, block)
    }

    fn visit_compute_node(
        &mut self,
        node_index: usize,
        node: &ComputeNode,
    ) -> Result<(), Self::Error> {
        walk_compute_node(self, node_index, node)
    }

    fn visit_scalar_program_block(
        &mut self,
        block: &ScalarProgramBlock,
    ) -> Result<(), Self::Error> {
        walk_scalar_program_block(self, block)
    }

    fn visit_scalar_program(
        &mut self,
        program_index: usize,
        span: Option<Span>,
        ops: &[LinearOp],
    ) -> Result<(), Self::Error> {
        self.visit_linear_op_slice(
            LinearOpSliceKind::ScalarProgram {
                program_index,
                span,
            },
            ops,
        )
    }

    fn visit_linear_op_slice(
        &mut self,
        kind: LinearOpSliceKind,
        ops: &[LinearOp],
    ) -> Result<(), Self::Error> {
        walk_linear_op_slice(self, kind, ops)
    }

    /// Receive the exact slice at every entry of the canonical recursive walk.
    fn enter_linear_op_slice(
        &mut self,
        _kind: LinearOpSliceKind,
        _ops: &[LinearOp],
    ) -> Result<(), Self::Error> {
        Ok(())
    }

    /// Explicit opt-in traversal of canonical primal and directional bodies.
    /// The ordinary problem/model walk retains its existing scope.
    fn visit_pure_call_table(&mut self, table: &SolvePureCallTable) -> Result<(), Self::Error> {
        walk_pure_call_table(self, table)
    }

    fn visit_typed_program(&mut self, program: &TypedProgram) -> Result<(), Self::Error> {
        walk_typed_program(self, program)
    }

    /// The checked register namespace belongs to this exact program, including
    /// when the operation occurs in a nested region or assertion message.
    fn visit_typed_operation(
        &mut self,
        _program: &TypedProgram,
        _op_index: usize,
        _op: &SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        Ok(())
    }

    fn visit_linear_op(
        &mut self,
        _kind: LinearOpSliceKind,
        _op_index: usize,
        _op: &LinearOp,
    ) -> Result<(), Self::Error> {
        Ok(())
    }
}

pub fn walk_solve_model<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    model: &SolveModel,
) -> Result<(), V::Error> {
    visitor.visit_solve_problem(&model.problem)?;
    visitor.visit_solve_artifacts(&model.artifacts)?;
    for member in model.visible_projection.inputs() {
        if let crate::VisibleProjectionInput::Expression { rows, .. } = member {
            visitor.visit_scalar_program_block(rows)?;
        }
    }
    Ok(())
}

pub fn walk_solve_problem<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    problem: &SolveProblem,
) -> Result<(), V::Error> {
    visitor.visit_continuous_system(&problem.continuous)?;
    visitor.visit_initialization_system(&problem.initialization)?;
    visitor.visit_discrete_system(&problem.discrete)?;
    visitor.visit_event_partition(&problem.events)?;
    visitor.visit_clock_partition(&problem.clocks)
}

pub fn walk_solve_artifacts<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    artifacts: &SolveArtifacts,
) -> Result<(), V::Error> {
    visitor.visit_continuous_artifacts(&artifacts.continuous)?;
    visitor.visit_initialization_artifacts(&artifacts.initialization)?;
    walk_discrete_artifacts(visitor, &artifacts.discrete)
}

pub fn walk_discrete_artifacts<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    artifacts: &DiscreteSolveArtifacts,
) -> Result<(), V::Error> {
    for block in [
        &artifacts.rhs_jacobian_v,
        &artifacts.runtime_assignment_jacobian_v,
        &artifacts.guarded_jacobian_v,
        &artifacts.structured_jacobian_v,
    ]
    .into_iter()
    .flatten()
    {
        visitor.visit_scalar_program_block(block)?;
    }
    Ok(())
}

pub fn walk_continuous_system<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    system: &ContinuousSolveSystem,
) -> Result<(), V::Error> {
    visitor.visit_compute_block(&system.implicit_rhs)?;
    visitor.visit_compute_block(&system.residual)?;
    visitor.visit_compute_block(&system.manifold_residual)?;
    visitor.visit_compute_block(&system.derivative_rhs)
}

pub fn walk_initialization_system<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    system: &InitializationSolveSystem,
) -> Result<(), V::Error> {
    visitor.visit_compute_block(system.residual())?;
    visitor.visit_scalar_program_block(system.update_rhs())
}

pub fn walk_discrete_system<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    system: &DiscreteSolveSystem,
) -> Result<(), V::Error> {
    visitor.visit_scalar_program_block(&system.runtime_assignment_rhs)?;
    visitor.visit_scalar_program_block(&system.post_commit_assignment_rhs)?;
    visitor.visit_scalar_program_block(&system.rhs)?;
    for (program_index, program) in system.guarded_assignments.iter().enumerate() {
        visitor.visit_linear_op_slice(
            LinearOpSliceKind::GuardedAssignmentProgram {
                program_index,
                span: program.span(),
            },
            program.program(),
        )?;
    }
    for (program_index, program) in system.event_transactions.iter().enumerate() {
        visitor.visit_event_transaction_program(program_index, program)?;
    }
    Ok(())
}

pub fn walk_event_partition<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    partition: &SolveEventPartition,
) -> Result<(), V::Error> {
    visitor.visit_scalar_program_block(&partition.root_conditions)?;
    visitor.visit_scalar_program_block(&partition.dynamic_time_event_rhs)?;
    visitor.visit_scalar_program_block(&partition.action_conditions)?;
    for action in &partition.actions {
        if let crate::SolveEventActionKind::Matrix(output) = &action.kind {
            visitor.visit_scalar_program_block(output.program())?;
        }
    }
    let delays = &partition.delays;
    visitor.visit_scalar_program_block(&delays.source_rhs)?;
    visitor.visit_scalar_program_block(&delays.delay_time_rhs)?;
    visitor.visit_scalar_program_block(&delays.delay_max_rhs)
}

pub fn walk_clock_partition<V: SolveVisitor + ?Sized>(
    _visitor: &mut V,
    _partition: &SolveClockPartition,
) -> Result<(), V::Error> {
    Ok(())
}

pub fn walk_continuous_artifacts<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    artifacts: &ContinuousSolveArtifacts,
) -> Result<(), V::Error> {
    visitor.visit_compute_block(&artifacts.implicit_jacobian_v)?;
    visitor.visit_scalar_program_block(&artifacts.implicit_jacobian_v_scalar)?;
    visitor.visit_compute_block(&artifacts.manifold_jacobian_v)?;
    match &artifacts.compact_full_jacobian_v {
        Some(block) => visitor.visit_compute_block(block),
        None => visitor.visit_scalar_program_block(&artifacts.full_jacobian_v),
    }
}

pub fn walk_initialization_artifacts<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    artifacts: &InitializationSolveArtifacts,
) -> Result<(), V::Error> {
    visitor.visit_compute_block(&artifacts.residual_jacobian_v)?;
    match &artifacts.update_jacobian_v {
        Some(block) => visitor.visit_scalar_program_block(block),
        None => Ok(()),
    }
}

pub fn walk_compute_block<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    block: &ComputeBlock,
) -> Result<(), V::Error> {
    for (node_index, node) in block.nodes.iter().enumerate() {
        visitor.visit_compute_node(node_index, node)?;
    }
    Ok(())
}

pub fn walk_compute_node<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    node_index: usize,
    node: &ComputeNode,
) -> Result<(), V::Error> {
    match node {
        ComputeNode::ScalarPrograms(block) => visitor.visit_scalar_program_block(block),
        ComputeNode::MatMul {
            lhs_ops,
            rhs_ops,
            span,
            ..
        } => {
            visitor.visit_linear_op_slice(
                LinearOpSliceKind::MatMulLhs {
                    node_index,
                    span: *span,
                },
                lhs_ops,
            )?;
            visitor.visit_linear_op_slice(
                LinearOpSliceKind::MatMulRhs {
                    node_index,
                    span: *span,
                },
                rhs_ops,
            )
        }
        ComputeNode::LinSolve {
            setup_ops, span, ..
        } => visitor.visit_linear_op_slice(
            LinearOpSliceKind::LinSolveSetup {
                node_index,
                span: *span,
            },
            setup_ops,
        ),
        ComputeNode::Map { base_ops, span, .. } => visitor.visit_linear_op_slice(
            LinearOpSliceKind::MapBase {
                node_index,
                span: *span,
            },
            base_ops,
        ),
        ComputeNode::AffineStencil { base_ops, span, .. } => visitor.visit_linear_op_slice(
            LinearOpSliceKind::AffineStencilBase {
                node_index,
                span: *span,
            },
            base_ops,
        ),
    }
}

pub fn walk_scalar_program_block<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    block: &ScalarProgramBlock,
) -> Result<(), V::Error> {
    for (program_index, program) in block.programs().iter().enumerate() {
        visitor.visit_scalar_program(program_index, block.program_span(program_index), program)?;
    }
    Ok(())
}

/// Visit every operation of `ops`, then the operations of each nested fold
/// update, conditional arm, and conditional fallback it carries, under the
/// same slice kind. A nested operation's index counts within its own nested
/// slice. Nested programs read the same Y, P, and seed storage as their
/// enclosing program, so a visitor that asks what a slice reads sees them.
pub fn walk_linear_op_slice<V: SolveVisitor + ?Sized>(
    visitor: &mut V,
    kind: LinearOpSliceKind,
    ops: &[LinearOp],
) -> Result<(), V::Error> {
    visitor.enter_linear_op_slice(kind, ops)?;
    for (op_index, op) in ops.iter().enumerate() {
        visitor.visit_linear_op(kind, op_index, op)?;
        match op {
            LinearOp::FunctionFold { program, .. }
            | LinearOp::GuardedFunctionFold { program, .. }
            | LinearOp::StoreOutputFunctionFold { program, .. } => {
                for region in program.regions() {
                    walk_linear_op_slice(visitor, kind, region)?;
                }
            }
            LinearOp::FunctionConditional { program, .. } => {
                for arm in &program.arms {
                    walk_linear_op_slice(visitor, kind, &arm.condition)?;
                    walk_linear_op_slice(visitor, kind, &arm.result)?;
                }
                walk_linear_op_slice(visitor, kind, &program.fallback)?;
            }
            _ => {}
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BinaryOp, Reg};
    use rumoca_core::SourceId;
    use std::convert::Infallible;

    #[derive(Default)]
    struct CountingVisitor {
        nodes: usize,
        rows: usize,
        ops: usize,
        kinds: Vec<LinearOpSliceKind>,
    }

    impl SolveVisitor for CountingVisitor {
        type Error = Infallible;

        fn visit_compute_node(
            &mut self,
            node_index: usize,
            node: &ComputeNode,
        ) -> Result<(), Self::Error> {
            self.nodes += 1;
            walk_compute_node(self, node_index, node)
        }

        fn visit_scalar_program(
            &mut self,
            program_index: usize,
            span: Option<Span>,
            ops: &[LinearOp],
        ) -> Result<(), Self::Error> {
            self.rows += 1;
            self.visit_linear_op_slice(
                LinearOpSliceKind::ScalarProgram {
                    program_index,
                    span,
                },
                ops,
            )
        }

        fn visit_linear_op(
            &mut self,
            kind: LinearOpSliceKind,
            _op_index: usize,
            _op: &LinearOp,
        ) -> Result<(), Self::Error> {
            self.ops += 1;
            self.kinds.push(kind);
            Ok(())
        }
    }

    fn store_row(src: Reg) -> Vec<LinearOp> {
        vec![
            LinearOp::Const {
                dst: src,
                value: 0.0,
            },
            LinearOp::StoreOutput { src },
        ]
    }

    fn matmul_node(span: Span) -> ComputeNode {
        ComputeNode::MatMul {
            lhs_ops: vec![LinearOp::LoadY { dst: 0, index: 0 }],
            lhs_start: 0,
            rhs_ops: vec![LinearOp::LoadP { dst: 1, index: 0 }],
            rhs_start: 1,
            m: 1,
            k: 1,
            n: 1,
            lhs_pattern: crate::fixture_pattern(1, 1, false),
            rhs_pattern: crate::fixture_pattern(1, 1, false),
            metadata: crate::TensorNodeMetadata::default(),
            span,
        }
    }

    fn linsolve_node(span: Span) -> ComputeNode {
        ComputeNode::LinSolve {
            setup_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::Const { dst: 1, value: 2.0 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                },
            ],
            matrix_start: 0,
            rhs_start: 1,
            n: 1,
            next_reg: 3,
            matrix_pattern: crate::fixture_pattern(1, 1, false),
            metadata: crate::TensorNodeMetadata::default(),
            span,
        }
    }

    fn single_binder_domain() -> crate::StructuredIndexDomain {
        crate::StructuredIndexDomain {
            binders: vec![rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: 2,
                step: 1,
            }],
        }
    }

    fn single_stride_output_map() -> crate::TensorOutputMap {
        crate::TensorOutputMap {
            start: 0,
            strides: vec![crate::AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        }
    }

    fn single_load_stride() -> Vec<crate::AffineStencilLoadStride> {
        vec![crate::AffineStencilLoadStride {
            op_position: 0,
            terms: vec![crate::AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        }]
    }

    fn map_node(span: Span) -> ComputeNode {
        ComputeNode::Map {
            domain: single_binder_domain(),
            output_map: single_stride_output_map(),
            base_ops: vec![LinearOp::LoadY { dst: 0, index: 0 }],
            load_strides: single_load_stride(),
            const_strides: Vec::new(),
            metadata: crate::TensorNodeMetadata::default(),
            span,
        }
    }

    fn affine_stencil_node(span: Span) -> ComputeNode {
        ComputeNode::AffineStencil {
            domain: single_binder_domain(),
            output_map: single_stride_output_map(),
            base_ops: vec![LinearOp::LoadP { dst: 0, index: 0 }],
            load_strides: single_load_stride(),
            const_strides: Vec::new(),
            metadata: crate::TensorNodeMetadata::default(),
            span,
        }
    }

    #[test]
    fn compute_block_visitor_walks_scalar_and_tensor_op_slices() {
        let span = Span::from_offsets(SourceId::from_source_name(file!()), 0, 1);
        let block = ComputeBlock {
            nodes: vec![
                ComputeNode::ScalarPrograms(
                    ScalarProgramBlock::with_source_span(
                        vec![store_row(0)],
                        span.require_provenance("Solve visitor fixture")
                            .expect("fixture span is source-backed"),
                    )
                    .expect("visitor scalar fixture is computable"),
                ),
                matmul_node(span),
                linsolve_node(span),
                map_node(span),
                affine_stencil_node(span),
            ],
        };

        let mut visitor = CountingVisitor::default();
        visitor.visit_compute_block(&block).unwrap();

        assert_eq!(visitor.nodes, 5);
        assert_eq!(visitor.rows, 1);
        assert_eq!(visitor.ops, 9);
        assert!(visitor.kinds.contains(&LinearOpSliceKind::MatMulLhs {
            node_index: 1,
            span
        }));
        assert!(visitor.kinds.contains(&LinearOpSliceKind::MatMulRhs {
            node_index: 1,
            span
        }));
        assert!(visitor.kinds.contains(&LinearOpSliceKind::LinSolveSetup {
            node_index: 2,
            span
        }));
        assert!(visitor.kinds.contains(&LinearOpSliceKind::MapBase {
            node_index: 3,
            span
        }));
        assert!(
            visitor
                .kinds
                .contains(&LinearOpSliceKind::AffineStencilBase {
                    node_index: 4,
                    span
                })
        );
    }

    #[derive(Default)]
    struct ParameterLoads(Vec<usize>);

    impl SolveVisitor for ParameterLoads {
        type Error = Infallible;

        fn visit_linear_op(
            &mut self,
            _kind: LinearOpSliceKind,
            _op_index: usize,
            op: &LinearOp,
        ) -> Result<(), Self::Error> {
            if let LinearOp::LoadP { index, .. } = op {
                self.0.push(*index);
            }
            Ok(())
        }
    }

    fn load_parameter_row(index: usize) -> Vec<LinearOp> {
        vec![
            LinearOp::LoadP { dst: 0, index },
            LinearOp::StoreOutput { src: 0 },
        ]
    }

    #[test]
    fn nested_fold_bodies_and_conditional_regions_are_visited_exactly_once() {
        let fold = crate::FunctionFoldProgram::checked(
            single_binder_domain(),
            1,
            0,
            load_parameter_row(7),
        )
        .expect("a one-carried fold is checked");
        let conditional = crate::FunctionConditionalProgram::checked(
            0,
            vec![1],
            [(load_parameter_row(8), load_parameter_row(9))],
            load_parameter_row(10),
        )
        .expect("a one-arm conditional is checked");
        let ops = vec![
            LinearOp::LoadP { dst: 0, index: 6 },
            LinearOp::FunctionFold {
                dst_start: 1,
                initial_start: 0,
                capture_start: 0,
                program: std::sync::Arc::new(fold),
            },
            LinearOp::FunctionConditional {
                dst_start: 2,
                capture_start: 0,
                program: std::sync::Arc::new(conditional),
            },
            LinearOp::StoreOutput { src: 2 },
        ];
        let mut visitor = ParameterLoads::default();
        let kind = LinearOpSliceKind::ScalarProgram {
            program_index: 0,
            span: None,
        };
        let Ok(()) = walk_linear_op_slice(&mut visitor, kind, &ops);
        assert_eq!(
            visitor.0,
            [6, 7, 8, 9, 10],
            "the enclosing slice, the fold body, and the arm condition, result, and fallback each once, in order"
        );
    }
}
