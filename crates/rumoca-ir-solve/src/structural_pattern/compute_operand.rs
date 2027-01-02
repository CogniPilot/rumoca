//! Exact seed dependencies of a matrix compute node. Reuse the same checked
//! dependency walk as scalar rows, without constructing a scalarized matrix
//! program or duplicating the value/derivative operation table.
use super::*;
use crate::ComputeNode;

impl StructuralPattern {
    pub(super) fn derive_matrix_jvp(
        node: &ComputeNode,
        columns: usize,
        span: Span,
    ) -> Result<Self, StructuralPatternError> {
        let mut walk = DependencyWalk {
            registers: DependencyRegisters::default(),
            outputs: Vec::new(),
            retain_outputs: false,
            span: Some(span),
            fold_carried: None,
            fold_captures: None,
            conditional_captures: None,
            source: DependencySource::Seed,
            policy: execution_reads::DependencyPolicy::Value,
        };
        let fail = || dependency_error("matrix JVP shape or register range overflows", Some(span));
        let extent = |a: usize, b: usize| a.checked_mul(b).ok_or_else(fail);
        let check_range = |start: Reg, count: usize| {
            if count == 0 {
                return Ok(());
            }
            start
                .checked_add(Reg::try_from(count - 1).map_err(|_| fail())?)
                .ok_or_else(fail)
                .map(|_| ())
        };
        let rows = match node {
            ComputeNode::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k,
                n,
                ..
            } => {
                let count = extent(*m, *n)?;
                check_range(*lhs_start, extent(*m, *k)?)?;
                check_range(*rhs_start, extent(*k, *n)?)?;
                for op in lhs_ops.iter().chain(rhs_ops) {
                    apply_dependency_op(&mut walk, op)?;
                }
                let shape = MatrixMultiplyShape {
                    dst_start: 0,
                    lhs_start: *lhs_start,
                    rhs_start: *rhs_start,
                    rows: *m,
                    inner: *k,
                    columns: *n,
                    lanes: 1,
                };
                let mut dependencies = Vec::new();
                dependencies.try_reserve_exact(count).map_err(|_| fail())?;
                for row in 0..*m {
                    for column in 0..*n {
                        dependencies.push(
                            walk.matrix_multiply_lane(&shape, row, column, 0)?
                                .into_set()
                                .into_iter()
                                .collect(),
                        );
                    }
                }
                dependencies
            }
            ComputeNode::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                ..
            } => {
                let count = extent(*n, *n)?;
                check_range(*matrix_start, count)?;
                check_range(*rhs_start, *n)?;
                for op in setup_ops {
                    apply_dependency_op(&mut walk, op)?;
                }
                let dependencies: Vec<usize> = walk
                    .range(*matrix_start, count)?
                    .union(walk.range(*rhs_start, *n)?)
                    .into_set()
                    .into_iter()
                    .collect();
                let mut rows = Vec::new();
                rows.try_reserve_exact(*n).map_err(|_| fail())?;
                rows.resize(*n, dependencies);
                rows
            }
            _ => return Err(dependency_error("expected matrix JVP owner", Some(span))),
        };
        let provenance =
            PatternProvenance::derived(PatternDerivation::DependencyPropagation, span)?;
        Self::from_checked_row_dependencies(rows.len(), columns, &rows, provenance)
    }
}
