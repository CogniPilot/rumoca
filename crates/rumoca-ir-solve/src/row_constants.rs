//! The row-constant guard: every `Const` a problem's rows hold is a value of
//! the problem's row arithmetic, and so is every constant a Map or
//! AffineStencil family computes at each of its domain points.

use crate::{
    AffineStencilConstStride, ComputeNode, LinearOp, LinearOpSliceKind, SolveProblem,
    SolveProblemShapeContractError, SolveRealFormat, SolveVisitor, walk_compute_node,
};
use rumoca_core::{Span, StructuredIndexDomain};

/// Refuses a row constant its problem's row arithmetic cannot hold exactly.
/// Constants are issued in that arithmetic where they are created; this only
/// checks that every creation site did so, and never rounds.
struct RowConstantArithmetic {
    format: SolveRealFormat,
}

impl SolveVisitor for RowConstantArithmetic {
    type Error = SolveProblemShapeContractError;

    fn visit_compute_node(
        &mut self,
        node_index: usize,
        node: &ComputeNode,
    ) -> Result<(), Self::Error> {
        if let ComputeNode::Map {
            domain,
            base_ops,
            const_strides,
            span,
            ..
        }
        | ComputeNode::AffineStencil {
            domain,
            base_ops,
            const_strides,
            span,
            ..
        } = node
        {
            check_family_constants(self.format, domain, base_ops, const_strides, *span)?;
        }
        walk_compute_node(self, node_index, node)
    }

    fn visit_linear_op(
        &mut self,
        kind: LinearOpSliceKind,
        op_index: usize,
        op: &LinearOp,
    ) -> Result<(), Self::Error> {
        match op {
            LinearOp::Const { value, .. } if !self.format.represents(*value) => Err(
                SolveProblemShapeContractError::RowConstantOutsideArithmetic {
                    bits: value.to_bits(),
                    format: self.format,
                    kind,
                    op_index,
                },
            ),
            _ => Ok(()),
        }
    }
}

/// A family's constant at a point is base + Σ position · stride (positions are
/// zero-based along each dimension; the evaluator sums the strides per dimension,
/// a printed kernel adds one stride term at a time). At binary32 the exact value
/// must be a binary32 value and the kernel's binary32 evaluation must give it
/// bit for bit; otherwise the family is refused, never rounded.
fn check_family_constants(
    format: SolveRealFormat,
    domain: &StructuredIndexDomain,
    base_ops: &[LinearOp],
    const_strides: &[AffineStencilConstStride],
    span: Span,
) -> Result<(), SolveProblemShapeContractError> {
    if format == SolveRealFormat::Binary64 || const_strides.is_empty() {
        return Ok(());
    }
    // A malformed family is reported by the shape checks that own it.
    let Ok(extents) = domain.extents() else {
        return Ok(());
    };
    for stride in const_strides {
        let Some(LinearOp::Const { value: base, .. }) = base_ops.get(stride.op_position) else {
            continue;
        };
        let mut per_dimension = vec![0.0_f64; extents.len()];
        for term in &stride.terms {
            if let Some(total) = per_dimension.get_mut(term.dimension) {
                *total += term.stride;
            }
        }
        let refused =
            |point: &[usize]| SolveProblemShapeContractError::FamilyConstantOutsideArithmetic {
                op_position: stride.op_position,
                point: point.to_vec(),
                format,
                span,
            };
        let mut point = vec![0_usize; extents.len()];
        if extents.contains(&0) {
            continue;
        }
        loop {
            // The value the evaluator expands (strides summed per dimension)...
            let mut exact = *base;
            for (position, step) in point.iter().zip(&per_dimension) {
                exact += *position as f64 * step;
            }
            // ...and the value a printed kernel computes in the format, one
            // stride term at a time in their issued order.
            let mut narrow = *base as f32;
            for term in &stride.terms {
                let position = point.get(term.dimension).copied().unwrap_or(0);
                narrow += position as f32 * term.stride as f32;
            }
            if !format.represents(exact) || f64::from(narrow).to_bits() != exact.to_bits() {
                return Err(refused(&point));
            }
            if !advance(&mut point, &extents) {
                break;
            }
        }
    }
    Ok(())
}

/// The next point in row-major order; false after the last one.
fn advance(point: &mut [usize], extents: &[usize]) -> bool {
    for (coordinate, extent) in point.iter_mut().zip(extents).rev() {
        *coordinate += 1;
        if *coordinate < *extent {
            return true;
        }
        *coordinate = 0;
    }
    false
}

pub(crate) fn validate_row_constants(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    RowConstantArithmetic {
        format: problem.row_arithmetic.real_format(),
    }
    .visit_solve_problem(problem)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{AffineStencilConstStrideTerm, LinearOp};
    use rumoca_core::StructuredIndexBinder;

    fn domain(count: i64) -> StructuredIndexDomain {
        StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: count,
                step: 1,
            }],
        }
    }

    fn family(format: SolveRealFormat, stride: f64) -> Result<(), SolveProblemShapeContractError> {
        check_family_constants(
            format,
            &domain(64),
            &[
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            &[AffineStencilConstStride {
                op_position: 0,
                terms: vec![AffineStencilConstStrideTerm {
                    dimension: 0,
                    stride,
                }],
            }],
            Span::DUMMY,
        )
    }

    /// Point k's constant is 1 + k·stride: with stride 0.5 every point is a
    /// binary32 value and binary32 evaluates it exactly; with stride 0.1 it is
    /// not, so binary32 refuses the family rather than round it.
    #[test]
    fn binary32_checks_family_constants_at_every_point() {
        family(SolveRealFormat::Binary32, 0.5).expect("1 + k/2 is exact in binary32");
        let error = family(SolveRealFormat::Binary32, 0.1).expect_err("1 + k/10 is not");
        let SolveProblemShapeContractError::FamilyConstantOutsideArithmetic { point, .. } = &error
        else {
            panic!("{error}");
        };
        assert_eq!(point, &vec![1], "the first inexact point");
        family(SolveRealFormat::Binary64, 0.1).expect("binary64 holds the f64 sums");
    }
}

#[cfg(test)]
mod term_order_tests {
    use super::*;
    use crate::AffineStencilConstStrideTerm;
    use rumoca_core::StructuredIndexBinder;

    /// Two stride terms on one dimension (0.1 then -0.1) sum to zero, so the
    /// evaluator's value is the base at every point. A kernel that adds them one
    /// at a time in binary32 rounds k·0.1 first, so the family is refused.
    #[test]
    fn binary32_checks_the_kernels_term_by_term_sum() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: 64,
                step: 1,
            }],
        };
        let terms = |strides: &[f64]| AffineStencilConstStride {
            op_position: 0,
            terms: strides
                .iter()
                .map(|&stride| AffineStencilConstStrideTerm {
                    dimension: 0,
                    stride,
                })
                .collect(),
        };
        let check = |stride: AffineStencilConstStride| {
            check_family_constants(
                SolveRealFormat::Binary32,
                &domain,
                &[
                    LinearOp::Const { dst: 0, value: 1.0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                &[stride],
                Span::DUMMY,
            )
        };
        check(terms(&[0.5, -0.5])).expect("k/2 - k/2 is exact in binary32");
        check(terms(&[0.1, -0.1])).expect_err("binary32 rounds k·0.1 before it cancels");
    }
}
