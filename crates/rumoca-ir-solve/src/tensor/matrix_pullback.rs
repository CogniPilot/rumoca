//! Register placement shared by backends executing a dense matrix pullback.
use crate::{LinearOp, MatrixProductShape, Reg, ScalarProgramBlock, TensorInputKind};
use std::ops::Range;

/// Inputs, seed placement and contraction geometry issued together from one block.
pub struct DirectMatrixPullback {
    layout: MatrixPullbackLayout,
    lhs_input: TensorInputKind,
    lhs: Range<usize>,
    rhs: Range<usize>,
    output: Range<usize>,
}

impl DirectMatrixPullback {
    pub fn layout(&self) -> &MatrixPullbackLayout {
        &self.layout
    }
    pub fn lhs_input(&self) -> TensorInputKind {
        self.lhs_input
    }
    pub fn sources(&self) -> [Range<usize>; 2] {
        [self.lhs.clone(), self.rhs.clone()]
    }
    pub fn output(&self) -> Range<usize> {
        self.output.clone()
    }
}

impl ScalarProgramBlock {
    /// Directly bound primal inputs and output seed for an independent matrix
    /// pullback. Its two contiguous source runs belong to distinct input spaces.
    pub fn direct_matrix_pullback(&self) -> Option<DirectMatrixPullback> {
        let [program] = self.programs() else {
            return None;
        };
        let [.., product, _store] = program.as_slice() else {
            return None;
        };
        let layout = product.disjoint_matrix_pullback()?;
        let (node, output) = self.direct_matrix_product()?;
        let [left, right] = node.matrix_input_views()?;
        if left.transposed || right.transposed || left.input == right.input {
            return None;
        }
        let [a, b] = layout.operands();
        let lhs = left.offset..left.offset.checked_add(a.len())?;
        let rhs = right.offset..right.offset.checked_add(b.len())?;
        Some(DirectMatrixPullback {
            layout,
            lhs_input: left.input,
            lhs,
            rhs,
            output,
        })
    }
}

/// A contraction issued by a matrix pullback, with its primal register
/// runs and transpositions. The primal result run supplies the output seed.
pub struct AdjointMatrixProduct {
    lhs: (Range<usize>, bool),
    rhs: (Range<usize>, bool),
    shape: MatrixProductShape,
    destination: Range<usize>,
}

impl AdjointMatrixProduct {
    pub fn operands(&self) -> [(Range<usize>, bool); 2] {
        [self.lhs.clone(), self.rhs.clone()]
    }
    pub fn shape(&self) -> MatrixProductShape {
        self.shape
    }
    pub fn destination(&self) -> Range<usize> {
        self.destination.clone()
    }
}

/// A single-lane product whose output and two operands have disjoint register runs.
/// For a seed G the two updates are dA += G Bᵀ and dB += Aᵀ G. Conditional
/// demand and the actual execution buffers remain the executor's responsibility.
pub struct MatrixPullbackLayout {
    lhs: Range<usize>,
    rhs: Range<usize>,
    result: Range<usize>,
    shape: MatrixProductShape,
}

impl MatrixPullbackLayout {
    /// Row-major contraction descriptors in the order dA and dB.
    /// The destination adjoints receive sums; an executor can use beta=0
    /// only when its destination is fresh or known to be zero.
    pub fn adjoint_products(&self) -> [AdjointMatrixProduct; 2] {
        let MatrixProductShape {
            rows,
            inner,
            columns,
            ..
        } = self.shape;
        [
            AdjointMatrixProduct {
                lhs: (self.result(), false),
                rhs: (self.rhs.clone(), true),
                shape: MatrixProductShape {
                    rows,
                    inner: columns,
                    columns: inner,
                    lanes: 1,
                },
                destination: self.lhs.clone(),
            },
            AdjointMatrixProduct {
                lhs: (self.lhs.clone(), true),
                rhs: (self.result(), false),
                shape: MatrixProductShape {
                    rows: inner,
                    inner: rows,
                    columns,
                    lanes: 1,
                },
                destination: self.rhs.clone(),
            },
        ]
    }

    pub fn operands(&self) -> [Range<usize>; 2] {
        [self.lhs.clone(), self.rhs.clone()]
    }

    pub fn result(&self) -> Range<usize> {
        self.result.clone()
    }

    pub fn shape(&self) -> MatrixProductShape {
        self.shape
    }
}

impl LinearOp {
    /// Derive the independent-update layout from the actual primal instruction.
    pub fn disjoint_matrix_pullback(&self) -> Option<MatrixPullbackLayout> {
        let Self::MatrixMultiply {
            lhs_start,
            rhs_start,
            dst_start,
            rows,
            inner,
            columns,
            lanes: 1,
        } = *self
        else {
            return None;
        };
        let lhs = register_run(lhs_start, rows, inner)?;
        let rhs = register_run(rhs_start, inner, columns)?;
        let result = register_run(dst_start, rows, columns)?;
        if overlap(&lhs, &rhs) || overlap(&lhs, &result) || overlap(&rhs, &result) {
            return None;
        }
        Some(MatrixPullbackLayout {
            lhs,
            rhs,
            result,
            shape: MatrixProductShape {
                rows,
                inner,
                columns,
                lanes: 1,
            },
        })
    }
}

pub(super) fn register_run(start: Reg, rows: usize, columns: usize) -> Option<Range<usize>> {
    let len = rows.checked_mul(columns)?;
    start.checked_add(Reg::try_from(len.checked_sub(1)?).ok()?)?;
    let start = start as usize;
    Some(start..start.checked_add(len)?)
}

fn overlap(a: &Range<usize>, b: &Range<usize>) -> bool {
    a.start < b.end && b.start < a.end
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn only_disjoint_nonempty_single_lane_products_issue_a_layout() {
        let product = |lhs_start, rhs_start, dst_start, inner, lanes| LinearOp::MatrixMultiply {
            lhs_start,
            rhs_start,
            dst_start,
            rows: 2,
            columns: 3,
            inner,
            lanes,
        };
        let layout = product(4, 8, 14, 2, 1).disjoint_matrix_pullback().unwrap();
        assert_eq!(layout.operands(), [4..8, 8..14]);
        assert_eq!(layout.result(), 14..20);
        let [da, db] = layout.adjoint_products();
        assert_eq!(da.operands(), [(14..20, false), (8..14, true)]);
        assert_eq!(db.operands(), [(4..8, true), (14..20, false)]);
        assert_eq!([da.destination(), db.destination()], layout.operands());
        assert_eq!(
            (da.shape().rows, da.shape().inner, da.shape().columns),
            (2, 3, 2)
        );
        assert_eq!(
            (db.shape().rows, db.shape().inner, db.shape().columns),
            (2, 2, 3)
        );
        for op in [
            product(4, 7, 14, 2, 1),
            product(4, 8, 7, 2, 1),
            product(4, 8, 13, 2, 1),
            product(4, 8, 14, 2, 2),
            product(4, 8, 14, 0, 1),
            product(4, 8, 14, usize::MAX, 1),
            product(Reg::MAX, 8, 14, 2, 1),
        ] {
            assert!(op.disjoint_matrix_pullback().is_none());
        }
    }
}
