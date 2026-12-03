//! Storage facts derived from the checked product's operand programs.
use crate::{ComputeNode, LinearOp, Reg, TensorInputKind};

impl ComputeNode {
    /// Initial storage cells for two contiguous row-major matrix operands.
    /// Returns a fact only when the complete, disjoint register runs consist of
    /// ordered direct reads. The source and result dimensions belong to the node.
    pub fn contiguous_matrix_inputs(&self) -> Option<[(TensorInputKind, usize); 2]> {
        let Self::MatMul {
            lhs_ops,
            lhs_start,
            rhs_ops,
            rhs_start,
            m,
            k,
            n,
            ..
        } = self
        else {
            return None;
        };
        let lhs_len = m.checked_mul(*k)?;
        let rhs_len = k.checked_mul(*n)?;
        let a = *lhs_start as usize;
        let b = *rhs_start as usize;
        if a.checked_add(lhs_len)? > b && b.checked_add(rhs_len)? > a {
            return None;
        }
        Some([
            source_run(lhs_ops, *lhs_start, lhs_len)?,
            source_run(rhs_ops, *rhs_start, rhs_len)?,
        ])
    }
}

fn input(op: &LinearOp) -> Option<(TensorInputKind, Reg, usize)> {
    match *op {
        LinearOp::LoadY { dst, index } => Some((TensorInputKind::Y, dst, index)),
        LinearOp::LoadP { dst, index } => Some((TensorInputKind::P, dst, index)),
        _ => None,
    }
}

fn source_run(ops: &[LinearOp], start: Reg, count: usize) -> Option<(TensorInputKind, usize)> {
    if ops.len() != count {
        return None;
    }
    let (storage, _, offset) = input(ops.first()?)?;
    offset.checked_add(count)?;
    for (i, op) in ops.iter().enumerate() {
        if input(op)?
            != (
                storage,
                start.checked_add(Reg::try_from(i).ok()?)?,
                offset.checked_add(i)?,
            )
        {
            return None;
        }
    }
    Some((storage, offset))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn source_runs_require_exact_register_storage_and_coverage() {
        let first = LinearOp::LoadP { dst: 3, index: 5 };
        let good = LinearOp::LoadP { dst: 4, index: 6 };
        assert_eq!(
            source_run(&[first.clone(), good.clone()], 3, 2),
            Some((TensorInputKind::P, 5))
        );
        for other in [
            LinearOp::LoadP { dst: 3, index: 6 },
            LinearOp::LoadP { dst: 4, index: 7 },
            LinearOp::LoadY { dst: 4, index: 6 },
            LinearOp::Move { dst: 4, src: 3 },
        ] {
            assert_eq!(source_run(&[first.clone(), other], 3, 2), None);
        }
        assert_eq!(source_run(&[good, first], 3, 2), None);
        assert_eq!(source_run(&[], 3, 0), None);
        assert_eq!(
            source_run(
                &[LinearOp::LoadP {
                    dst: 0,
                    index: usize::MAX
                }],
                0,
                1
            ),
            None
        );
    }
}
