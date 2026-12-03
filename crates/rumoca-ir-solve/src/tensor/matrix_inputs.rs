//! Storage facts derived from the checked product's operand programs.
use crate::{
    ComputeNode, LinearOp, PatternDerivation, PatternProvenance, Reg, ScalarProgramBlock,
    StructuralPattern, TensorInputKind,
};

impl ScalarProgramBlock {
    /// Project a complete, directly stored matrix product onto its shaped node
    /// and contiguous output placement. A dense placement is block-local.
    pub fn direct_matrix_product(&self) -> Option<(ComputeNode, std::ops::Range<usize>)> {
        let [program] = self.programs() else {
            return None;
        };
        let [
            lhs,
            rhs,
            LinearOp::MatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes: 1,
            },
            LinearOp::StoreOutputRange {
                start,
                count,
                stride: 1,
            },
        ] = program.as_slice()
        else {
            return None;
        };
        if dst_start != start || rows.checked_mul(*columns)? != *count {
            return None;
        }
        let placement = self.program_contiguous_output_range(0)?;
        let span = self.program_span(0)?;
        let provenance =
            PatternProvenance::derived(PatternDerivation::ConservativeFull, span).ok()?;
        let node = ComputeNode::MatMul {
            lhs_start: *lhs_start,
            rhs_start: *rhs_start,
            lhs_ops: vec![lhs.clone()],
            rhs_ops: vec![rhs.clone()],
            m: *rows,
            k: *inner,
            n: *columns,
            lhs_pattern: StructuralPattern::full(*rows, *inner, provenance).ok()?,
            rhs_pattern: StructuralPattern::full(*inner, *columns, provenance).ok()?,
            metadata: Default::default(),
            span,
        };
        node.contiguous_matrix_inputs()?;
        Some((node, placement))
    }
}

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
    start.checked_add(Reg::try_from(count.checked_sub(1)?).ok()?)?;
    if let [
        LinearOp::TensorLoad {
            dst_start,
            input,
            input_start,
            count: loaded,
            seed_start: None,
            lanes: 1,
        },
    ] = ops
    {
        input_start.checked_add(count)?;
        return (*dst_start == start && *loaded == count).then_some((*input, *input_start));
    }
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
    fn compact_load_requires_a_complete_single_lane_primal_run() {
        let load = |dst_start, input_start, count, lanes, seed_start| LinearOp::TensorLoad {
            dst_start,
            input: TensorInputKind::Y,
            input_start,
            count,
            lanes,
            seed_start,
        };
        assert_eq!(
            source_run(&[load(1, 2, 4, 1, None)], 1, 4),
            Some((TensorInputKind::Y, 2))
        );
        for op in [
            load(2, 2, 4, 1, None),
            load(1, 2, 3, 1, None),
            load(1, 2, 4, 2, None),
            load(1, 2, 4, 1, Some(0)),
            load(1, usize::MAX, 4, 1, None),
        ] {
            assert_eq!(source_run(&[op], 1, 4), None);
        }
        assert_eq!(
            source_run(&[load(Reg::MAX, 0, 2, 1, None)], Reg::MAX, 2),
            None
        );
    }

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
