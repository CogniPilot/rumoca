//! Storage facts derived from the checked product's operand programs.
use crate::{
    ComputeNode, LinearOp, PatternDerivation, PatternProvenance, Reg, ScalarProgramBlock,
    StructuralPattern, TensorInputKind,
};

/// A checked matrix operand borrowed directly from the input buffer.
#[derive(Debug, Clone, Copy)]
pub struct MatrixInputView {
    pub input: TensorInputKind,
    pub offset: usize,
    pub transposed: bool,
}

impl ScalarProgramBlock {
    /// Project a complete, directly stored matrix product onto its shaped node
    /// and contiguous output placement. A dense placement is block-local.
    pub fn direct_matrix_product(&self) -> Option<(ComputeNode, std::ops::Range<usize>)> {
        let [program] = self.programs() else {
            return None;
        };
        let [
            setup @ ..,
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
        if !(2..=4).contains(&setup.len()) {
            return None;
        }
        let left_len = if matches!(setup[1], LinearOp::TensorTranspose { .. }) {
            2
        } else {
            1
        };
        let (lhs, rhs) = setup.split_at(left_len);
        let placement = self.program_contiguous_output_range(0)?;
        let span = self.program_span(0)?;
        let provenance =
            PatternProvenance::derived(PatternDerivation::ConservativeFull, span).ok()?;
        let node = ComputeNode::MatMul {
            lhs_start: *lhs_start,
            rhs_start: *rhs_start,
            lhs_ops: lhs.to_vec(),
            rhs_ops: rhs.to_vec(),
            m: *rows,
            k: *inner,
            n: *columns,
            lhs_pattern: StructuralPattern::full(*rows, *inner, provenance).ok()?,
            rhs_pattern: StructuralPattern::full(*inner, *columns, provenance).ok()?,
            metadata: Default::default(),
            span,
        };
        node.matrix_input_views()?;
        Some((node, placement))
    }
}

impl ComputeNode {
    /// Initial storage cells for two contiguous row-major matrix operands.
    /// Returns a fact only when the complete, disjoint register runs consist of
    /// ordered direct reads. The source and result dimensions belong to the node.
    pub fn contiguous_matrix_inputs(&self) -> Option<[(TensorInputKind, usize); 2]> {
        let views = self.matrix_input_views()?;
        views
            .iter()
            .all(|view| !view.transposed)
            .then(|| views.map(|v| (v.input, v.offset)))
    }

    /// Borrow both operands when their setup only reads dense inputs and optionally
    /// transposes them. A later setup must preserve the first product operand.
    pub fn matrix_input_views(&self) -> Option<[MatrixInputView; 2]> {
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
        let (lhs, _) = matrix_view(lhs_ops, *lhs_start, *m, *k)?;
        let (rhs, rhs_source) = matrix_view(rhs_ops, *rhs_start, *k, *n)?;
        disjoint(*lhs_start, lhs_len, *rhs_start, rhs_len)?;
        disjoint(*lhs_start, lhs_len, rhs_source, rhs_len)?;
        Some([lhs, rhs])
    }
}

fn disjoint(a: Reg, len_a: usize, b: Reg, len_b: usize) -> Option<()> {
    let (a, b) = (a as usize, b as usize);
    (a.checked_add(len_a)? <= b || b.checked_add(len_b)? <= a).then_some(())
}

fn matrix_view(
    ops: &[LinearOp],
    start: Reg,
    rows: usize,
    columns: usize,
) -> Option<(MatrixInputView, Reg)> {
    let count = rows.checked_mul(columns)?;
    start.checked_add(Reg::try_from(count.checked_sub(1)?).ok()?)?;
    let (loads, source, transposed) = match ops.split_last()? {
        (
            LinearOp::TensorTranspose {
                dst_start,
                src_start,
                rows: r,
                columns: c,
                element_width: 1,
                lanes: 1,
            },
            loads,
        ) => {
            if (*dst_start, *r, *c) != (start, rows, columns) {
                return None;
            }
            disjoint(start, count, *src_start, count)?;
            (loads, *src_start, true)
        }
        _ => (ops, start, false),
    };
    let (input, offset) = source_run(loads, source, count)?;
    Some((
        MatrixInputView {
            input,
            offset,
            transposed,
        },
        source,
    ))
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
    fn transposed_view_checks_orientation_lanes_and_intermediate_storage() {
        let load = LinearOp::TensorLoad {
            dst_start: 3,
            input: TensorInputKind::P,
            input_start: 2,
            count: 6,
            lanes: 1,
            seed_start: None,
        };
        let ops = |dst_start, rows, columns, lanes, element_width| {
            [
                load.clone(),
                LinearOp::TensorTranspose {
                    src_start: 3,
                    dst_start,
                    rows,
                    columns,
                    lanes,
                    element_width,
                },
            ]
        };
        let (v, source) = matrix_view(&ops(9, 2, 3, 1, 1), 9, 2, 3).unwrap();
        assert!(v.transposed);
        assert_eq!((v.input, v.offset, source), (TensorInputKind::P, 2, 3));
        for setup in [
            ops(9, 3, 2, 1, 1),
            ops(9, 2, 3, 2, 1),
            ops(9, 2, 3, 1, 2),
            ops(8, 2, 3, 1, 1),
        ] {
            assert!(matrix_view(&setup, 9, 2, 3).is_none());
        }
        assert!(matrix_view(&ops(8, 2, 3, 1, 1), 8, 2, 3).is_none());
    }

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
