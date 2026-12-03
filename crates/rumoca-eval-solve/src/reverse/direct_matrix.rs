//! Execute a Solve IR direct-product VJP using the two saved input arrays.
use super::{ReverseCotangents, ReverseInputs};
use rumoca_ir_solve::{DirectMatrixPullback, TensorInputKind};

pub(super) fn apply(
    plan: &DirectMatrixPullback,
    inputs: &ReverseInputs<'_>,
    seed: &[f64],
    cot: &mut ReverseCotangents<'_>,
    buffer: &mut Vec<f64>,
) -> bool {
    let (left, right, dl, dr) = match plan.lhs_input() {
        TensorInputKind::Y => (inputs.y, inputs.p, &mut *cot.y, &mut *cot.p),
        TensorInputKind::P => (inputs.p, inputs.y, &mut *cot.p, &mut *cot.y),
    };
    let [a, b] = plan.sources();
    let (Some(x), Some(w), Some(g)) = (
        left.get(a.clone()),
        right.get(b.clone()),
        seed.get(plan.output()),
    ) else {
        return false;
    };
    // Preflight both destinations before publishing either. An empty slice
    // is the existing reverse API's request to omit that input space.
    if (!dl.is_empty() && a.end > dl.len()) || (!dr.is_empty() && b.end > dr.len()) {
        return false;
    }
    let mut lhs = dl.get_mut(a);
    let rhs = dr.get_mut(b);
    if lhs.is_none() && rhs.is_none() {
        return true;
    }
    let shape = plan.layout().shape();
    if rhs.is_some() {
        buffer.clear();
        buffer.resize(w.len(), 0.);
    }
    for (row, direction) in g.chunks_exact(shape.columns).enumerate() {
        let x_row = &x[row * shape.inner..(row + 1) * shape.inner];
        for (k, weights) in w.chunks_exact(shape.columns).enumerate() {
            if let Some(target) = lhs.as_deref_mut() {
                target[row * shape.inner + k] += dot(direction, weights);
            }
            if rhs.is_some() {
                let grads = &mut buffer[k * shape.columns..(k + 1) * shape.columns];
                add_scaled(grads, direction, x_row[k]);
            }
        }
    }
    if let Some(target) = rhs {
        for (x, &v) in target.iter_mut().zip(buffer.iter()) {
            *x += v;
        }
    }
    true
}

fn dot(direction: &[f64], weights: &[f64]) -> f64 {
    direction
        .iter()
        .zip(weights)
        .fold(0., |sum, (&v, &w)| sum + v * w)
}

fn add_scaled(grads: &mut [f64], direction: &[f64], input: f64) {
    for (d, &v) in grads.iter_mut().zip(direction) {
        *d += v * input;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::RowEvalContext;
    use crate::prepared::PreparedScalarProgramBlock;
    use crate::reverse::ReverseScratch;
    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};

    #[test]
    fn placed_product_matches_tape_for_accumulated_or_omitted_cotangents() {
        let span = Span::from_offsets(SourceId::from_source_name(file!()), 0, 1);
        let source = |left, right, taped| {
            let load = |dst_start, input, count| LinearOp::TensorLoad {
                dst_start,
                input,
                input_start: 1,
                count,
                lanes: 1,
                seed_start: None,
            };
            let mut ops = vec![load(0, left, 6), load(6, right, 6)];
            if taped {
                ops.push(LinearOp::Const { dst: 20, value: 0. });
            }
            ops.extend([
                LinearOp::MatrixMultiply {
                    dst_start: 12,
                    lhs_start: 0,
                    rhs_start: 6,
                    rows: 2,
                    inner: 3,
                    columns: 2,
                    lanes: 1,
                },
                LinearOp::StoreOutputRange {
                    start: 12,
                    stride: 1,
                    count: 4,
                },
            ]);
            let block =
                ScalarProgramBlock::with_output_indices(vec![ops], vec![span], vec![2, 3, 4, 5])
                    .unwrap();
            assert_eq!(block.direct_matrix_pullback().is_some(), !taped);
            PreparedScalarProgramBlock::new(block).unwrap()
        };
        let inputs = ReverseInputs {
            y: &[1., 2., -2., 5., 3., 1., 0.],
            p: &[2., 1., -1., 0.1, 3., -2., 7.],
            t: 0.,
            context: RowEvalContext::default(),
        };
        let run = |program: &PreparedScalarProgramBlock, y: usize, p: usize| {
            let mut dy = vec![0.125; y];
            let mut dp = vec![0.25; p];
            let mut seed = [0.75];
            program
                .reverse_vjp(
                    &inputs,
                    &[100., 200., 2.5, -1., 0., 3.],
                    &mut ReverseCotangents {
                        y: &mut dy,
                        p: &mut dp,
                        seed: &mut seed,
                    },
                    &mut ReverseScratch::default(),
                )
                .unwrap();
            (dy, dp, seed)
        };
        for (left, right) in [
            (TensorInputKind::Y, TensorInputKind::P),
            (TensorInputKind::P, TensorInputKind::Y),
        ] {
            let direct = source(left, right, false);
            let taped = source(left, right, true);
            for (y, p) in [(7, 7), (0, 7), (7, 0), (0, 0)] {
                assert_eq!(run(&direct, y, p), run(&taped, y, p));
            }
        }
    }
}
