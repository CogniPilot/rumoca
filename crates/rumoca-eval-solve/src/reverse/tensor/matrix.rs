//! Contiguous row traversal for matrix products with independent adjoint buffers.
use super::{Adjoints, LinearOp};

pub(super) fn accumulate(
    op: &LinearOp,
    regs: &[f64],
    dst_adj: &[f64],
    state: &mut Adjoints<'_>,
) -> bool {
    let Some(layout) = op.disjoint_matrix_pullback() else {
        return false;
    };
    if state.untaken[layout.result()].contains(&true) {
        return false;
    }
    let [a, b] = layout.operands();
    let inner = layout.shape().inner;
    let columns = layout.shape().columns;
    let Ok([da, db]) = state.adj.get_disjoint_mut([a.clone(), b.clone()]) else {
        return false;
    };
    // Each da reduction still visits columns in order, each db reduction
    // visits rows in order. Disjoint mutable slices make the two independent.
    for ((x, dx), g) in regs[a]
        .chunks_exact(inner)
        .zip(da.chunks_exact_mut(inner))
        .zip(dst_adj.chunks_exact(columns))
    {
        for ((&value, grad), (w, dw)) in x.iter().zip(dx).zip(
            regs[b.clone()]
                .chunks_exact(columns)
                .zip(db.chunks_exact_mut(columns)),
        ) {
            for ((&seed, &weight), update) in g.iter().zip(w).zip(dw) {
                *grad += seed * weight;
                *update += seed * value;
            }
        }
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn separate_adjoints_preserve_scalar_accumulation_order_and_marks() {
        let regs = [
            1e16, -1., 3., 1e-16, 5., -6., 7., 8., 9., 10., 11., 12., 13., 14., 15., 16.,
        ];
        let seeds = [-2.5, 0.0, 3.0, 1.25, -0.75, 0.0];
        let mut op = LinearOp::MatrixMultiply {
            lhs_start: 0,
            rhs_start: 4,
            dst_start: 10,
            rows: 2,
            inner: 2,
            columns: 3,
            lanes: 1,
        };
        let mut expected = regs;
        for (i, &g) in seeds.iter().enumerate() {
            for k in 0..2 {
                let a = i / 3 * 2 + k;
                let b = 4 + k * 3 + i % 3;
                expected[a] += g * regs[b];
                expected[b] += g * regs[a];
            }
        }
        let mut adj = regs;
        let mut marks = [false; 16];
        marks[2] = true;
        let mut state = Adjoints {
            adj: &mut adj,
            untaken: &mut marks,
        };
        assert!(accumulate(&op, &regs, &seeds, &mut state));
        assert_eq!(
            state.adj.iter().map(|x| x.to_bits()).collect::<Vec<_>>(),
            expected.map(f64::to_bits)
        );
        assert!(state.untaken[2]);
        state.untaken[12] = true;
        assert!(!accumulate(&op, &regs, &seeds, &mut state));
        state.untaken[12] = false;
        if let LinearOp::MatrixMultiply {
            ref mut rhs_start, ..
        } = op
        {
            *rhs_start = 2;
        }
        assert!(!accumulate(&op, &regs, &seeds, &mut state));
        assert_eq!(state.adj, expected);
    }
}
