//! Square systems with row partial pivoting and one right-hand side.

use faer::{
    Conj, MatMut, MatRef, Par,
    dyn_stack::{MemBuffer, MemStack, StackReq},
    linalg::lu::partial_pivoting::{factor, solve},
    perm::Perm,
};
use nalgebra::{DMatrix, DVectorViewMut, Dyn, linalg::LU};
use rumoca_eval_solve::linalg::{DenseLu, DenseMatrix};

use crate::{clear_registers, measure::Backend, problems::Problem};

pub struct Rumoca {
    n: usize,
    lu: Option<DenseLu>,
}

impl Backend for Rumoca {
    const NAME: &'static str = "Rumoca";

    fn prepare(p: &Problem) -> Self {
        Self {
            n: p.case.rows,
            lu: None,
        }
    }

    fn factor(&mut self, values: &[f64]) {
        if let Some(lu) = self.lu.as_mut() {
            assert!(lu.refactor(values));
        } else {
            let lu = DenseMatrix::from_column_major(self.n, self.n, values.to_vec()).lu();
            assert!(lu.is_invertible());
            self.lu = Some(lu);
        }
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        result.copy_from_slice(rhs);
        assert!(self.lu.as_ref().unwrap().solve_mut(result));
    }
}

pub struct Nalgebra {
    n: usize,
    lu: Option<LU<f64, Dyn, Dyn>>,
}

impl Backend for Nalgebra {
    const NAME: &'static str = "nalgebra";

    fn prepare(p: &Problem) -> Self {
        Self {
            n: p.case.rows,
            lu: None,
        }
    }

    fn factor(&mut self, values: &[f64]) {
        let lu = DMatrix::from_column_slice(self.n, self.n, values).lu();
        assert!(lu.is_invertible());
        self.lu = Some(lu);
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        result.copy_from_slice(rhs);
        let mut vector = DVectorViewMut::from_slice(result, self.n);
        assert!(self.lu.as_ref().unwrap().solve_mut(&mut vector));
    }
}

pub struct Faer {
    n: usize,
    values: Vec<f64>,
    scratch: MemBuffer,
    permutation: Option<Perm<usize>>,
}

impl Backend for Faer {
    const NAME: &'static str = "Faer";

    fn prepare(p: &Problem) -> Self {
        let n = p.case.rows;
        let scratch = MemBuffer::new(StackReq::any_of(&[
            factor::lu_in_place_scratch::<usize, f64>(n, n, Par::Seq, Default::default()),
            solve::solve_in_place_scratch::<usize, f64>(n, 1, Par::Seq),
        ]));
        Self {
            n,
            values: vec![0.; n * n],
            scratch,
            permutation: None,
        }
    }

    fn factor(&mut self, values: &[f64]) {
        let n = self.n;
        let (mut forward, mut inverse) = self
            .permutation
            .take()
            .map(Perm::into_arrays)
            .unwrap_or_else(|| (vec![0; n].into_boxed_slice(), vec![0; n].into_boxed_slice()));
        self.values.copy_from_slice(values);
        factor::lu_in_place(
            MatMut::from_column_major_slice_mut(&mut self.values, n, n),
            &mut forward,
            &mut inverse,
            Par::Seq,
            MemStack::new(&mut self.scratch),
            Default::default(),
        );
        clear_registers();
        assert!(
            self.values
                .iter()
                .step_by(n + 1)
                .all(|&v| v.is_finite() && v != 0.)
        );
        self.permutation = Some(Perm::new_checked(forward, inverse, n));
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        result.copy_from_slice(rhs);
        let factors = MatRef::from_column_major_slice(&self.values, self.n, self.n);
        solve::solve_in_place_with_conj(
            factors,
            factors,
            self.permutation.as_ref().unwrap().as_ref(),
            Conj::No,
            MatMut::from_column_major_slice_mut(result, self.n, 1),
            Par::Seq,
            MemStack::new(&mut self.scratch),
        );
        clear_registers();
    }
}
