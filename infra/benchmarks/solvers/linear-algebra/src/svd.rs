//! Thin factors and a common absolute singular-value cutoff. Factor order
//! is immaterial to the minimum-norm solution.

use faer::{ColRef, MatRef, linalg::solvers::Svd};
use nalgebra::{DMatrix, DVectorView, Dyn, linalg::SVD};
use rumoca_eval_solve::linalg::{DenseMatrix, ThinSvd};

use crate::{clear_registers, measure::Backend, problems::Problem};

pub struct Decomposition<T> {
    rows: usize,
    columns: usize,
    cutoff: f64,
    factors: Option<T>,
}

impl<T> Decomposition<T> {
    fn new(p: &Problem) -> Self {
        Self {
            rows: p.case.rows,
            columns: p.case.columns,
            cutoff: p.cutoff,
            factors: None,
        }
    }
}

pub type Rumoca = Decomposition<ThinSvd>;
pub type Nalgebra = Decomposition<SVD<f64, Dyn, Dyn>>;
pub type Faer = Decomposition<Svd<f64>>;

impl Backend for Rumoca {
    const NAME: &'static str = "Rumoca";

    fn prepare(p: &Problem) -> Self {
        Self::new(p)
    }

    fn factor(&mut self, values: &[f64]) {
        let matrix = DenseMatrix::from_column_major(self.rows, self.columns, values.to_vec());
        self.factors = Some(ThinSvd::new(matrix).expect("Jacobi iteration did not converge"));
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        let factors = self.factors.as_ref().unwrap();
        result.copy_from_slice(&factors.solve(rhs, self.cutoff).unwrap());
    }
}

impl Backend for Nalgebra {
    const NAME: &'static str = "nalgebra";

    fn prepare(p: &Problem) -> Self {
        Self::new(p)
    }

    fn factor(&mut self, values: &[f64]) {
        let matrix = DMatrix::from_column_slice(self.rows, self.columns, values);
        self.factors = Some(
            SVD::try_new_unordered(matrix, true, true, f64::EPSILON, 4096)
                .expect("nalgebra SVD did not converge"),
        );
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        let factors = self.factors.as_ref().unwrap();
        let vector = DVectorView::from_slice(rhs, self.rows);
        result.copy_from_slice(factors.solve(&vector, self.cutoff).unwrap().as_slice());
    }
}

impl Backend for Faer {
    const NAME: &'static str = "Faer";

    fn prepare(p: &Problem) -> Self {
        Self::new(p)
    }

    fn factor(&mut self, values: &[f64]) {
        let matrix = MatRef::from_column_major_slice(values, self.rows, self.columns);
        self.factors = Some(matrix.thin_svd().unwrap());
        clear_registers();
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        let factors = self.factors.as_ref().unwrap();
        let mut projected = factors.U().transpose() * ColRef::from_slice(rhs);
        for i in 0..projected.nrows() {
            let sigma = factors.S()[i];
            projected[i] = if sigma > self.cutoff {
                projected[i] / sigma
            } else {
                0.
            };
        }
        result.copy_from_slice(
            (factors.V() * projected)
                .try_as_col_major()
                .unwrap()
                .as_slice(),
        );
        clear_registers();
    }
}
