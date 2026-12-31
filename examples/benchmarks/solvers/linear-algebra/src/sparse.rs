//! General nonsymmetric sparse LU. Both implementations reuse their fixed
//! pattern, symbolic analysis, numerical storage and solver workspace.

use faer::{
    Conj, MatMut, Par,
    dyn_stack::{MemBuffer, MemStack, StackReq},
    sparse::{
        SparseColMat, Triplet,
        linalg::lu::{LuRef, NumericLu, SymbolicLu, factorize_symbolic_lu},
    },
};
use rumoca_solver::sparse_lu::SparseLuSystem;

use crate::{clear_registers, measure::Backend, problems::Problem};

pub struct Rumoca(SparseLuSystem);

impl Backend for Rumoca {
    const NAME: &'static str = "Rumoca";

    fn prepare(p: &Problem) -> Self {
        Self(SparseLuSystem::new(p.case.rows, p.coordinates.iter().copied()).unwrap())
    }

    fn validate_layout(&self, p: &Problem) {
        assert_eq!(self.0.coordinates(), p.coordinates);
    }

    fn factor(&mut self, values: &[f64]) {
        self.0.fill(|i, _, _| values[i]);
        assert!(self.0.refactor_if_changed());
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        result.copy_from_slice(rhs);
        assert!(self.0.solve_in_place(result));
    }
}

pub struct Faer {
    matrix: SparseColMat<usize, f64>,
    symbolic: SymbolicLu<usize>,
    numeric: Option<NumericLu<usize, f64>>,
    scratch: MemBuffer,
}

impl Backend for Faer {
    const NAME: &'static str = "Faer";

    fn prepare(p: &Problem) -> Self {
        let n = p.case.rows;
        let triplets = p
            .coordinates
            .iter()
            .map(|&(i, j)| Triplet::new(i, j, 0.))
            .collect::<Vec<_>>();
        let matrix = SparseColMat::try_new_from_triplets(n, n, &triplets).unwrap();
        let symbolic = factorize_symbolic_lu(matrix.symbolic(), Default::default()).unwrap();
        let scratch = MemBuffer::new(StackReq::any_of(&[
            symbolic.factorize_numeric_lu_scratch::<f64>(Par::Seq, Default::default()),
            symbolic.solve_in_place_scratch::<f64>(1, Par::Seq),
        ]));
        Self {
            matrix,
            symbolic,
            numeric: None,
            scratch,
        }
    }

    fn validate_layout(&self, p: &Problem) {
        let symbolic = self.matrix.symbolic();
        let order =
            (0..p.case.columns).flat_map(|j| symbolic.row_idx_of_col(j).map(move |i| (i, j)));
        assert!(order.eq(p.coordinates.iter().copied()));
    }

    fn factor(&mut self, values: &[f64]) {
        self.matrix.val_mut().copy_from_slice(values);
        let mut numeric = self.numeric.take().unwrap_or_default();
        self.symbolic
            .factorize_numeric_lu(
                &mut numeric,
                self.matrix.as_ref(),
                Par::Seq,
                MemStack::new(&mut self.scratch),
                Default::default(),
            )
            .unwrap();
        clear_registers();
        self.numeric = Some(numeric);
    }

    fn solve(&mut self, rhs: &[f64], result: &mut [f64]) {
        result.copy_from_slice(rhs);
        // Only a successful refactor of the immutable pattern issues this value.
        let factor = LuRef::new_unchecked(&self.symbolic, self.numeric.as_ref().unwrap());
        factor.solve_in_place_with_conj(
            Conj::No,
            MatMut::from_column_major_slice_mut(result, rhs.len(), 1),
            Par::Seq,
            MemStack::new(&mut self.scratch),
        );
        clear_registers();
    }
}
