//! Matrix-free iterative linear solve for the steady-state adjoint.
//!
//! The method is restarted GMRES(m): Y. Saad and M. H. Schultz, "GMRES: a
//! generalized minimal residual algorithm for solving nonsymmetric linear
//! systems", SIAM Journal on Scientific and Statistical Computing 7(3):856-869,
//! 1986, doi:10.1137/0907058. Textbook treatment, including the restart
//! trade-off between memory and the loss of the finite-termination guarantee:
//! Y. Saad, "Iterative Methods for Sparse Linear Systems", 2nd ed., SIAM 2003,
//! chapter 6.
//!
//! Restarted GMRES for a general (nonsymmetric) operator `A`, accessed only
//! through matrix-vector products `v ↦ A·v`. The steady adjoint uses it with the
//! reverse VJP as the `A = (∂f/∂y)ᵀ` operator, so the dense operator is never
//! formed — the win at grid scale, where `(∂f/∂y)ᵀ` is sparse and GMRES converges
//! in far fewer iterations than `n`.
//!
//! GMRES is exact in at most `n` iterations in exact arithmetic, so with the
//! restart length `>= n` the small steady systems solve to machine precision in
//! one cycle; the restart bounds the Krylov basis memory for large `n`.

use crate::numerics::gmres as kernels;

/// Failure modes of a matrix-free solve. Reported (never silently swallowed) so
/// the caller fails loudly rather than returning a wrong adjoint. Generic over
/// the operator's own error `E`, so an operator (e.g. a reverse-VJP) failure
/// propagates with its real message rather than being flattened.
#[derive(Debug)]
pub(crate) enum GmresError<E> {
    /// The matrix-free operator `apply` failed.
    Operator(E),
    /// The operator/right-hand side produced a non-finite value.
    NonFinite,
    /// Inconsistent operator or workspace dimensions.
    Layout,
    /// Did not reach `tol` within the iteration budget; carries the final
    /// relative residual.
    DidNotConverge { relative_residual: f64 },
}

impl<E: std::fmt::Display> std::fmt::Display for GmresError<E> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Operator(error) => write!(f, "{error}"),
            Self::Layout => write!(f, "inconsistent matrix-free solve dimensions"),
            Self::NonFinite => write!(f, "matrix-free solve produced a non-finite value"),
            Self::DidNotConverge { relative_residual } => write!(
                f,
                "matrix-free GMRES did not converge: relative residual {relative_residual:.3e}"
            ),
        }
    }
}

/// Tuning for [`gmres`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct GmresConfig {
    /// Convergence threshold on the residual relative to `‖b‖`.
    pub tol: f64,
    /// Krylov subspace size per restart cycle (capped to `n`).
    pub restart: usize,
    /// Maximum number of restart cycles.
    pub max_restarts: usize,
}

impl Default for GmresConfig {
    fn default() -> Self {
        let (tol, restart, cycles) =
            kernels::array_defaults().expect("constant GMRES configuration");
        Self {
            tol,
            restart: usize::try_from(restart).expect("GMRES basis size"),
            max_restarts: usize::try_from(cycles).expect("GMRES cycle count"),
        }
    }
}

/// Solve `A x = b` for `x` with restarted GMRES, where `apply(v, out)` computes
/// `out = A·v`. `A` is `n × n` with `n = b.len()`. Returns the solution, or an
/// error carrying the final residual if it does not converge.
pub(crate) fn gmres<F, E>(
    apply: F,
    b: &[f64],
    config: GmresConfig,
) -> Result<Vec<f64>, GmresError<E>>
where
    F: FnMut(&[f64], &mut [f64]) -> Result<(), E>,
{
    gmres_with_start(apply, b, config, |_| Ok(()))
}

/// The starting iterate must pass the same true residual check as a Krylov step.
pub(crate) fn gmres_with_start<F, E>(
    mut apply: F,
    b: &[f64],
    config: GmresConfig,
    start: impl FnOnce(&mut [f64]) -> Result<(), E>,
) -> Result<Vec<f64>, GmresError<E>>
where
    F: FnMut(&[f64], &mut [f64]) -> Result<(), E>,
{
    let n = b.len();
    let mut x = vec![0.0_f64; n];
    if n == 0 {
        return Ok(x);
    }
    let (reference, valid) = kernels::array_length(n, b).ok_or(GmresError::Layout)?;
    require_valid(valid)?;
    if reference == 0.0 {
        return Ok(x);
    }
    start(&mut x).map_err(GmresError::Operator)?;
    let mut work = vec![0.0; n];
    let mut space = KrylovSpace::new(config.restart.clamp(1, n));
    for cycle in 0..=config.max_restarts {
        // Never commit the rotation estimate. One actual product verifies a
        // candidate and also seeds the next cycle if a restart is needed.
        apply(&x, &mut work).map_err(GmresError::Operator)?;
        let last = cycle == config.max_restarts;
        space.basis.resize(n, 0.);
        let (beta, relative_residual, converged, valid) =
            kernels::array_residual(n, b, &work, reference, config.tol, last, &mut space.basis)
                .ok_or(GmresError::Layout)?;
        require_valid(valid)?;
        if converged {
            return Ok(x);
        }
        if last {
            return Err(GmresError::DidNotConverge { relative_residual });
        }
        space.rhs[0] = beta;
        space.run(&mut apply, &mut work, &mut x, reference, config.tol)?;
    }
    unreachable!("the last cycle verifies the true residual")
}

/// Retain the allocated columns across restarts. The basis and triangular
/// factor grow only as far as the current solve actually needs them.
struct KrylovSpace {
    basis: Vec<f64>,
    rotations: Vec<f64>,
    rhs: Vec<f64>,
    upper: Vec<f64>,
    coefficients: Vec<f64>,
}

impl KrylovSpace {
    fn new(limit: usize) -> Self {
        Self {
            basis: Vec::new(),
            rotations: vec![0.; 2 * (limit + 1)],
            rhs: vec![0.; limit + 1],
            upper: Vec::new(),
            coefficients: vec![0.; limit],
        }
    }

    fn run<F, E>(
        &mut self,
        apply: &mut F,
        product: &mut [f64],
        solution: &mut [f64],
        reference: f64,
        tolerance: f64,
    ) -> Result<(), GmresError<E>>
    where
        F: FnMut(&[f64], &mut [f64]) -> Result<(), E>,
    {
        let width = solution.len();
        let stride = self.rhs.len();
        self.upper.clear();
        for columns in 1..=self.coefficients.len() {
            let vector = &self.basis[self.basis.len() - width..];
            apply(vector, product).map_err(GmresError::Operator)?;
            let start = self.upper.len();
            self.upper.resize(start + stride, 0.);
            let (finished, valid) = kernels::array_arnoldi(
                (width, columns, stride),
                &self.basis,
                product,
                &mut self.rotations,
                &mut self.rhs,
                reference,
                tolerance,
                &mut self.upper[start..],
            )
            .ok_or(GmresError::Layout)?;
            require_valid(valid)?;
            if finished || columns == self.coefficients.len() {
                let solved = kernels::array_correct(
                    (width, columns, stride),
                    &self.basis,
                    &self.rhs,
                    &self.upper,
                    solution,
                    &mut self.coefficients[..columns],
                )
                .ok_or(GmresError::Layout)?;
                return require_valid(solved);
            }
            self.basis.extend_from_slice(product);
        }
        Err(GmresError::Layout)
    }
}

fn require_valid<E>(valid: bool) -> Result<(), GmresError<E>> {
    valid.then_some(()).ok_or(GmresError::NonFinite)
}

#[cfg(test)]
mod tests {
    use super::*;

    // Apply a dense matrix (row-major) as the matrix-free operator. The operator
    // cannot fail, so its error type is `Infallible`.
    fn dense_apply(
        matrix: &[Vec<f64>],
    ) -> impl Fn(&[f64], &mut [f64]) -> Result<(), std::convert::Infallible> + '_ {
        move |v: &[f64], out: &mut [f64]| {
            for (row, matrix_row) in matrix.iter().enumerate() {
                out[row] = matrix_row.iter().zip(v).map(|(a, b)| a * b).sum();
            }
            Ok(())
        }
    }

    #[test]
    fn gmres_solves_nonsymmetric_system() {
        // A nonsymmetric, well-conditioned 3x3 system.
        let a = vec![
            vec![4.0, 1.0, 0.0],
            vec![-1.0, 3.0, 1.0],
            vec![0.0, 2.0, 5.0],
        ];
        let x_true = [1.0_f64, -2.0, 0.5];
        let mut b = vec![0.0; 3];
        dense_apply(&a)(&x_true, &mut b).unwrap();

        let x = gmres(dense_apply(&a), &b, GmresConfig::default()).expect("converge");
        for (got, want) in x.iter().zip(&x_true) {
            assert!((got - want).abs() < 1.0e-9, "got {got}, want {want}");
        }
    }

    #[test]
    fn gmres_checks_the_start_and_corrects_an_inaccurate_guess() {
        let a = vec![vec![2.0, 1.0], vec![0.0, 3.0]];
        for initial in [[1.0, 2.0], [9.0, -1.0]] {
            let mut calls = 0;
            let x = gmres_with_start(
                |v, out| {
                    calls += 1;
                    dense_apply(&a)(v, out)
                },
                &[4.0, 6.0],
                GmresConfig::default(),
                |guess| {
                    guess.copy_from_slice(&initial);
                    Ok(())
                },
            )
            .unwrap();
            assert!((x[0] - 1.0).abs() < 1e-12 && (x[1] - 2.0).abs() < 1e-12);
            assert_eq!(calls == 1, initial == [1.0, 2.0]);
        }
    }

    #[test]
    fn rescaling_the_operator_preserves_the_second_krylov_direction() {
        for scale in [1.0, 1.0e-20, 1.0e20] {
            let a = vec![vec![3.0 * scale, scale], vec![4.0 * scale, 2.0 * scale]];
            let config = GmresConfig {
                max_restarts: 1,
                ..GmresConfig::default()
            };
            let x = gmres(dense_apply(&a), &[1.0, 0.0], config).expect("two independent columns");
            assert!((scale * x[0] - 1.0).abs() < 1e-12);
            assert!((scale * x[1] + 2.0).abs() < 1e-12);
        }
    }

    #[test]
    fn a_restart_uses_the_observed_residual_and_reuses_the_basis_buffers() {
        let a = vec![vec![2.0, 0.0], vec![0.0, 3.0]];
        let mut config = GmresConfig {
            restart: 1,
            max_restarts: 1,
            ..GmresConfig::default()
        };
        let rhs = [2.0, 3.0];
        let refused = gmres(dense_apply(&a), &rhs, config);
        assert!(
            matches!(refused, Err(GmresError::DidNotConverge { relative_residual }) if relative_residual > 0.1)
        );
        config.max_restarts = 24;
        let x = gmres(dense_apply(&a), &rhs, config).expect("one-vector restarts converge");
        assert!(x.iter().all(|value| (value - 1.0).abs() < 1e-9));
    }

    #[test]
    fn failures_and_nonfinite_products_cannot_publish_a_solution() {
        let defaults = GmresConfig::default();
        let error = gmres(|_, _| Err("unavailable"), &[1.0], defaults);
        assert!(matches!(error, Err(GmresError::Operator("unavailable"))));
        for value in [0., f64::NAN, f64::INFINITY] {
            let matrix = vec![vec![value]];
            assert!(matches!(
                gmres(dense_apply(&matrix), &[1.0], defaults),
                Err(GmresError::NonFinite)
            ));
        }
    }

    #[test]
    fn gmres_zero_rhs_is_zero() {
        let a = vec![vec![2.0, 0.0], vec![0.0, 3.0]];
        let x = gmres(dense_apply(&a), &[0.0, 0.0], GmresConfig::default()).expect("zero");
        assert_eq!(x, vec![0.0, 0.0]);
    }

    #[test]
    fn gmres_solves_scaled_nonsingular_system() {
        let a = vec![vec![1.0e-20]];
        let x = gmres(dense_apply(&a), &[1.0], GmresConfig::default())
            .expect("nonzero scaled operator should solve");

        assert_eq!(x.len(), 1);
        assert!((x[0] - 1.0e20).abs() <= 1.0e6);
        let mut applied = [0.0];
        dense_apply(&a)(&x, &mut applied).expect("operator");
        assert!((applied[0] - 1.0).abs() <= 1.0e-12);
    }
}
