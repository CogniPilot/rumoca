mod controls;
mod linearization;
mod outside_coefficient;
mod promotion;
mod seed;

use super::*;

const DIMENSION: usize = 24;
type ResidualOverride = fn(&[f64], &mut [f64]);

struct CyclicAffine {
    matrix: DenseMatrix,
    rhs: Vec<f64>,
    plan: solve::AlgebraicProjectionPlan,
    structures: solve::ContinuousStructuralArtifacts,
    full_solves: Cell<usize>,
    cache: std::cell::RefCell<SparseNewtonCache>,
    residual_override: Option<ResidualOverride>,
    invalid_torn_correction: bool,
}

impl CyclicAffine {
    fn new(zero_pivots: &[usize], expected: &[f64]) -> Self {
        let mut matrix = DenseMatrix::zeros(DIMENSION, DIMENSION);
        for row in 0..DIMENSION - 1 {
            matrix[(row, row)] = if zero_pivots.contains(&row) { 0.0 } else { 1.0 };
            matrix[(row, row + 1)] = -1.0;
        }
        matrix[(DIMENSION - 1, 0)] = 1.0;
        matrix[(DIMENSION - 1, DIMENSION - 1)] = 1.0;
        let rhs = matrix.mul_vector(expected);
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: (0..DIMENSION).collect(),
                y_indices: (0..DIMENSION).collect(),
                tearing: Some(solve::BlockTearing {
                    tear_y_indices: vec![DIMENSION - 1],
                    residual_rows: vec![DIMENSION - 1],
                    causal_steps: (0..DIMENSION - 1)
                        .rev()
                        .map(|row| solve::CausalStep {
                            row,
                            y_index: row,
                            ..Default::default()
                        })
                        .collect(),
                }),
                alternate_charts: Vec::new(),
            }])
            .into(),
        };
        let dependencies = (0..DIMENSION)
            .map(|row| vec![row, (row + 1) % DIMENSION])
            .collect::<Vec<_>>();
        Self::from_system(matrix, rhs, plan, dependencies)
    }

    fn from_system(
        matrix: DenseMatrix,
        rhs: Vec<f64>,
        plan: solve::AlgebraicProjectionPlan,
        dependencies: Vec<Vec<usize>>,
    ) -> Self {
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("TornAffine.mo"),
            0,
            1,
        );
        let pattern = solve::StructuralPattern::from_row_dependencies(
            DIMENSION,
            DIMENSION,
            &dependencies,
            solve::PatternProvenance::derived(
                solve::PatternDerivation::DependencyPropagation,
                span,
            )
            .unwrap(),
        )
        .unwrap();
        let primal = source_programs(&matrix, &rhs, false, span);
        let directional = source_programs(&matrix, &rhs, true, span);
        let structures = solve::ContinuousStructuralArtifacts::derived(
            None,
            vec![pattern],
            vec![false],
            None,
            vec![],
            None,
        )
        .with_algebraic_output_evaluations(&plan, &primal, &directional, &directional);
        Self {
            matrix,
            rhs,
            plan,
            structures,
            full_solves: Cell::new(0),
            cache: Default::default(),
            residual_override: None,
            invalid_torn_correction: false,
        }
    }
}

fn source_programs(
    matrix: &DenseMatrix,
    rhs: &[f64],
    directional: bool,
    span: rumoca_core::Span,
) -> solve::ScalarProgramBlock {
    let rows = (0..DIMENSION)
        .map(|row| {
            let mut ops = vec![solve::LinearOp::Const {
                dst: 0,
                value: if directional { 0.0 } else { -rhs[row] },
            }];
            let mut sum = 0;
            for column in (0..DIMENSION).filter(|&column| matrix[(row, column)] != 0.0) {
                let base = ops.len() as u32;
                ops.push(if directional {
                    solve::LinearOp::LoadSeed {
                        dst: base,
                        index: column,
                    }
                } else {
                    solve::LinearOp::LoadY {
                        dst: base,
                        index: column,
                    }
                });
                ops.push(solve::LinearOp::Const {
                    dst: base + 1,
                    value: matrix[(row, column)],
                });
                ops.push(solve::LinearOp::Binary {
                    dst: base + 2,
                    op: solve::BinaryOp::Mul,
                    lhs: base,
                    rhs: base + 1,
                });
                ops.push(solve::LinearOp::Binary {
                    dst: base + 3,
                    op: solve::BinaryOp::Add,
                    lhs: sum,
                    rhs: base + 2,
                });
                sum = base + 3;
            }
            ops.push(solve::LinearOp::StoreOutput { src: sum });
            ops
        })
        .collect();
    solve::ScalarProgramBlock::with_program_spans(rows, vec![span; DIMENSION]).unwrap()
}

impl ImplicitProjectionModel for CyclicAffine {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for ((slot, value), b) in out.iter_mut().zip(self.matrix.mul_vector(y)).zip(&self.rhs) {
            *slot = value - b;
        }
        if let Some(evaluate) = self.residual_override {
            evaluate(y, out);
        }
        Ok(())
    }
    fn eval_jacobian_v(
        &self,
        _: &[f64],
        _: &[f64],
        _: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out.copy_from_slice(&self.matrix.mul_vector(v));
        Ok(())
    }
    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row))
    }
    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }
    fn algebraic_projection_block_is_affine(&self, _: usize) -> bool {
        true
    }
    fn algebraic_projection_block_structure(
        &self,
        _: usize,
    ) -> Option<&solve::ColoredJacobianStructure> {
        self.structures.algebraic_projection().first()
    }
    fn solve_algebraic_newton_delta(
        &self,
        _: usize,
        system: ScaledNewtonSystem<'_>,
        out: &mut Vec<f64>,
    ) -> Option<()> {
        self.full_solves.set(self.full_solves.get() + 1);
        system.solve_into(None, out)
    }

    fn solve_affine_torn_delta(
        &self,
        _: usize,
        system: ScaledNewtonSystem<'_>,
        out: &mut Vec<f64>,
    ) -> Option<()> {
        if self.invalid_torn_correction {
            *out = vec![0.0; DIMENSION];
            return Some(());
        }
        scaled_newton_delta_with_tearing(
            system,
            &mut self.cache.borrow_mut(),
            self.structures.algebraic_projection()[0].affine_elimination()?,
        )
        .map(|delta| *out = delta)
    }
}

fn project_cycle(zero_pivots: &[usize]) -> CyclicAffine {
    let expected = (0..DIMENSION)
        .map(|row| 1.0 + row as f64 / 8.0)
        .collect::<Vec<_>>();
    let model = CyclicAffine::new(zero_pivots, &expected);
    let mut y = vec![-10.0; DIMENSION];
    project_algebraics_with_plan_certified(
        &model,
        &model.plan,
        &mut y,
        AlgebraicProjectionArgs {
            parameters: &[],
            time: 0.0,
            state_count: 0,
            tolerance: 1e-10,
        },
        ALGEBRAIC_PROJECTION_MAX_ITERS,
    )
    .unwrap();
    for (actual, expected) in y.iter().zip(expected.iter()) {
        assert!((actual - expected).abs() < 1e-9);
    }
    model
}

#[test]
fn affine_cycle_eliminates_causal_coordinates_before_factorization() {
    assert_eq!(project_cycle(&[]).full_solves.get(), 0);
}

#[test]
fn a_zero_causal_pivot_is_promoted_in_place_without_the_full_solve() {
    assert_eq!(project_cycle(&[7]).full_solves.get(), 0);
}

#[test]
fn fully_unsuitable_causal_partition_preserves_the_full_system_solve() {
    assert!(
        project_cycle(&(0..DIMENSION - 1).collect::<Vec<_>>())
            .full_solves
            .get()
            > 0
    );
}
