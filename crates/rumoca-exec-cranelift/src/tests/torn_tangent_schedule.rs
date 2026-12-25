//! A torn block's tangent issued as a coefficient and a column program runs
//! natively, the column once per tear, and reproduces the per-row tangent bit
//! for bit: its Jacobian and its stop at a non-finite coefficient. So does the
//! one program a lone tear is issued as.
use super::*;
use rumoca_eval_solve::{
    EvalSolveError, RowEvalContext, TangentPoint, TornTangentEvaluator, TornTangentJacobian,
    TornTangentProgram, eval_torn_tangent_schedule,
};
use rumoca_ir_solve::{BinaryOp, LinearOp as L};

const Y: usize = 5;

fn binary(dst: u32, op: BinaryOp, lhs: u32, rhs: u32) -> L {
    L::Binary { dst, op, lhs, rhs }
}

/// Tangents of a torn block over Y = (tears y0, y1; steps y2, y3; y4
/// outside the block), one program per implicit row:
///
/// * row 0, `2 y2 - y0^2`: `2 d2 - 2 (y0 d0)`, read through a dual tensor load;
/// * row 1, `(1 + 0 y4) y3 - y2 y1`: a coefficient that is not finite when
///   `y4` is infinite;
/// * row 2, `y3 - y0 + p0 y2`, and row 3, `y1 - p1`: the reduced rows.
fn jvp() -> ScalarProgramBlock {
    let row0 = vec![
        L::TensorLoad {
            dst_start: 0,
            input: rumoca_ir_solve::TensorInputKind::Y,
            input_start: 0,
            count: 3,
            seed_start: Some(0),
            lanes: 2,
        },
        L::Const { dst: 6, value: 2.0 },
        binary(7, BinaryOp::Mul, 6, 5),
        binary(8, BinaryOp::Mul, 0, 1),
        binary(9, BinaryOp::Mul, 6, 8),
        binary(10, BinaryOp::Sub, 7, 9),
        L::StoreOutput { src: 10 },
    ];
    let row1 = vec![
        L::Const { dst: 0, value: 1.0 },
        L::LoadY { dst: 1, index: 4 },
        L::Const { dst: 2, value: 0.0 },
        binary(3, BinaryOp::Mul, 2, 1),
        binary(4, BinaryOp::Add, 0, 3),
        L::LoadSeed { dst: 5, index: 3 },
        binary(6, BinaryOp::Mul, 4, 5),
        L::LoadY { dst: 7, index: 3 },
        L::LoadSeed { dst: 8, index: 4 },
        binary(9, BinaryOp::Mul, 2, 8),
        binary(10, BinaryOp::Mul, 7, 9),
        binary(11, BinaryOp::Add, 6, 10),
        L::LoadSeed { dst: 12, index: 2 },
        L::LoadY { dst: 13, index: 1 },
        binary(14, BinaryOp::Mul, 12, 13),
        L::LoadY { dst: 15, index: 2 },
        L::LoadSeed { dst: 16, index: 1 },
        binary(17, BinaryOp::Mul, 15, 16),
        binary(18, BinaryOp::Add, 14, 17),
        binary(19, BinaryOp::Sub, 11, 18),
        L::StoreOutput { src: 19 },
    ];
    let row2 = vec![
        L::LoadSeed { dst: 0, index: 3 },
        L::LoadSeed { dst: 1, index: 0 },
        binary(2, BinaryOp::Sub, 0, 1),
        L::LoadP { dst: 3, index: 0 },
        L::LoadSeed { dst: 4, index: 2 },
        binary(5, BinaryOp::Mul, 3, 4),
        binary(6, BinaryOp::Add, 2, 5),
        L::StoreOutput { src: 6 },
    ];
    let row3 = vec![L::LoadSeed { dst: 0, index: 1 }, L::StoreOutput { src: 0 }];
    ScalarProgramBlock::with_program_spans(
        vec![row0, row1, row2, row3],
        (0..4).map(|_| fixture_span()).collect(),
    )
    .unwrap()
}

fn tearing() -> rumoca_ir_solve::BlockTearing {
    rumoca_ir_solve::BlockTearing {
        tear_y_indices: vec![0, 1],
        residual_rows: vec![2, 3],
        causal_steps: [(0, 2), (1, 3)]
            .into_iter()
            .map(|(row, y_index)| rumoca_ir_solve::CausalStep {
                row,
                y_index,
                ..Default::default()
            })
            .collect(),
    }
}

/// The same steps under the tear y0 alone, with y1 held outside the block.
fn lone_tearing() -> rumoca_ir_solve::BlockTearing {
    rumoca_ir_solve::BlockTearing {
        tear_y_indices: vec![0],
        residual_rows: vec![2],
        ..tearing()
    }
}

struct Case {
    jvp: ScalarProgramBlock,
    plan: rumoca_ir_solve::TornTangentPlan,
    schedule: rumoca_ir_solve::TornTangentSchedule,
    coefficients: Option<CompiledAssignmentSchedule>,
    column: CompiledAssignmentSchedule,
}

impl Case {
    fn new() -> Self {
        Self::over(&tearing(), Y)
    }

    fn lone() -> Self {
        let case = Self::over(&lone_tearing(), Y);
        assert!(case.coefficients.is_none(), "one program for one tear");
        case
    }

    /// The case issued for a solver Y of `y_len` values, of which the rows
    /// read only the first `Y`.
    fn over(tearing: &rumoca_ir_solve::BlockTearing, y_len: usize) -> Self {
        let jvp = jvp();
        let plan = rumoca_ir_solve::TornTangentPlan::derive_directional(tearing, &jvp).unwrap();
        let schedule = plan.issue_schedule(&jvp, y_len).unwrap();
        let compile = |rows: &rumoca_ir_solve::IssuedAssignmentRows| {
            compile_assignment_schedule_with_pure_calls(
                rows.rows().programs(),
                rows.targets(),
                rows.seed().map(|seed| seed.start),
                &compile_pure_call_table(&Default::default()).unwrap(),
            )
            .unwrap()
        };
        let coefficients = schedule.coefficients().map(compile);
        let column = compile(schedule.column());
        Self {
            jvp,
            plan,
            schedule,
            coefficients,
            column,
        }
    }

    fn per_row(&self, y: &[f64], p: &[f64]) -> Option<TornTangentJacobian> {
        TornTangentEvaluator::new(self.plan.clone(), &self.jvp)
            .unwrap()
            .eval(TangentPoint {
                y,
                p,
                t: 0.0,
                context: RowEvalContext::default(),
            })
            .unwrap()
    }

    fn scheduled(&self, y: &[f64], p: &[f64]) -> Option<TornTangentJacobian> {
        let mut slots = vec![0.0; self.schedule.slots().total];
        slots[..Y].copy_from_slice(y);
        let jacobian = self.scheduled_over(&mut slots, p);
        assert_eq!(
            bits(&slots[..Y]),
            bits(y),
            "the schedule never writes the point"
        );
        jacobian
    }

    /// One evaluation over `slots`, which hold the point.
    fn scheduled_over(&self, slots: &mut [f64], p: &[f64]) -> Option<TornTangentJacobian> {
        eval_torn_tangent_schedule(&self.schedule, slots, &mut |program, slots| {
            match program {
                TornTangentProgram::Coefficients => self.coefficients.as_ref().unwrap(),
                TornTangentProgram::Column => &self.column,
            }
            .call(slots, p, 0.0)
            .map_err(|error| EvalSolveError::InvalidRow {
                message: error.to_string(),
                span: None,
            })
        })
        .unwrap()
    }
}

/// The rows read only the point slots the schedule names: in a longer solver
/// Y, with every other point slot poisoned, a call has the bits of the call
/// over the block's own point.
#[test]
fn a_call_reads_only_the_point_slots_the_schedule_names() {
    let wide = Case::over(&tearing(), Y + 3);
    let block_point = std::iter::once(0..Y).collect::<Vec<_>>();
    assert_eq!(wide.schedule.point_reads(), Some(block_point.as_slice()));
    let (y, p) = ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]);
    let mut slots = vec![0.0; wide.schedule.slots().total];
    slots[..Y].copy_from_slice(&y);
    slots[Y..Y + 3].fill(f64::NAN);
    let named = wide.scheduled_over(&mut slots, &p).expect("a finite point");
    let whole = Case::new().scheduled(&y, &p).expect("a finite point");
    assert_eq!(bits(&named.residual), bits(&whole.residual));
    assert_eq!(bits(&named.recovered), bits(&whole.recovered));
}

/// Every evaluation leaves the seed slots zero, one stopped by a non-finite
/// coefficient included, so the next over the same slots, with only the point
/// set, has the bits of one over fresh slots.
#[test]
fn an_evaluation_resets_its_seeds_for_the_next_one() {
    evaluations_reset_their_seeds(&Case::new());
    evaluations_reset_their_seeds(&Case::lone());
}

fn evaluations_reset_their_seeds(case: &Case) {
    let layout = case.schedule.slots();
    let mut slots = vec![0.0; layout.total];
    for (y, p) in [
        ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]),
        ([-2.5, -1.25, -1.5, 4.0, 7.0], [-3.0, 0.25]),
        ([0.75, -1.25, 1.5, 4.0, f64::NAN], [0.5, 0.25]),
        ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]),
    ] {
        slots[..Y].copy_from_slice(&y);
        let again = case.scheduled_over(&mut slots, &p);
        assert!(
            slots[layout.seed..layout.coefficient]
                .iter()
                .all(|seed| seed.to_bits() == 0),
            "seeds after an evaluation"
        );
        let fresh = case.scheduled(&y, &p);
        let bits = |jacobian: Option<TornTangentJacobian>| {
            jacobian.map(|jacobian| (bits(&jacobian.residual), bits(&jacobian.recovered)))
        };
        assert_eq!(bits(again), bits(fresh));
    }
}

fn bits(values: &[f64]) -> Vec<u64> {
    values.iter().map(|value| value.to_bits()).collect()
}

#[test]
fn the_seeded_schedule_has_the_per_row_jacobian_bits() {
    schedule_has_the_per_row_bits(&Case::new());
    schedule_has_the_per_row_bits(&Case::lone());
}

fn schedule_has_the_per_row_bits(case: &Case) {
    for y0 in [0.0, -0.0, 0.75, -2.5, f64::MIN_POSITIVE] {
        for y2 in [1.5, -1.5, 0.0, -0.0] {
            for p0 in [0.5, -3.0] {
                let y = [y0, -1.25, y2, 4.0, 7.0];
                let p = [p0, 0.25];
                let expected = case.per_row(&y, &p).unwrap();
                let actual = case.scheduled(&y, &p).unwrap();
                assert_eq!(
                    (bits(&actual.residual), bits(&actual.recovered)),
                    (bits(&expected.residual), bits(&expected.recovered)),
                    "y = {y:?}, p = {p:?}"
                );
            }
        }
    }
}

#[test]
fn a_non_finite_coefficient_stops_like_the_per_row_tangent() {
    for case in [Case::new(), Case::lone()] {
        for y4 in [f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
            let y = [0.75, -1.25, 1.5, 4.0, y4];
            let p = [0.5, 0.25];
            assert!(case.per_row(&y, &p).is_none());
            assert!(case.scheduled(&y, &p).is_none());
        }
    }
}

/// A lone tear's program faults after it commits its coefficients: one that is
/// not finite still answers first, as it stops the per-row tangent there; else
/// the fault stands. Coefficients left uncommitted are a defect.
#[test]
fn a_lone_tear_reads_its_coefficients_before_its_fault() {
    let case = Case::lone();
    let layout = case.schedule.slots();
    let outcome = |coefficient: f64, progress: f64, called: Result<(), EvalSolveError>| {
        let mut slots = vec![0.0; layout.total];
        let result = eval_torn_tangent_schedule(&case.schedule, &mut slots, &mut |_, slots| {
            slots[layout.coefficient..layout.recovered].fill(coefficient);
            slots[layout.progress] = progress;
            called.clone()
        });
        assert!(
            slots[layout.seed..layout.coefficient]
                .iter()
                .all(|seed| *seed == 0.0)
        );
        result.map(|jacobian| jacobian.is_some())
    };
    let fault = || {
        Err(EvalSolveError::InvalidRow {
            message: "fault".to_string(),
            span: None,
        })
    };
    assert!(!outcome(f64::NAN, 2.0, fault()).unwrap());
    assert!(
        outcome(1.0, 2.0, fault())
            .unwrap_err()
            .to_string()
            .contains("fault")
    );
    assert!(outcome(1.0, 2.0, Ok(())).unwrap());
    let partial = outcome(1.0, 1.0, Ok(())).unwrap_err().to_string();
    assert!(
        partial.contains("before committing every coefficient"),
        "{partial}"
    );
}
