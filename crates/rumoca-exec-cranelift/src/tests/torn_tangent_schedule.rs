//! A torn block's tangent issued as one seeded assignment schedule runs as
//! one native call and reproduces the per-row tangent bit for bit: its
//! Jacobian and its stop at a non-finite coefficient.
use super::*;
use rumoca_eval_solve::{
    EvalSolveError, RowEvalContext, TangentPoint, TornTangentEvaluator, TornTangentJacobian,
    torn_tangent_schedule_outcome,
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

struct Case {
    jvp: ScalarProgramBlock,
    plan: rumoca_ir_solve::TornTangentPlan,
    schedule: rumoca_ir_solve::TornTangentSchedule,
    compiled: CompiledAssignmentSchedule,
}

impl Case {
    fn new() -> Self {
        Self::over(Y)
    }

    /// The case issued for a solver Y of `y_len` values, of which the rows
    /// read only the first `Y`.
    fn over(y_len: usize) -> Self {
        let jvp = jvp();
        let plan = rumoca_ir_solve::TornTangentPlan::derive_directional(&tearing(), &jvp).unwrap();
        let schedule = plan.issue_schedule(&jvp, y_len).unwrap();
        let rows = schedule.rows();
        let compiled = compile_assignment_schedule_with_pure_calls(
            rows.rows().programs(),
            rows.targets(),
            rows.seed().map(|seed| seed.start),
            &compile_pure_call_table(&Default::default()).unwrap(),
        )
        .unwrap();
        Self {
            jvp,
            plan,
            schedule,
            compiled,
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
        let called =
            self.compiled
                .call(&mut slots, p, 0.0)
                .map_err(|error| EvalSolveError::InvalidRow {
                    message: error.to_string(),
                    span: None,
                });
        assert_eq!(
            bits(&slots[..Y]),
            bits(y),
            "the schedule never writes the point"
        );
        torn_tangent_schedule_outcome(&self.schedule, &slots, called).unwrap()
    }

    /// One call over `slots` as a previous call left them, with only the
    /// point and `progress` set by the host.
    fn scheduled_again(&self, slots: &mut [f64], y: &[f64], p: &[f64]) -> TornTangentJacobian {
        slots[..Y].copy_from_slice(y);
        slots[self.schedule.slots().progress] = 0.0;
        self.compiled.call(slots, p, 0.0).unwrap();
        torn_tangent_schedule_outcome::<EvalSolveError>(&self.schedule, slots, Ok(()))
            .unwrap()
            .expect("a finite point")
    }
}

/// The rows read only the point slots the schedule names: in a longer solver
/// Y, with every other point slot poisoned, a call has the bits of the call
/// over the block's own point.
#[test]
fn a_call_reads_only_the_point_slots_the_schedule_names() {
    let wide = Case::over(Y + 3);
    let block_point = std::iter::once(0..Y).collect::<Vec<_>>();
    assert_eq!(wide.schedule.point_reads(), Some(block_point.as_slice()));
    let (y, p) = ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]);
    let mut slots = vec![0.0; wide.schedule.slots().total];
    slots[..Y].copy_from_slice(&y);
    slots[Y..Y + 3].fill(f64::NAN);
    wide.compiled.call(&mut slots, &p, 0.0).unwrap();
    let named = torn_tangent_schedule_outcome::<EvalSolveError>(&wide.schedule, &slots, Ok(()))
        .unwrap()
        .expect("a finite point");
    let whole = Case::new().scheduled(&y, &p).expect("a finite point");
    assert_eq!(bits(&named.residual), bits(&whole.residual));
    assert_eq!(bits(&named.recovered), bits(&whole.recovered));
}

/// A complete call leaves every seed slot zero, so the next call over the
/// same slots, with only the point and `progress` set, has the bits of a call
/// over fresh slots.
#[test]
fn a_complete_call_resets_its_seeds_for_the_next_one() {
    let case = Case::new();
    assert!(case.schedule.resets_seeds());
    let layout = case.schedule.slots();
    let mut slots = vec![0.0; layout.total];
    for (y, p) in [
        ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]),
        ([-2.5, -1.25, -1.5, 4.0, 7.0], [-3.0, 0.25]),
        ([0.75, -1.25, 1.5, 4.0, 7.0], [0.5, 0.25]),
    ] {
        let again = case.scheduled_again(&mut slots, &y, &p);
        assert!(
            slots[layout.seed..layout.coefficient]
                .iter()
                .all(|seed| seed.to_bits() == 0),
            "seeds after a complete call"
        );
        let fresh = case.scheduled(&y, &p).expect("a finite point");
        assert_eq!(bits(&again.residual), bits(&fresh.residual));
        assert_eq!(bits(&again.recovered), bits(&fresh.recovered));
    }
}

fn bits(values: &[f64]) -> Vec<u64> {
    values.iter().map(|value| value.to_bits()).collect()
}

#[test]
fn the_seeded_schedule_has_the_per_row_jacobian_bits() {
    let case = Case::new();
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
    let case = Case::new();
    for y4 in [f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
        let y = [0.75, -1.25, 1.5, 4.0, y4];
        let p = [0.5, 0.25];
        assert!(case.per_row(&y, &p).is_none());
        assert!(case.scheduled(&y, &p).is_none());
    }
}
