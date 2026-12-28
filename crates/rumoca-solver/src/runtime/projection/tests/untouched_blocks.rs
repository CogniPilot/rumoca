//! A direction that takes a block from the zero direction gives the bits, or
//! the error, it gives when it evaluates every block itself.

use super::*;

/// Two states and three singleton blocks: `3 a = x0 + feedback c`,
/// `pivot b = gain x1` and `7 c = a + b / 10`.
struct ThreeBlocks {
    plan: solve::AlgebraicProjectionPlan,
    pivot: f64,
    gain: f64,
    /// What the first block reads of the last: nonzero, one pass over the
    /// blocks leaves a residual.
    feedback: f64,
    inputs: [Option<&'static [usize]>; 3],
    /// How often the middle row can be evaluated before it fails.
    middle_calls: usize,
    /// Whether a row can be evaluated on its own; otherwise all three are.
    scalar_rows: bool,
    row_calls: [Cell<usize>; 3],
}

const INPUTS: [Option<&[usize]>; 3] = [Some(&[0, 2]), Some(&[1, 3]), Some(&[2, 3, 4])];

impl ThreeBlocks {
    fn new(pivot: f64, gain: f64) -> Self {
        let block = |row: usize| solve::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![row + 2],
            tearing: None,
            alternate_charts: Vec::new(),
        };
        Self {
            plan: solve::AlgebraicProjectionPlan {
                blocks: vec![block(0), block(1), block(2)].into(),
            },
            pivot,
            gain,
            feedback: 0.0,
            inputs: INPUTS,
            middle_calls: usize::MAX,
            scalar_rows: true,
            row_calls: Default::default(),
        }
    }

    /// One row of the system, which is linear: its residual at `v`, and its
    /// derivative in the direction `v`.
    fn row(&self, row: usize, v: &[f64]) -> f64 {
        match row {
            0 => 3.0 * v[2] - v[0] - self.feedback * v[4],
            1 => self.pivot * v[3] - self.gain * v[1],
            _ => 7.0 * v[4] - v[2] - 0.1 * v[3],
        }
    }

    fn point(&self) -> DirectionPoint<'_, Self> {
        DirectionPoint {
            model: self,
            plan: self.algebraic_projection_plan(),
            y: &[1.0; 5],
            args: AlgebraicProjectionArgs {
                parameters: &[],
                time: 0.0,
                state_count: 2,
                tolerance: 1e-10,
            },
            singular_mode: &unnamed_singular_mode,
        }
    }

    /// The seed and outcome of the state direction `v`, and how often each
    /// row was evaluated for it.
    fn project(
        &self,
        v: [f64; 2],
        aid: DirectionAid<'_>,
    ) -> ([u64; 5], Option<String>, [usize; 3]) {
        self.row_calls.iter().for_each(|calls| calls.set(0));
        let mut seed = [v[0], v[1], 4.0, 5.0, 6.0];
        let outcome = self.point().project(&mut seed, aid);
        (
            seed.map(f64::to_bits),
            outcome.err().map(|error| error.to_string()),
            self.row_calls.each_ref().map(Cell::get),
        )
    }

    fn untouched(&self) -> UntouchedBlocks {
        self.row_calls.iter().for_each(|calls| calls.set(0));
        UntouchedBlocks::record(&self.point(), vec![0.0; 5]).unwrap()
    }

    fn assert_same_failure(&self, v: [f64; 2], reason: &str) {
        let untouched = self.untouched();
        let (alone_seed, alone, _) = self.project(v, DirectionAid::Alone);
        let (seed, shared, _) = self.project(v, DirectionAid::Untouched(&untouched));
        let error = alone.as_deref().expect("the middle block has no direction");
        assert!(error.contains(reason), "{error}");
        assert_eq!(shared, alone, "direction {v:?}");
        assert_eq!(seed, alone_seed, "direction {v:?}");
    }
}

impl ImplicitProjectionModel for ThreeBlocks {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for (row, out) in (0..3).zip(out) {
            *out = self.row(row, y);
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
        for (row, out) in (0..3).zip(out) {
            *out = self.row(row, v);
        }
        Ok(())
    }

    fn eval_implicit_jacobian_v_row(
        &self,
        row: usize,
        _: &[f64],
        _: &[f64],
        _: f64,
        v: &[f64],
    ) -> Result<Option<f64>, RuntimeSolveError> {
        if !self.scalar_rows {
            return Ok(None);
        }
        let calls = self.row_calls[row].replace(self.row_calls[row].get() + 1);
        if row == 1 && calls >= self.middle_calls {
            return Err(RuntimeSolveError::solve_ir("the middle row is used up"));
        }
        Ok(Some(self.row(row, v)))
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row + 2))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }

    fn algebraic_seed_inputs(&self, block_index: usize) -> Option<&[usize]> {
        self.inputs[block_index]
    }
}

#[test]
fn an_infinite_partial_the_direction_never_reaches_is_still_reported() {
    let model = ThreeBlocks::new(2.0, f64::INFINITY);
    for v in [[1.0, 0.0], [0.0, 0.0], [0.0, 1.0]] {
        model.assert_same_failure(v, "y[3]");
    }
}

#[test]
fn a_singular_block_the_direction_never_reaches_is_still_reported() {
    let model = ThreeBlocks::new(0.0, 5.0);
    for v in [[1.0, 0.0], [0.0, 0.0], [0.0, 1.0]] {
        model.assert_same_failure(v, "singular");
    }
}

#[test]
fn shared_directions_keep_every_bit_and_skip_what_they_do_not_reach() {
    let model = ThreeBlocks::new(2.0, 5.0);
    let untouched = model.untouched();
    // Which blocks each direction must evaluate itself. A negative zero has
    // other bits than the zero direction, so it counts as reached.
    for (v, reached) in [
        ([1.0, 0.0], [true, false, true]),
        ([0.0, 1.0], [false, true, true]),
        ([0.3, -0.7], [true, true, true]),
        ([0.0, 0.0], [false, false, false]),
        ([1e-300, 0.0], [true, false, true]),
        ([-0.0, 0.0], [true, false, false]),
    ] {
        let (alone_seed, alone, alone_calls) = model.project(v, DirectionAid::Alone);
        let (seed, shared, calls) = model.project(v, DirectionAid::Untouched(&untouched));
        assert_eq!((alone, shared), (None, None), "direction {v:?}");
        assert_eq!(seed, alone_seed, "direction {v:?}");
        assert!(alone_calls.iter().all(|&calls| calls > 0));
        assert_eq!(calls.map(|calls| calls > 0), reached, "direction {v:?}");
        // The rows are linear, so a direction that solves them is a root.
        let mut residual = [f64::NAN; 3];
        model
            .eval_residual(&seed.map(f64::from_bits), &[], 0.0, &mut residual)
            .unwrap();
        assert!(
            residual.iter().all(|value| value.abs() < 1e-14),
            "{residual:?}"
        );
    }
}

/// A model that evaluates all rows together gives a direction, shared or not,
/// the bits it has from single rows.
#[test]
fn a_model_without_scalar_rows_shares_the_same_bits() {
    let mut model = ThreeBlocks::new(2.0, 5.0);
    let v = [1.0, 0.0];
    let (by_row, ..) = model.project(v, DirectionAid::Alone);
    model.scalar_rows = false;
    let untouched = model.untouched();
    assert!(untouched.solved(1, &[1.0, 0.0, 0.0, 0.0, 0.0]).is_some());
    let (alone, alone_error, _) = model.project(v, DirectionAid::Alone);
    let (shared, shared_error, _) = model.project(v, DirectionAid::Untouched(&untouched));
    assert_eq!((alone_error, shared_error), (None, None));
    assert_eq!((alone, shared), (by_row, by_row));
}

/// A block without a read list may draw at random or warn: the zero direction
/// is not one more evaluation of it, and shares nothing after it either.
#[test]
fn a_block_without_a_read_list_is_evaluated_by_directions_only() {
    let mut model = ThreeBlocks::new(2.0, 5.0);
    model.inputs[1] = None;
    let untouched = model.untouched();
    let calls = model.row_calls.each_ref().map(Cell::get);
    assert!(calls[0] > 0);
    assert_eq!(calls[1..], [0, 0]);
    for v in [[1.0, 0.0], [0.0, 1.0], [0.0, 0.0]] {
        let (alone_seed, alone, alone_calls) = model.project(v, DirectionAid::Alone);
        let (seed, shared, calls) = model.project(v, DirectionAid::Untouched(&untouched));
        assert_eq!((alone, shared), (None, None), "direction {v:?}");
        assert_eq!(seed, alone_seed, "direction {v:?}");
        assert_eq!(calls[1..], alone_calls[1..], "direction {v:?}");
    }
}

/// A model that issues no read lists shares nothing.
#[test]
fn a_model_without_read_lists_shares_no_block() {
    let model = BlockProjectionModel {
        initial_residual_len: 0,
        plan: solve::AlgebraicProjectionPlan {
            blocks: vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![0, 1],
                tearing: None,
                alternate_charts: Vec::new(),
            }]
            .into(),
        },
    };
    let point = DirectionPoint {
        model: &model,
        plan: model.algebraic_projection_plan(),
        y: &[2.0, 3.0],
        args: AlgebraicProjectionArgs {
            parameters: &[],
            time: 0.0,
            state_count: 0,
            tolerance: 1e-10,
        },
        singular_mode: &unnamed_singular_mode,
    };
    let untouched = UntouchedBlocks::record(&point, vec![0.0; 2]).unwrap();
    assert!(untouched.solved(0, &[0.0; 2]).is_none());
}

/// The first block's solve reads nothing of the direction, so it is taken from
/// the zero direction; the last block then moves what it reads, and the
/// refinement has to move the first block too.
#[test]
fn a_direction_that_is_refined_leaves_the_zero_direction() {
    let mut model = ThreeBlocks::new(2.0, 5.0);
    model.feedback = 1e-4;
    model.inputs[0] = Some(&[0, 2, 4]);
    let untouched = model.untouched();
    let v = [0.0, 1.0];
    let (alone_seed, alone, _) = model.project(v, DirectionAid::Alone);
    let (seed, shared, _) = model.project(v, DirectionAid::Untouched(&untouched));
    assert_eq!((alone, shared), (None, None));
    assert_eq!(seed, alone_seed);
    assert_ne!(f64::from_bits(seed[2]), 0.0, "the refinement moved `a`");
}

/// The middle row serves its right-hand side and its matrix, and then fails
/// for the residual: only the block before it is shared.
#[test]
fn a_block_whose_residual_fails_is_not_shared() {
    let mut model = ThreeBlocks::new(2.0, 5.0);
    model.middle_calls = 2;
    let untouched = model.untouched();
    let zero = [0.0; 5];
    assert!(untouched.solved(0, &zero).is_some());
    assert!(untouched.solved(1, &zero).is_none());
    assert!(untouched.solved(2, &zero).is_none());
    model.assert_same_failure([1.0, 0.0], "used up");
}
