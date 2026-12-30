//! A block path that writes a trial value into `y` and then fails to evaluate
//! it returns the error with `y` as the path found it.

use super::*;
use std::cell::RefCell;

/// Rows `y[i] - 5` whose evaluation fails once `y[0]` reaches the trial value
/// 5; row 0 is not finite at 1 when `nan_at_start` is set, which sends the
/// dense path through its seed.
struct TrialFault {
    plan: solve::AlgebraicProjectionPlan,
    isolates: bool,
    nan_at_start: bool,
    row_buffers: RefCell<Vec<*const f64>>,
    cache: RefCell<SparseNewtonCache>,
    retry_torn: bool,
}

impl TrialFault {
    fn new(
        n: usize,
        tearing: Option<solve::BlockTearing>,
        isolates: bool,
        nan_at_start: bool,
    ) -> Self {
        Self {
            plan: solve::AlgebraicProjectionPlan {
                blocks: vec![block(n, tearing)].into(),
            },
            isolates,
            nan_at_start,
            row_buffers: RefCell::default(),
            cache: RefCell::default(),
            retry_torn: false,
        }
    }

    fn row(&self, row: usize, y: &[f64]) -> Result<f64, RuntimeSolveError> {
        if y[0] == 5.0 {
            return Err(RuntimeSolveError::solve_ir(
                "row evaluation fails at the trial",
            ));
        }
        if row == 0 && self.nan_at_start && y[0] == 1.0 {
            return Ok(f64::NAN);
        }
        Ok(y[row] - 5.0)
    }
}

fn block(n: usize, tearing: Option<solve::BlockTearing>) -> solve::AlgebraicProjectionBlock {
    solve::AlgebraicProjectionBlock {
        rows: (0..n).collect(),
        y_indices: (0..n).collect(),
        tearing,
        alternate_charts: Vec::new(),
    }
}

impl ImplicitProjectionModel for TrialFault {
    fn algebraic_newton_cache(&self, _: usize) -> Option<&RefCell<SparseNewtonCache>> {
        self.retry_torn.then_some(&self.cache)
    }

    fn torn_block_sweep(
        &self,
        tearing: &solve::BlockTearing,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        out: &mut Vec<f64>,
    ) -> Result<bool, RuntimeSolveError> {
        if self.retry_torn {
            assert!(out.is_empty(), "a rejected trial left residuals behind");
            let mut buffers = self.row_buffers.borrow_mut();
            // Distinguish reuse from the allocator recycling a freed address.
            if buffers.len() < 2 {
                out.reserve(8);
            } else {
                assert!(out.capacity() >= 8, "trial discarded its reserved storage");
            }
            buffers.push(out.as_ptr());
            match buffers.len() % 5 {
                2 => {
                    out.push(99.0);
                    return Ok(false);
                }
                3 => {
                    out.push(f64::NAN);
                    return Ok(true);
                }
                _ => {}
            }
        }
        tearing::per_row_torn_block_sweep(self, tearing, y, p, t, out)
    }

    fn eval_implicit_residual_rows(
        &self,
        _rows: &[usize],
        _point: (&[f64], &[f64], f64),
        out: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        self.row_buffers.borrow_mut().push(out.as_ptr());
        Ok(false)
    }

    fn eval_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for (row, value) in out.iter_mut().enumerate().take(y.len()) {
            *value = self.row(row, y)?;
        }
        Ok(())
    }

    fn eval_implicit_residual_row(
        &self,
        row: usize,
        y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        self.row(row, y).map(Some)
    }

    fn eval_jacobian_v(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out.copy_from_slice(&v[..out.len()]);
        Ok(())
    }

    fn eval_implicit_target_value(
        &self,
        row: usize,
        target: usize,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        Ok((self.isolates && row == target).then_some(5.0))
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }
}

/// Project block 0 of `model` from `incoming`: the error, and `y` after it.
fn project(model: &TrialFault, incoming: &[f64]) -> (RuntimeSolveError, Vec<f64>) {
    let mut y = incoming.to_vec();
    let block = &model.algebraic_projection_plan().blocks.scalar_blocks()[0];
    let error = project_algebraic_block(
        model,
        &mut y,
        &[],
        0.0,
        block,
        0,
        AlgebraicBlockContext {
            work: &mut ResidualBlockWork::default(),
            tolerance: 1.0e-12,
            step_limit: StepLimit::None,
            certify_coordinates: false,
            owner: None,
        },
    )
    .expect_err("the trial evaluation fails");
    (error, y)
}

fn assert_restored(model: &TrialFault, incoming: &[f64]) {
    let (error, y) = project(model, incoming);
    assert!(error.to_string().contains("fails at the trial"), "{error}");
    let bits = |values: &[f64]| {
        values
            .iter()
            .map(|value| value.to_bits())
            .collect::<Vec<_>>()
    };
    assert_eq!(bits(&y), bits(incoming));
    let mut residual = vec![f64::NAN; y.len()];
    model
        .eval_residual(&y, &[], 0.0, &mut residual)
        .expect("the restored point evaluates again");
}

/// The singleton assignment writes the isolated value and evaluates its row.
#[test]
fn a_failed_singleton_trial_restores_its_coordinate() {
    assert_restored(&TrialFault::new(1, None, true, false), &[1.0]);
}

/// A non-finite row seeds its target from the isolated value first.
#[test]
fn a_failed_seed_trial_restores_its_coordinate() {
    assert_restored(&TrialFault::new(2, None, true, true), &[1.0, 0.0]);
}

/// The dense Newton step lands on the failing point.
#[test]
fn a_failed_dense_step_restores_its_coordinate() {
    let model = TrialFault::new(2, None, false, false);
    assert_restored(&model, &[1.0, 0.0]);
    let buffers = model.row_buffers.borrow();
    assert_eq!(buffers.len(), 2);
    assert_eq!(buffers[0], buffers[1], "trial reuses the block residual");
}

#[test]
fn an_accepted_correction_cannot_publish_an_overflowing_coordinate() {
    let incoming = [1.0, f64::MAX];
    let mut y = incoming;
    let correction = ConvergedCorrection::check(&[1.0e-11, 1.0e296], &incoming, 1.0e-10)
        .expect("both corrections meet their coordinate tolerances");
    assert!(correction.significant());
    let update = correction.apply(&mut y, &block(2, None), false).unwrap();
    assert_eq!(y, incoming);
    assert!(!update.settled);
}

#[test]
fn dropped_trials_restore_every_saved_bit_for_small_and_large_blocks() {
    let incoming = [1.0, -0.0, -7.0, 8.0, 3.0, f64::MIN_POSITIVE, 5.0, 0.0];
    let indices = [1, 2, 0, 4, 5, 7, 6, 3];
    for width in 0..=indices.len() {
        let mut y = incoming;
        {
            let mut trial = BlockTrial::new(&mut y, &indices[..width], "algebraic").unwrap();
            assert_eq!(trial.origin().len(), width);
            let motion = trial.propose(1.0, &[9.0; 8][..width]).unwrap();
            assert_eq!(matches!(motion, TrialMotion::Moved { .. }), width != 0);
        }
        assert_eq!(y.map(f64::to_bits), incoming.map(f64::to_bits));
    }
}

#[test]
fn retries_use_the_original_block_and_preserve_unrelated_bits() {
    let incoming = [f64::MAX, f64::from_bits(0x7ff8_0000_0000_0011), -0.0];
    let mut y = incoming;
    let mut trial = BlockTrial::new(&mut y, &[2, 0], "algebraic").unwrap();
    assert!(trial.propose(1.0, &[8.0]).is_err());
    assert!(matches!(
        trial.propose(1.0, &[8.0, 1.0e296]).unwrap(),
        TrialMotion::NonFinite { .. }
    ));
    assert!(
        trial
            .state()
            .iter()
            .zip(incoming)
            .all(|(a, b)| a.to_bits() == b.to_bits())
    );
    let delta = [8.0, -1.0e296];
    let TrialMotion::Moved { point, .. } = trial.propose(1.0, &delta).unwrap() else {
        panic!("expected a full step");
    };
    assert_eq!(point[2], 8.0);
    let TrialMotion::Moved { point, .. } = trial.propose(0.25, &delta).unwrap() else {
        panic!("expected a damped step");
    };
    assert_eq!(point[2], 2.0);
    trial.commit();
    assert_eq!(y[1].to_bits(), incoming[1].to_bits());
    assert_eq!(y[2], 2.0);
}

/// The torn reduced Newton step over the single tear lands on it.
#[test]
fn a_failed_torn_step_restores_its_coordinate() {
    let tearing = solve::BlockTearing {
        tear_y_indices: vec![0],
        residual_rows: vec![0],
        causal_steps: Vec::new(),
    };
    assert_restored(&TrialFault::new(1, Some(tearing), false, false), &[1.0]);
}

#[test]
fn torn_retries_keep_the_accepted_residual_separate_until_the_next_step() {
    let tearing = solve::BlockTearing {
        tear_y_indices: vec![0],
        residual_rows: vec![0],
        ..Default::default()
    };
    let mut model = TrialFault::new(1, Some(tearing), false, false);
    model.retry_torn = true;
    assert_restored(&model, &[1.0]);
    assert_restored(&model, &[-0.0]);
    // Two rejected trials and an accepted quarter step use one buffer.
    // The next full step reaches the failing row using the old base buffer.
    let buffers = model.row_buffers.borrow();
    assert_eq!(buffers.len(), 10);
    assert_ne!(buffers[0], buffers[1]);
    assert_eq!(buffers[1], buffers[2]);
    assert_eq!(buffers[2], buffers[3]);
    assert_eq!(buffers[0], buffers[4]);
    assert_eq!(buffers[3], buffers[5]);
    assert_eq!(buffers[4], buffers[6]);
}

/// A row that stays NaN whatever the block's unknowns are, as `a - sqrt(x)`
/// does past the domain of the root, is reported as a value that is not
/// finite. A finite residual that no unknown settles is not.
#[test]
fn a_projection_that_ends_non_finite_names_its_value() {
    struct Unsolvable {
        plan: solve::AlgebraicProjectionPlan,
        residual: f64,
    }

    impl ImplicitProjectionModel for Unsolvable {
        fn eval_residual(
            &self,
            _y: &[f64],
            _p: &[f64],
            _t: f64,
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out.fill(self.residual);
            Ok(())
        }

        fn eval_jacobian_v(
            &self,
            _y: &[f64],
            _p: &[f64],
            _t: f64,
            _v: &[f64],
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out.fill(0.0);
            Ok(())
        }

        fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
            Some(solve::scalar_slot_y(row))
        }

        fn target_name_for_row(&self, _row: usize) -> Option<String> {
            Some("a".to_owned())
        }

        fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
            &self.plan
        }
    }

    let project = |residual| {
        let model = Unsolvable {
            plan: solve::AlgebraicProjectionPlan {
                blocks: vec![block(1, None)].into(),
            },
            residual,
        };
        let args = AlgebraicProjectionArgs {
            parameters: &[],
            time: 0.0,
            state_count: 0,
            tolerance: 1.0e-12,
        };
        project_algebraics_with_plan(&model, &model.plan, &mut [1.0], args, 5)
            .expect_err("no unknown settles the row")
    };
    assert!(matches!(
        project(f64::NAN),
        RuntimeSolveError::ProjectionNotConverged { message, non_finite: true }
            if message.contains("target=a value=NaN")
    ));
    assert!(matches!(
        project(1.0),
        RuntimeSolveError::ProjectionNotConverged {
            non_finite: false,
            ..
        }
    ));
}
