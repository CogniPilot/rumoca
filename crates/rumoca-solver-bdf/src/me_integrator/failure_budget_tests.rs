use super::{
    MeIntegrationError,
    equations::{Failure, Source, Trial},
    tests::Experiment,
};
use std::cell::Cell;

struct ForcedRejection {
    fail: Cell<bool>,
    persistent: bool,
}

impl Source for ForcedRejection {
    fn rhs(&self, time: f64, _: &[f64], out: &mut [f64]) -> Trial<()> {
        if time > 0.0 && self.fail.replace(self.persistent) {
            return Err(Failure::Convergence);
        }
        out[0] = 1.0;
        Ok(())
    }

    fn product(&self, _: f64, _: &[f64], _: &[f64], out: &mut [f64]) -> Trial<()> {
        out.fill(0.0);
        Ok(())
    }
}

fn experiment(persistent: bool) -> Experiment<ForcedRejection> {
    let source = ForcedRejection {
        fail: Cell::new(true),
        persistent,
    };
    let mut test = Experiment::new(source, 0.001, 1e-6, &[0.0], &[vec![0]]);
    test.method.startup = false;
    test
}

#[test]
fn bdf_nonlinear_failure_budget_excludes_previously_accepted_steps() {
    let mut test = experiment(false);
    for _ in 0..12 {
        test.source.fail.set(true);
        let start = test.method.history.time;
        let point = test.advance(1000.0).unwrap();
        assert!(point.accepted_time() > start);
        assert!((point.accepted_states()[0] - point.accepted_time()).abs() < 1e-12);
    }
    assert_eq!(test.work.steps, 12);
    assert_eq!(test.work.rejected_steps, 12);
    assert_eq!(test.work.newton_failures, 12);
}

#[test]
fn bdf_nonlinear_failure_budget_rejects_an_unresolved_step() {
    let mut test = experiment(true);
    assert!(matches!(
        test.advance(1.0),
        Err(MeIntegrationError::Numerical { .. })
    ));
    assert!(test.method.history.starts_at(0.0, &[0.0]));
    assert_eq!(test.work.steps, 0);
    assert_eq!(test.work.rejected_steps, 10);
    assert_eq!(test.work.newton_failures, 10);
}

#[test]
fn terminal_component_refusal_is_not_retried() {
    struct Refuses;
    impl Source for Refuses {
        fn rhs(&self, time: f64, _: &[f64], out: &mut [f64]) -> Trial<()> {
            if time > 0.0 {
                return Err(Failure::Refused);
            }
            out.fill(0.0);
            Ok(())
        }

        fn product(&self, _: f64, _: &[f64], _: &[f64], _: &mut [f64]) -> Trial<()> {
            panic!("no Jacobian after a refusal")
        }
    }
    let mut test = Experiment::new(Refuses, 0.001, 1e-6, &[0.0], &[vec![0]]);
    assert!(matches!(
        test.advance(1.0),
        Err(MeIntegrationError::DerivativeRefused)
    ));
    assert_eq!(test.work.rhs_evaluations, 2);
}
