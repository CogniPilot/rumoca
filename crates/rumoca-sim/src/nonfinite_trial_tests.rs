//! Trial points of a live session at which the model is not finite.
//!
//! A live session's adaptive step may pass the time the caller asked for with
//! the input held there, so a trial point can be one the caller's next input
//! keeps the trajectory away from. A trial that is refused because a value is
//! not finite is rejected and retried with a smaller step; every other failed
//! evaluation, and a solution that itself stops being finite, ends the session
//! with the component's own error (SPEC_0044 §6).

use rumoca_solver::fmi_me::{reset_trial_discard_count, trial_discard_count};

use crate::{SimExecutionPolicy, SimOptions, SimSolverMode, SimulationSession};

const DT: f64 = 0.01;
const RETRYING: [SimSolverMode; 2] = [SimSolverMode::RkLike, SimSolverMode::Bdf];

fn session(name: &str, body: &str, solver_mode: SimSolverMode) -> SimulationSession {
    session_from(0.0, name, body, solver_mode)
}

fn session_from(
    t_start: f64,
    name: &str,
    body: &str,
    solver_mode: SimSolverMode,
) -> SimulationSession {
    let mut compiler = rumoca_compile::compile::Session::new(Default::default());
    compiler
        .add_document(
            &format!("{name}.mo"),
            &format!("model {name} {body} end {name};"),
        )
        .unwrap();
    let dae = compiler.compile_model(name).unwrap().dae;
    let opts = SimOptions {
        solver_mode,
        execution_policy: SimExecutionPolicy::Interpreter,
        t_start,
        t_end: t_start + 10.0,
        ..SimOptions::default()
    };
    reset_trial_discard_count();
    SimulationSession::new(&dae, opts).expect("the session prepares")
}

fn value(session: &SimulationSession, name: &str) -> f64 {
    session.get(name).unwrap().expect("the value is visible")
}

/// Advance in steps of `DT` until one fails: the time reached since the start
/// and the error.
fn advance_until_failure(session: &mut SimulationSession) -> (f64, String) {
    let start = session.time();
    for step in 1..=500 {
        let reached = session.time() - start;
        if let Err(error) = session.advance_to(start + f64::from(step) * DT) {
            return (reached, error.to_string());
        }
    }
    panic!("the session must end with an error");
}

/// The explicit method's steps pass the relay's domain boundary, so its run
/// proves a retry. BDF need not overshoot on this model.
fn assert_retried(mode: SimSolverMode) {
    assert!(mode != SimSolverMode::RkLike || trial_discard_count() > 0);
}

/// `der(x) = u` under a relay that turns `x` back at `low`, just above the
/// domain boundary `x = 0` of the model's square root, and at 0.995. Returns
/// the largest `|y - exact|` over the run, where `rate` is `der(y)` as a
/// function of `x`.
fn relay_error(session: &mut SimulationSession, low: f64, rate: impl Fn(f64) -> f64) -> f64 {
    let (mut x, mut exact, mut u, mut worst) = (1.0_f64, 0.0_f64, -1.0_f64, 0.0_f64);
    for step in 1..=500 {
        if x <= low {
            u = 1.0;
        } else if x >= 0.995 {
            u = -1.0;
        }
        session.set_input("u", u).expect("the input is accepted");
        let time = f64::from(step) * DT;
        session
            .advance_to(time)
            .unwrap_or_else(|error| panic!("the step to t={time}, x={x}: {error}"));
        // Eight Simpson panels per communication interval, on the exact line x(t).
        let width = DT / 8.0;
        for panel in 0..8 {
            let at = |offset: f64| rate(x + u * width * (f64::from(panel) + offset));
            exact += width / 6.0 * (at(0.0) + 4.0 * at(0.5) + at(1.0));
        }
        x += u * DT;
        assert!((value(session, "x") - x).abs() < 1.0e-9, "x at t={time}");
        worst = worst.max((value(session, "y") - exact).abs());
    }
    worst
}

/// `a + 0.3 sin(a) = sqrt(x)` by Newton's method.
fn loop_root(x: f64) -> f64 {
    let mut a = x.sqrt();
    for _ in 0..50 {
        a -= (a + 0.3 * a.sin() - x.sqrt()) / (1.0 + 0.3 * a.cos());
    }
    a
}

#[test]
fn an_input_that_turns_the_state_back_in_time_completes() {
    let body = "input Real u = -1; Real x(start=1, fixed=true); Real y(start=0, fixed=true); \
                equation der(x)=u; der(y)=sqrt(x);";
    for mode in RETRYING {
        for low in [0.055, 0.205] {
            let mut session = session("Relay", body, mode);
            let worst = relay_error(&mut session, low, f64::sqrt);
            assert_retried(mode);
            assert!(worst < 1.0e-4, "{mode:?}, low={low}: error {worst:e}");
        }
    }
}

/// The value that is not finite can be an algebraic one, whether an assignment
/// or the projection of an algebraic loop computes it.
#[test]
fn a_non_finite_algebraic_value_is_retried() {
    let head = "input Real u = -1; Real x(start=1, fixed=true); Real y(start=0, fixed=true); \
                Real a(start=1); Real b; equation der(x)=u; der(y)=a; b=2*a;";
    for mode in RETRYING {
        for (equation, rate) in [
            ("a=sqrt(x);", f64::sqrt as fn(f64) -> f64),
            ("a+0.3*sin(a)=sqrt(x);", loop_root),
        ] {
            let mut session = session("AlgebraicRelay", &format!("{head} {equation}"), mode);
            let worst = relay_error(&mut session, 0.055, rate);
            assert_retried(mode);
            assert!(worst < 1.0e-4, "{mode:?}, {equation}: error {worst:e}");
        }
    }
}

/// `der(x) = sqrt(z)` with `z = 1 - t`: the solution itself leaves the domain
/// one second after the start, so the retries run out there. Far from `t = 0`
/// they do so on a step too short for the time coordinate to resolve.
#[test]
fn a_solution_that_stops_being_finite_ends_with_the_components_error() {
    let states = "Real z(start=1, fixed=true); Real x(start=0, fixed=true);";
    for (body, name) in [
        (
            "equation der(z)=-1; der(x)=sqrt(z);",
            "non-finite derivative evaluation for state 'x'",
        ),
        (
            "Real a(start=1); equation der(z)=-1; der(x)=a; a+0.3*sin(a)=sqrt(z);",
            "target=a value=NaN",
        ),
    ] {
        for (mode, start) in RETRYING
            .iter()
            .flat_map(|&mode| [(mode, 0.0), (mode, 1.0e4)])
        {
            let mut session = session_from(start, "Boundary", &format!("{states} {body}"), mode);
            let (reached, error) = advance_until_failure(&mut session);
            assert!(error.contains(name), "{mode:?} from {start}: {error}");
            assert!(
                (0.985..1.005).contains(&reached),
                "{mode:?} from {start}: the last good sample is at {reached}"
            );
        }
    }
}

/// `der(z) = sqrt(|x - 0.5| - 0.001)` with `x = t`: the trajectory itself
/// crosses a band, narrower than a step, where the model has no value. A
/// retried step can cross it with no stage inside, so the accepted trajectory
/// is evaluated at every refused time it covers, and the run still ends there
/// with the component's error. The caller asks for the state every quarter
/// second, so a step is not cut short at the band's edge.
#[test]
fn a_band_without_a_value_on_the_trajectory_ends_with_the_components_error() {
    let states = "Real x(start=0, fixed=true); Real z(start=0, fixed=true);";
    for (body, name) in [
        (
            "equation der(x)=1; der(z)=sqrt(abs(x-0.5)-0.001);",
            "non-finite derivative evaluation for state 'z'",
        ),
        (
            "Real a; equation der(x)=1; der(z)=a; a=sqrt(abs(x-0.5)-0.001);",
            "NaN",
        ),
    ] {
        for mode in RETRYING {
            let mut session = session("Band", &format!("{states} {body}"), mode);
            let failed = [0.25, 0.5, 0.75, 1.0]
                .into_iter()
                .find_map(|time| session.advance_to(time).err().map(|error| (time, error)));
            let (time, error) = failed.unwrap_or_else(|| panic!("{mode:?}, {body}: completed"));
            assert_eq!(time, 0.5, "{mode:?}, {body}: {error}");
            assert!(
                error.to_string().contains(name),
                "{mode:?}, {body}: {error}"
            );
        }
    }
}

/// The solvers that cannot retry report the component's error at their first
/// refused step.
#[test]
fn a_solver_without_a_retry_reports_the_components_error() {
    let body = "Real z(start=1, fixed=true); Real x(start=0, fixed=true); \
                equation der(z)=-1; der(x)=sqrt(z);";
    for mode in [SimSolverMode::FixedStep, SimSolverMode::VelImplicit] {
        let mut session = session("Boundary", body, mode);
        let (reached, error) = advance_until_failure(&mut session);
        assert!(
            error.contains("non-finite") && error.contains("'x'"),
            "{mode:?}: {error}"
        );
        assert!((0.985..1.005).contains(&reached), "{mode:?}: t={reached}");
    }
}

/// Past `t = 0.5` the equation `a^2 = z` has no solution, and its residual is
/// finite at every `a`: the trial is refused, but not for a value that is not
/// finite, so it is not retried.
#[test]
fn an_equation_without_a_solution_is_refused_at_once() {
    let body = "Real z(start=0.5, fixed=true); Real x(start=0, fixed=true); Real a(start=0.7); \
                equation der(z)=-1; der(x)=a; a*a=z;";
    for mode in RETRYING {
        let mut session = session("Unsolvable", body, mode);
        let (_, error) = advance_until_failure(&mut session);
        // BDF finishes its Newton iteration on the NaN of the refused callback;
        // the refusal is latched, so no retry follows.
        if mode == SimSolverMode::RkLike {
            assert_eq!(trial_discard_count(), 0, "{error}");
        }
        assert!(!error.contains("non-finite"), "{mode:?}: {error}");
    }
}

/// The states of `Decay` at t = 1, 2 and 3 s when the caller advances
/// `per_second` times a second, and the trials that were refused.
fn decay_bits(mode: SimSolverMode, per_second: i32) -> (Vec<[u64; 2]>, u64) {
    let body = "Real x(start=1, fixed=true); Real y(start=0, fixed=true); \
                equation der(x)=-100*sqrt(x)*sqrt(x); der(y)=1-y;";
    let mut session = session("Decay", body, mode);
    let mut seen = Vec::new();
    for step in 1..=3 * per_second {
        session
            .advance_to(f64::from(step) / f64::from(per_second))
            .unwrap_or_else(|error| panic!("{mode:?}: {error}"));
        if step % per_second == 0 {
            seen.push(["x", "y"].map(|name| value(&session, name).to_bits()));
        }
    }
    (seen, trial_discard_count())
}

/// Retried steps do not depend on when the caller asks for a state, as long as
/// it changes no input.
#[test]
fn retried_steps_do_not_depend_on_the_advance_cadence() {
    for mode in RETRYING {
        let coarse = decay_bits(mode, 1);
        assert!(coarse.1 > 0, "{mode:?}: no trial was retried");
        for per_second in [7, 100] {
            assert_eq!(
                decay_bits(mode, per_second),
                coarse,
                "{mode:?}: {per_second} advances per second"
            );
        }
    }
}
