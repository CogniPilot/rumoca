use rumoca::Compiler;
use rumoca_ir_dae as dae;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const BALL_WITH_TERMINATE: &str = r#"
model BallTerminate
  Real x(start=10);
  Real v(start=1);
  parameter Real g = 9.81;
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    terminate("Ball has hit the ground");
    reinit(v, -0.8*pre(v));
  end when;
end BallTerminate;
"#;

const BALL_WITH_PRE_REINIT: &str = r#"
model BallReinit
  Real x(start=1, fixed=true);
  Real v(start=0, fixed=true);
  parameter Real g = 9.81;
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    reinit(v, -pre(v));
  end when;
end BallReinit;
"#;

fn timed_terminate(section: &str, arguments: &str) -> String {
    format!(
        r#"
model TimedTerminate
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
{section}
  when time >= 0.5 then
    terminate({arguments});
  end when;
end TimedTerminate;
"#
    )
}

#[test]
fn a_guarded_algorithm_termination_reads_the_value_at_the_statement() {
    let source = r#"model StopCounter
  Integer n(start=0, fixed=true);
algorithm
  when sample(0.25, 0.25) then
    n := pre(n) + 1;
    if n >= 2 then
      terminate(message="count=" + String(n));
    end if;
    n := 2*n;
  end when;
end StopCounter;"#;
    let compiled = Compiler::new()
        .model("StopCounter")
        .compile_str(source, "StopCounter.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.125),
            ..Default::default()
        },
    )
    .unwrap();
    let stop = result.termination.expect("the second sample terminates");
    assert!((stop.time - 0.5).abs() < 1e-9, "{}", stop.time);
    assert_eq!(stop.message, "count=3");
    let n = result.names.iter().position(|name| name == "n").unwrap();
    assert_eq!(result.data[n].last(), Some(&6.0), "finish the event");
}

#[test]
fn an_import_named_terminate_keeps_its_declared_procedure() {
    for section in ["", "algorithm"] {
        let source = format!(
            r#"package Library
  impure function send
    input String text;
    external "C" send_message(text);
  end send;
end Library;
model Notify
  import terminate = Library.send;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
{section}
  when time >= 0.5 then
    terminate("still running");
  end when;
end Notify;"#
        );
        let compiled = Compiler::new()
            .model("Notify")
            .compile_str(&source, "Notify.mo")
            .unwrap();
        let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
            .expect_err("the imported procedure needs its own external implementation");
        assert_eq!(error.diagnostic_code(), "EL001");
        assert!(error.to_string().contains("send_message"), "{error}");
    }
}

#[test]
fn termination_message_arguments_are_checked_in_both_when_forms() {
    for section in ["", "algorithm"] {
        for (arguments, reason) in [
            ("", "exactly one message"),
            (r#""a", "b""#, "exactly one message"),
            (r#"reason="x""#, "unknown named argument"),
            ("5", "expected String"),
        ] {
            let source = timed_terminate(section, arguments);
            let error = Compiler::new()
                .model("TimedTerminate")
                .compile_str(&source, "TimedTerminate.mo")
                .expect_err("a termination requires exactly one String message");
            assert!(error.to_string().contains(reason), "{error}");
        }
    }
}

#[test]
fn terminate_inside_when_stops_at_root_event() {
    let compiled = Compiler::new()
        .model("BallTerminate")
        .compile_str(BALL_WITH_TERMINATE, "ball_terminate.mo")
        .expect("compile BallTerminate");
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::RkLike,
            t_end: 10.0,
            dt: Some(0.02),
            ..Default::default()
        },
    )
    .expect("simulate BallTerminate");

    let termination = sim
        .termination
        .as_ref()
        .expect("terminate() inside a when-clause should stop simulation");
    assert_eq!(termination.message, "Ball has hit the ground");
    assert!(
        termination.time > 1.0 && termination.time < 2.0,
        "expected first ground hit near 1.54s, got {}",
        termination.time
    );
    let last_time = *sim.times.last().expect("simulation should record samples");
    assert!(
        last_time < 2.0,
        "simulation should stop at terminate event, not continue to t_end; last time was {last_time}"
    );
}

#[test]
fn bdf_terminate_inside_when_stops_at_root_event() {
    let compiled = Compiler::new()
        .model("BallTerminate")
        .compile_str(BALL_WITH_TERMINATE, "ball_terminate_bdf.mo")
        .expect("compile BallTerminate for BDF");
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 10.0,
            dt: Some(0.02),
            ..Default::default()
        },
    )
    .expect("simulate BallTerminate with BDF");

    let termination = sim
        .termination
        .as_ref()
        .expect("BDF must propagate terminate() from a located state event");
    assert_eq!(termination.message, "Ball has hit the ground");
    assert!(
        termination.time > 1.0 && termination.time < 2.0,
        "expected first ground hit near 1.54s, got {}",
        termination.time
    );
    assert!(
        sim.times.last().is_some_and(|time| *time < 2.0),
        "BDF must stop recording samples after the terminating state event"
    );
}

#[test]
fn bdf_terminate_at_scheduled_time_preserves_time_and_message() {
    for section in ["", "algorithm"] {
        let source = timed_terminate(section, r#""Scheduled stop""#);
        check_bdf_scheduled_termination(&source);
    }
}

fn check_bdf_scheduled_termination(source: &str) {
    let compiled = Compiler::new()
        .model("TimedTerminate")
        .compile_str(source, "timed_terminate_bdf.mo")
        .expect("compile TimedTerminate for BDF");
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 1.0,
            dt: Some(0.2),
            ..Default::default()
        },
    )
    .expect("simulate TimedTerminate with BDF");

    let termination = sim
        .termination
        .as_ref()
        .expect("BDF must propagate terminate() from a scheduled time event");
    assert_eq!(termination.message, "Scheduled stop");
    assert_eq!(termination.time, 0.5);
    assert!(
        sim.times.last().is_some_and(|time| *time <= 0.5),
        "BDF must not record samples after the scheduled termination instant"
    );
}

/// MLS §3.7.5 + §8.3.6: `pre(v)` inside a `reinit` value is the ordinary left
/// limit `v(t^pre)`, so it reads the event-entry history lane like any other
/// continuous `pre()`.
///
/// This used to be rewritten to a plain `v` during lowering, which happens to
/// give the right number for a bounce but is the wrong value in general —
/// `reinit(v, pre(v) + 1)` became the unsolvable `reinit(v, v + 1)`. The
/// assertion below therefore pins the *coordinate* the reinit value reads, not
/// just the resulting trajectory.
#[test]
fn pre_state_in_reinit_reads_the_event_entry_left_limit() {
    let compiled = Compiler::new()
        .model("BallReinit")
        .compile_str(BALL_WITH_PRE_REINIT, "ball_reinit.mo")
        .expect("compile BallReinit");
    let pre_state_reads = compiled.dae.inspect(|view| {
        (0..view.expression_count())
            .filter_map(|index| {
                let expression = view
                    .expression(view.expression_id(index).expect("dense expression id"))
                    .expect("dense expression resolves");
                match expression.operation() {
                    dae::ExpressionOperation::Coordinate(dae::CoordinateView::PreState(state)) => {
                        Some(
                            view.variable(state.into())
                                .expect("checked state identity resolves")
                                .name()
                                .to_string(),
                        )
                    }
                    _ => None,
                }
            })
            .collect::<Vec<_>>()
    });
    assert_eq!(
        pre_state_reads,
        vec!["v".to_owned()],
        "the reinit value must read v through its event-entry pre lane"
    );

    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::RkLike,
            t_end: 0.6,
            dt: Some(0.005),
            ..Default::default()
        },
    )
    .expect("simulate BallReinit");
    let velocity = sim
        .names
        .iter()
        .position(|name| name == "v")
        .expect("velocity output");
    let final_velocity = *sim.data[velocity].last().expect("velocity samples");
    assert!(
        final_velocity > 2.0,
        "reinit must reverse the pre-impact velocity, got {final_velocity}"
    );
}

/// MLS 3.7 §8.3.8: the message is a String expression. A String parameter
/// (`Modelica.Blocks.Logical.TerminateSimulation.terminationText`) has the
/// value of its declaration, and an assertion message may concatenate one.
const PARAMETER_MESSAGES: &str = r#"
model ParameterMessages
  parameter String text = "... End condition reached";
  parameter String prefix = "x is ";
  Real x(start = 0, fixed = true);
equation
  der(x) = 1;
  assert(x < 2, prefix + String(x));
  when time >= 0.5 then
    terminate(text);
  end when;
end ParameterMessages;
"#;

#[test]
fn a_string_parameter_is_the_message_it_names() {
    let compiled = Compiler::new()
        .model("ParameterMessages")
        .compile_str(PARAMETER_MESSAGES, "parameter_messages.mo")
        .expect("compile ParameterMessages");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("ParameterMessages simulates");
    let termination = result.termination.expect("the when clause terminates");
    assert_eq!(termination.message, "... End condition reached");
    assert!(
        (termination.time - 0.5).abs() < 1e-9,
        "{}",
        termination.time
    );
}
