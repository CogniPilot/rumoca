//! MLS §8.5: an arm-owned deadline keeps its exact guarded relation owner.
use super::*;

fn source(operator: &str, reset: &str) -> String {
    format!(
        "model GuardedDeadline Real x(start=0,fixed=true); output Real y; \
         discrete Real deadline(start=0.45,fixed=true); equation \
         y=if time>=0.2 then (if time {operator} deadline then 1 else 0) else 0; \
         der(x)=y; {reset} end GuardedDeadline;"
    )
}

fn check_curve(source: &str, expected: impl Fn(f64) -> f64) {
    let compiled = compile(source, "GuardedDeadline");
    compiled.dae.inspect(|view| {
        assert_eq!(view.root_count(), 1, "one guarded scalar time relation");
        assert!(
            view.time_events()
                .all(|(_, event)| event.deadline().is_none()),
            "the branch owns its relation rather than an unconditional dynamic deadline"
        );
        let (_, root) = view.roots().next().unwrap();
        let relation = view.relation(root.relation()).unwrap();
        assert!(view.model_activation_guard(relation.expression()).is_some());
    });
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let opts = options(policy);
        let mut session = SimulationSession::new(&compiled.dae, opts.clone())
            .expect("guarded deadline initializes");
        for ordinal in 0..=10 {
            let time = ordinal as f64 / 10.0;
            if ordinal != 0 {
                session.advance_to(time).expect("guarded deadline advances");
            }
            let state = session.state().unwrap();
            assert_eq!(state.time, time);
            let actual = state.values["x"];
            let expected = expected(time);
            assert!(
                actual.is_finite()
                    && (actual - expected).abs() <= 40.0 * (opts.atol + opts.rtol * expected.abs()),
                "{policy:?}: x({time})={actual}, expected {expected}"
            );
            if policy == SimExecutionPolicy::Auto {
                let receipt = session.execution_receipt();
                assert_eq!(receipt.engine, SimExecutionEngine::Cranelift, "{receipt:?}");
                assert_eq!(receipt.refusal, None, "{receipt:?}");
                assert!(receipt.declined.is_empty(), "{receipt:?}");
            }
        }
    }
}

#[test]
fn guarded_dynamic_deadline_rising_strict_and_nonstrict_crossings() {
    for operator in [">", ">="] {
        check_curve(
            &source(
                operator,
                "when time>=2 then deadline=pre(deadline); end when;",
            ),
            |time| (time - 0.45).max(0.0),
        );
    }
}

#[test]
fn guarded_dynamic_deadline_falling_strict_and_nonstrict_crossings() {
    for operator in ["<", "<="] {
        check_curve(
            &source(
                operator,
                "when time>=2 then deadline=pre(deadline); end when;",
            ),
            |time| (time - 0.2).clamp(0.0, 0.25),
        );
    }
}

#[test]
fn guarded_dynamic_deadline_reschedules_after_a_discrete_reset() {
    check_curve(
        &source(">", "when time>=0.65 then deadline=0.85; end when;"),
        |time| (time - 0.45).clamp(0.0, 0.2) + (time - 0.85).max(0.0),
    );
}

#[test]
fn guarded_dynamic_deadline_does_not_evaluate_inactive_arithmetic() {
    let source = "model GuardedDeadline Real x(start=0,fixed=true); \
        output Real y; discrete Real deadline(start=0.45,fixed=true); \
        equation y=if time>=2 then (if time>sqrt(deadline-1) then 1 else 0) else 0; \
        der(x)=y; when time>=2 then deadline=pre(deadline); end when; end GuardedDeadline;";
    check_curve(source, |_| 0.0);
    let selected = source.replacen("if time>=2", "if time>=0", 1);
    let compiled = compile(&selected, "GuardedDeadline");
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let error = simulate_dae(&compiled.dae, &options(policy))
            .expect_err("selected undefined deadline arithmetic must still fault");
        let diagnostic = format!("{error:?}").to_lowercase();
        assert!(
            diagnostic.contains("finite")
                || diagnostic.contains("domain")
                || diagnostic.contains("nan"),
            "{policy:?}: {diagnostic}"
        );
    }
}

/// At initialization MLS §8.5 seeds held relations from the actual start point.
/// Starting at the threshold isolates equality from event-location brackets:
/// a later settled crossing may legitimately publish its right-limit truth.
#[test]
fn guarded_dynamic_deadline_preserves_equality_truth_at_initialization() {
    use rumoca_ir_solve::RootZeroDomain;

    for (operator, equality, after, zero_domain) in [
        (">", 0.0, 1.0, RootZeroDomain::Positive),
        (">=", 1.0, 1.0, RootZeroDomain::NonPositive),
        ("<", 0.0, 0.0, RootZeroDomain::Positive),
        ("<=", 1.0, 0.0, RootZeroDomain::NonPositive),
    ] {
        let compiled = compile(
            &source(
                operator,
                "when time>=2 then deadline=pre(deadline); end when;",
            ),
            "GuardedDeadline",
        );
        let problem = rumoca_sim::lower_solve_problem(&compiled.dae)
            .expect("the guarded relation has its checked root owner");
        assert_eq!(
            problem.events.root_zero_domains,
            [zero_domain],
            "{operator}"
        );
        for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
            let mut opts = options(policy);
            opts.t_start = 0.45;
            let mut session = SimulationSession::new(&compiled.dae, opts.clone())
                .expect("initialize exactly at the deadline");
            let state = session.state().unwrap();
            assert_eq!(state.time, 0.45, "{operator}, {policy:?}");
            assert_eq!(state.values["x"], 0.0, "{operator}, {policy:?}");
            assert_eq!(
                state.values["y"], equality,
                "{operator}, {policy:?}: exact initial equality"
            );
            session
                .advance_to(0.55)
                .expect("advance to the strict right side");
            let state = session.state().unwrap();
            assert_eq!(state.time, 0.55, "{operator}, {policy:?}");
            assert_eq!(
                state.values["y"], after,
                "{operator}, {policy:?}: right of threshold"
            );
            let expected = after * (0.55 - 0.45);
            let actual = state.values["x"];
            assert!(
                actual.is_finite()
                    && (actual - expected).abs() <= 40.0 * (opts.atol + opts.rtol * expected.abs()),
                "{operator}, {policy:?}: x={actual}, expected {expected}"
            );
            if policy == SimExecutionPolicy::Auto {
                let receipt = session.execution_receipt();
                assert_eq!(receipt.engine, SimExecutionEngine::Cranelift, "{receipt:?}");
                assert_eq!(receipt.refusal, None, "{receipt:?}");
                assert!(receipt.declined.is_empty(), "{receipt:?}");
            }
        }
    }
}

/// A continuous trial may lie beyond the event before the host has located
/// it. The value and its derivative must both use the incoming side. Only
/// initialization is allowed to read the literal comparison in these rows.
#[test]
fn a_differentiated_ramp_uses_the_same_guarded_deadline_as_its_value() {
    use rumoca_eval_solve::{eval_scalar_program_block, to_scalar_program_block};
    use rumoca_ir_solve::ScalarSlot;

    let model = compile(
        r#"model NestedRamp
          Real t0(start=0, fixed=true);
          Real v;
          Real slope;
          Real q(start=0, fixed=true);
        equation
          when sample(0, 1) then t0 = time; end when;
          v = if time < 0.125 then 0 else
              if time < t0 + 0.625 then time - 0.125 else t0 + 0.5;
          slope = der(v);
          der(q) = slope;
        end NestedRamp;"#,
        "NestedRamp",
    );
    let solve = rumoca_sim::lower_dae_for_simulation(&model.dae, &Default::default()).unwrap();
    let problem = &solve.problem;
    let [Some(ScalarSlot::P { index, .. })] =
        problem.events.root_relation_memory_targets.as_slice()
    else {
        panic!("one root for the nested ramp deadline");
    };
    let rows = to_scalar_program_block(&problem.continuous.implicit_rhs).unwrap();
    let slot = |name| match problem.layout.binding(name) {
        Some(ScalarSlot::Y { index, .. }) => index,
        _ => panic!("expected a coordinate for {name}"),
    };
    let mut p = vec![0.0; problem.solve_layout.compiled_parameter_len];
    let mut y = vec![0.0; problem.layout.y_scalars()];
    let initial = problem.solve_layout.initial_event_parameter_index.unwrap();
    for (t, active, initializing, value, slope) in [
        (0.75, true, false, 0.625, 1.0),
        (0.25, false, false, 0.5, 0.0),
        (0.75, true, true, 0.5, 0.0),
        (0.25, false, true, 0.125, 1.0),
        (0.0, true, false, 0.0, 0.0),
    ] {
        p[*index] = f64::from(active);
        p[initial] = f64::from(initializing);
        y[slot("v")] = value;
        y[slot("slope")] = slope;
        let mut residual = vec![f64::NAN; rows.stored_output_count()];
        eval_scalar_program_block(&rows, &y, &p, t, None, &mut residual).unwrap();
        assert!(
            residual.iter().all(|&r| r == 0.0),
            "t={t}, active={active}, initial={initializing}, residual={residual:?}"
        );
    }
}

/// The second derivative needs formal state selection. Its trial has no
/// event buffer yet, so the nested deadline must use the trial comparison.
#[test]
fn a_guarded_motion_profile_preserves_both_derivatives_through_state_selection() {
    let profile = compile(
        r#"model Slew
          parameter Real startTime=0.125;
          parameter Real speed[1]={2};
          Real d[1];
          Real c;
          Real t1;
          Real x;
          Real v;
          Real a;
        equation
          d[1] = 1/speed[1];
          c = max(abs(d));
          t1 = startTime + 0.5;
          x = if time < startTime then 0 else
              if time < t1 then c*(time-startTime)*(time-startTime)
              else c*(time-startTime-0.25);
          v = der(x);
          a = der(v);
        end Slew;"#,
        "Slew",
    );
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let mut session = SimulationSession::new(&profile.dae, options(policy)).unwrap();
        for (time, expected) in [
            (0.0, [0.0, 0.0, 0.0]),
            (0.25, [0.0078125, 0.125, 1.0]),
            (0.5, [0.0703125, 0.375, 1.0]),
            (0.75, [0.1875, 0.5, 0.0]),
            (1.0, [0.3125, 0.5, 0.0]),
        ] {
            if time > 0.0 {
                session.advance_to(time).unwrap();
            }
            let state = session.state().unwrap();
            let actual = ["x", "v", "a"].map(|name| state.values[name]);
            assert_eq!(actual, expected, "{policy:?} at {time}");
        }
    }
}
