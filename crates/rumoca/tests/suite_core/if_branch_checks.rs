//! An assertion in a branch of an `if` whose condition is not known at
//! translation is checked while its branch is taken (MLS 3.7 §8.3.4, §8.3.7,
//! §11.2.6), in an if-equation and in an algorithm `if` statement alike: it
//! used to be dropped without a word, and the run went on past a failed
//! check. Its condition is evaluated only while its branch is taken, so a
//! condition defined only inside its branch never stops the run outside it.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

/// The two sections an `if` holding an assertion can stand in.
const SECTIONS: [&str; 2] = ["equation", "algorithm"];

/// Simulate `model` to t = 1: `x(start = 0)` with `der(x) = 1`, a parameter
/// `a = {1, 2}`, and `body` as its own `section` (`equation` or `algorithm`).
fn simulate(model: &str, section: &str, body: &str) -> Result<(), String> {
    simulate_source(
        model,
        &format!(
            "model {model}\n  parameter Real a[2] = {{1, 2}};\n  Real x(start = 0, fixed = true);\nequation\n  der(x) = 1;\n{section}\n{body}\nend {model};\n"
        ),
    )
}

/// Simulate `model`, whose whole text is `source`, to t = 1.
fn simulate_source(model: &str, source: &str) -> Result<(), String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "Checks.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map(|_| ())
    .map_err(|error| error.to_string())
}

#[test]
fn a_when_assertion_observes_the_final_call_results() {
    let source = r#"
function Evaluate
  input Real x;
  output Integer status;
  output Real y;
algorithm
  status := if x > 0.5 then 4 else 3;
  y := 2*x;
end Evaluate;
model CallCheck
  Integer status(start = -1, fixed = true);
  discrete Real y(start = -1, fixed = true);
algorithm
  when terminal() then
    if time > 0.5 then
      (status, y) := Evaluate(time);
      assert(status == 4 and y > 1, "unexpected status " + String(status));
    end if;
  end when;
end CallCheck;
"#;
    simulate_source("CallCheck", source).expect("the assertion sees both final values");
    let wrong = source.replace("status == 4", "status == 3");
    let error =
        simulate_source("CallCheck", &wrong).expect_err("the assertion runs at termination");
    assert!(error.contains("unexpected status 4"), "{error}");
}

#[test]
fn an_assertion_cannot_observe_a_value_changed_later_in_the_event() {
    for operand in [
        r#"x == 1, "first""#,
        r#"time >= 0, "x=" + String(x)"#,
        r#"change(x), "change""#,
    ] {
        let source = format!(
            r#"
model Probe
  Integer x(start=0, fixed=true);
algorithm
  when initial() then
    x := 1;
    if time >= 0 then
      assert({operand});
    end if;
    x := 2;
  end when;
end Probe;
"#
        );
        let error = Compiler::new()
            .model("Probe")
            .compile_str(&source, "Probe.mo")
            .expect_err("the event action has no intermediate coordinate");
        assert!(
            format!("{error:?}").contains("sequential read"),
            "{error:?}"
        );
    }
}

#[test]
fn a_sampled_branch_checks_the_call_on_the_tick_that_made_it() {
    let source = r#"
function Observe
  input Real instant;
  output Integer status;
  output Real stamp;
algorithm
  status := 4;
  stamp := instant;
end Observe;
model SampledCheck
  Integer count(start=0, fixed=true);
  Integer status(start=-1, fixed=true);
  Real stamp(start=-1, fixed=true);
algorithm
  when sample(0.25, 0.25) then
    count := pre(count) + 1;
    if count == 3 then
      (status, stamp) := Observe(time);
      assert(status == 4 and stamp == time and time == 0.75, "status " + String(status));
    end if;
  end when;
end SampledCheck;
"#;
    for guard in ["count == 3", "pre(count) == 2"] {
        let model = source.replace("count == 3", guard);
        simulate_source("SampledCheck", &model).unwrap();
        let wrong = model.replace("status == 4", "status == 3");
        let error = simulate_source("SampledCheck", &wrong).unwrap_err();
        assert!(error.contains("status 4"), "{guard}: {error}");
    }
}

/// A named periodic trigger and a vector of such triggers have the same
/// activating tick as the underlying sample (MLS §3.7.5, §11.2.7).
#[test]
fn named_samples_check_the_guard_and_status_on_the_same_tick() {
    for condition in ["tick", "{tick}", "{sample(0, 0.25)}", "{pulse, tick}"] {
        let source = format!(
            r#"
model Capture
  Boolean pulse, tick;
  Integer position(start=0, fixed=true);
  Integer status(start=-1, fixed=true);
equation
  pulse = sample(0, 0.25);
  tick = pulse;
algorithm
  when {condition} then
    position := pre(position) + 1;
    if position == 4 then
      status := 0;
      assert(status == 0, "bad status " + String(status));
    end if;
  end when;
end Capture;
"#
        );
        simulate_source("Capture", &source).unwrap_or_else(|error| panic!("{condition}: {error}"));
        let wrong = source.replace("status == 0", "status == -1");
        let error = simulate_source("Capture", &wrong).unwrap_err();
        assert!(error.contains("bad status 0"), "{condition}: {error}");
        assert!(error.contains("t=0.75"), "{condition}: {error}");
    }
}

#[test]
fn a_sampled_guard_keeps_the_reaching_value_before_a_second_write() {
    let scalar = "count(start=0, fixed=true)";
    for (declaration, update, check, increment) in [
        (
            scalar,
            "count := count + 1;",
            "count == 5",
            "count := count + 1;",
        ),
        (
            scalar,
            "if time == 0.25 then count := 0; end if;",
            "count == 2",
            "count := count + 1;",
        ),
        (
            "count[2](each start=0, each fixed=true)",
            "count[2] := 0;",
            "count[1] == 2",
            "count[1] := count[1] + 1;",
        ),
    ] {
        let source = format!(
            r#"
model IntermediateGuard
  Integer {declaration};
algorithm
  when sample(0.25, 0.25) then
    {update}
    if {check} then
      assert(time == 0.75, "wrong tick");
    end if;
    {increment}
  end when;
end IntermediateGuard;
"#
        );
        simulate_source("IntermediateGuard", &source).unwrap();
        let wrong = source.replace("time == 0.75", "false");
        let error = simulate_source("IntermediateGuard", &wrong).unwrap_err();
        assert!(error.contains("wrong tick"), "{update}: {error}");
    }
}

#[test]
fn a_sampled_assertion_reads_the_previous_count_before_its_update() {
    let source = r#"
model SampledHistory
  Integer count(start=0, fixed=true);
algorithm
  when sample(0.25, 0.25) then
    if time > 0.25 then
      assert(pre(count) + 1 == integer(4*time), "previous count " + String(pre(count)));
    end if;
    count := pre(count) + 1;
  end when;
end SampledHistory;
"#;
    simulate_source("SampledHistory", source).unwrap();
    let wrong = source.replace("pre(count) + 1 ==", "pre(count) ==");
    let error = simulate_source("SampledHistory", &wrong).unwrap_err();
    assert!(error.contains("previous count 1"), "{error}");
    let named = source.replace(
        "algorithm\n  when sample(0.25, 0.25)",
        "  Boolean tick = sample(0.25, 0.25);\nalgorithm\n  when {tick}",
    );
    simulate_source("SampledHistory", &named).unwrap();
}

#[test]
fn only_a_sampled_targets_own_pre_can_read_through_a_later_write() {
    for (trigger, operand) in [
        ("sample(0.25, 0.25)", "count == 0"),
        ("sample(0.25, 0.25)", "change(count)"),
        ("sample(0.25, 0.25)", "a[pre(count) + count] == 0"),
        ("time >= 0.25", "pre(count) == 0"),
        ("{sample(0.25, 0.25), time >= 0.5}", "pre(count) == 0"),
    ] {
        let source = format!(
            r#"
model Probe
  Integer count(start=0, fixed=true);
  parameter Integer a[2] = {{0, 1}};
algorithm
  when {trigger} then
    assert({operand}, "wrong pass");
    count := 1;
  end when;
end Probe;
"#
        );
        let error = Compiler::new()
            .model("Probe")
            .compile_str(&source, "Probe.mo")
            .expect_err("a current read or ordinary event history has no entry slot");
        assert!(
            format!("{error:?}").contains("sequential read"),
            "{error:?}"
        );
    }
}

#[test]
fn a_when_assertion_cannot_reconstruct_the_activating_pass_from_settled_history() {
    let source = r#"
model Previous
  Integer x(start=0, fixed=true);
algorithm
  when time >= 0.5 then
    x := 1;
    assert(pre(x) == 0, "expected the entry value");
  end when;
end Previous;
"#;
    for history in ["pre(x) == 0", "change(x)"] {
        let error = Compiler::new()
            .model("Previous")
            .compile_str(&source.replace("pre(x) == 0", history), "Previous.mo")
            .expect_err("the later event pass has already advanced pre(x)");
        assert!(
            format!("{error:?}").contains("activating pass"),
            "{error:?}"
        );
    }
}

#[test]
fn an_assert_in_a_taken_branch_stops_the_run() {
    for section in SECTIONS {
        let error = simulate(
            "Taken",
            section,
            "  if time > 0.25 then\n    assert(x < 0.5, \"x reached 0.5\");\n  end if;",
        )
        .expect_err("x passes 0.5 while the branch is taken");
        assert!(error.contains("x reached 0.5"), "{section}: {error}");
    }
}

#[test]
fn an_assert_in_a_branch_never_taken_does_not() {
    for section in SECTIONS {
        simulate(
            "NeverTaken",
            section,
            "  if time > 2 then\n    assert(x < 0.5, \"x reached 0.5\");\n  end if;",
        )
        .unwrap_or_else(|error| panic!("{section}: the branch is never taken: {error}"));
    }
}

#[test]
fn an_assert_in_the_else_branch_checks_only_where_no_branch_before_holds() {
    for section in SECTIONS {
        // The else branch is taken until t = 0.75; x passes 0.5 at t = 0.5.
        let error = simulate(
            "ElseTaken",
            section,
            "  if time > 0.75 then\n  else\n    assert(x < 0.5, \"x reached 0.5 in else\");\n  end if;",
        )
        .expect_err("x passes 0.5 while the else branch is taken");
        assert!(
            error.contains("x reached 0.5 in else"),
            "{section}: {error}"
        );
        // Taken only before x reaches 0.5, so it never fails.
        simulate(
            "ElseUntaken",
            section,
            "  if time > 0.25 then\n  else\n    assert(x < 0.5, \"x reached 0.5 in else\");\n  end if;",
        )
        .unwrap_or_else(|error| panic!("{section}: the else branch is left in time: {error}"));
    }
}

#[test]
fn an_earlier_branch_masks_a_later_one() {
    for section in SECTIONS {
        // The second branch's condition holds from t = 0.1, but the first
        // holds from t = 0 and is taken instead, so the second's assertion
        // never checks.
        simulate(
            "Masked",
            section,
            "  if time >= 0 then\n  elseif time > 0.1 then\n    assert(x < 0.05, \"masked\");\n  end if;",
        )
        .unwrap_or_else(|error| panic!("{section}: the second branch is never taken: {error}"));
    }
}

#[test]
fn a_condition_defined_only_in_its_branch_is_not_evaluated_outside_it() {
    // Past x = 0.5 the branch is left, where `log(0.5 - x)` has no real value
    // and `integer(4 * x) + 1` indexes past `a`. Neither condition is
    // evaluated there, or used as a crossing function.
    for (model, condition) in [
        ("Logarithm", "log(0.5 - x) > -50"),
        ("Index", "a[integer(4 * x) + 1] < 3"),
    ] {
        for section in SECTIONS {
            simulate(
                model,
                section,
                &format!("  if x < 0.5 then\n    assert({condition}, \"{model}\");\n  end if;"),
            )
            .unwrap_or_else(|error| panic!("{model} ({section}): {error}"));
        }
    }
    // Within the branch the same conditions are checked: log(0.5 - x) > -0.5
    // fails at x = 0.5 - exp(-0.5), and the index reaches 2 at x = 0.25.
    for (model, condition) in [
        ("LogarithmFails", "log(0.5 - x) > -0.5"),
        ("IndexFails", "a[integer(4 * x) + 1] < 2"),
    ] {
        for section in SECTIONS {
            let error = simulate(
                model,
                section,
                &format!("  if x < 0.5 then\n    assert({condition}, \"{model}\");\n  end if;"),
            )
            .expect_err("the condition fails while its branch is taken");
            assert!(error.contains(model), "{model} ({section}): {error}");
        }
    }
}

#[test]
fn an_assert_beside_an_assignment_in_an_algorithm_branch_is_checked_in_its_branch() {
    // `y` is defined by the algorithm, and the check beside its assignment
    // reads only `x`: it is checked while its branch is taken, x < 0.5.
    let model = |name: &str, bound: &str| {
        format!(
            "model {name}\n  Real x(start = 0, fixed = true);\n  Real y;\nequation\n  der(x) = 1;\nalgorithm\n  if x < 0.5 then\n    y := x;\n    assert(x < {bound}, \"{name}\");\n  else\n    y := 0;\n  end if;\nend {name};\n"
        )
    };
    // x leaves the branch at 0.5, before it reaches 0.6.
    simulate_source("Beside", &model("Beside", "0.6"))
        .unwrap_or_else(|error| panic!("the check holds while its branch is taken: {error}"));
    // x reaches 0.3 inside the branch.
    let error = simulate_source("BesideFails", &model("BesideFails", "0.3"))
        .expect_err("x passes 0.3 while the branch is taken");
    assert!(error.contains("BesideFails"), "{error}");
}

#[test]
fn a_check_that_reads_an_event_assignment_stays_with_its_guard() {
    for condition in ["initial()", "sample(0.125, 0.125)"] {
        let source = format!(
            r#"
model EventCheck
  Integer level(start=-1, fixed=true);
algorithm
  if {condition} then
    level := 1;
    if level > 0 then
      assert(false, "saw assigned value");
    end if;
  end if;
end EventCheck;
"#
        );
        let error = simulate_source("EventCheck", &source)
            .expect_err("the guard sees the assignment in the same event");
        assert!(error.contains("saw assigned value"), "{condition}: {error}");
    }
}

#[test]
fn a_check_whose_guard_reads_an_algorithm_target_stays_refused() {
    // Splitting a branch's checks from its assignments keeps both copies of
    // the `if` choosing the same branch only while no condition reads a
    // target of the algorithm. A guard that reads `y` is refused as a
    // sequential read, whether the check stands beside the assignment or
    // alone in its branch.
    let beside = "  y := x;\n  if y < 0.5 then\n    y := 2 * x;\n    assert(x < 0.6, \"Beside\");\n  end if;\n";
    let alone = "  y := x;\n  if y < 0.5 then\n    assert(x < 0.6, \"Alone\");\n  end if;\n";
    for (name, body) in [("GuardReadsBeside", beside), ("GuardReadsAlone", alone)] {
        let source = format!(
            "model {name}\n  Real x(start = 0, fixed = true);\n  Real y;\nequation\n  der(x) = 1;\nalgorithm\n{body}end {name};\n"
        );
        let error = Compiler::new()
            .model(name)
            .compile_str(&source, "Checks.mo")
            .map(|_| ())
            .expect_err("a guard reading an algorithm target is refused");
        let message = format!("{error:?}");
        assert!(
            message.contains("ED013") && message.contains("sequential read of `y`"),
            "{name}: {message}"
        );
    }
}
