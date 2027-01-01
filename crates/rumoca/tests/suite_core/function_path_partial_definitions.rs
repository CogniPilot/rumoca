//! MLS §12.4.4 "It is an error to use or return an uninitialized variable in a
//! function" applied to the executed path.
//!
//! An `if`/`elseif` chain without an `else` may leave a function value
//! unwritten on paths a given call never takes. The IF97 `waterBaseProp_*`
//! functions of `Modelica.Media.Water` leave the `cp` field of their result
//! record unwritten in region 3 and every field unwritten past the region
//! chain. A call on a path that defines every value it uses or returns is
//! well defined; a call on a path that does not fails, exactly where the
//! value is used or returned.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

/// A record result assembled field by field inside a region chain: region 3
/// never writes `cp`, and no region past 3 writes anything.
const RECORD_FIELDS: &str = r#"
model RecordFields
  record Props
    Real h;
    Real cp;
  end Props;
  function props
    input Real T;
    input Integer region;
    output Props aux;
  algorithm
    if region == 1 then
      aux.h := 4.2*T;
      aux.cp := 4.2;
    elseif region == 2 then
      aux.h := 2.0*T + 1;
      aux.cp := 2.0;
    elseif region == 3 then
      aux.h := 3.0*T;
    end if;
  end props;
  Props p = props(300 + 200*time, if time < 0.5 then 1 elseif time < 0.75 then 2 else REGION);
end RecordFields;
"#;

/// A local written by one arm and read after the conditional, and an output
/// written by one arm and returned.
const SCALARS: &str = r#"
model Scalars
  function f
    input Real u;
    output Real y;
  protected
    Real t;
  algorithm
    if u > 0 then
      t := 2*u;
    end if;
    y := t + 1;
  end f;
  function g
    input Real u;
    output Real y;
  algorithm
    if u > -1 then
      y := u;
    end if;
  end g;
  Real z = CALL;
end Scalars;
"#;

fn simulate(model: &str, source: &str) -> Result<SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| error.to_string())
}

fn column<'result>(result: &'result SimResult, name: &str) -> &'result [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    &result.data[index]
}

#[test]
fn a_call_on_paths_that_define_every_field_returns_the_record() {
    let result = simulate("RecordFields", &RECORD_FIELDS.replace("REGION", "1"))
        .expect("every executed region defines every field");
    let h = column(&result, "p.h");
    let cp = column(&result, "p.cp");
    for (sample, time) in result.times.iter().enumerate() {
        let temperature = 300.0 + 200.0 * time;
        let (expected_h, expected_cp) = if *time < 0.75 && *time >= 0.5 {
            (2.0 * temperature + 1.0, 2.0)
        } else {
            (4.2 * temperature, 4.2)
        };
        assert!(
            (h[sample] - expected_h).abs() < 1e-9,
            "h({time}) = {}",
            h[sample]
        );
        assert!(
            (cp[sample] - expected_cp).abs() < 1e-12,
            "cp({time}) = {}",
            cp[sample]
        );
    }
}

#[test]
fn returning_a_field_the_executed_path_never_wrote_fails_the_call() {
    for region in ["3", "4"] {
        let error = simulate("RecordFields", &RECORD_FIELDS.replace("REGION", region))
            .expect_err("the executed region leaves `cp` unwritten");
        assert!(error.contains("used without a value"), "{error}");
        assert!(error.contains("t=0.75"), "{error}");
    }
}

#[test]
fn a_use_of_a_local_fails_only_on_the_path_that_never_wrote_it() {
    let result = simulate("Scalars", &SCALARS.replace("CALL", "f(2 - time)"))
        .expect("u > 0 on every executed path writes t before its use");
    let z = column(&result, "z");
    for (sample, time) in result.times.iter().enumerate() {
        let expected = 2.0 * (2.0 - time) + 1.0;
        assert!(
            (z[sample] - expected).abs() < 1e-9,
            "z({time}) = {}",
            z[sample]
        );
    }
    let error = simulate("Scalars", &SCALARS.replace("CALL", "f(0.5 - time)"))
        .expect_err("u <= 0 reaches the read of t without a value");
    assert!(error.contains("`t` is used without a value"), "{error}");
    assert!(error.contains("t=0.5"), "{error}");
}

#[test]
fn returning_an_output_the_executed_path_never_wrote_fails_the_call() {
    let error = simulate("Scalars", &SCALARS.replace("CALL", "g(-0.5 - time)"))
        .expect_err("u <= -1 from t = 0.5 leaves y unwritten at return");
    assert!(error.contains("`y` is used without a value"), "{error}");
    assert!(error.contains("t=0.5"), "{error}");
}

/// A value one arm defines that no later statement uses needs no definition
/// past the conditional, so the join leaves it branch-local. The shape is the
/// wall-friction characteristic of `Modelica.Fluid.Pipes`: a slope one arm
/// receives from a multi-result call is read only inside that arm.
const BRANCH_LOCAL_SLOPE: &str = r#"
model BranchLocalSlope
  function g
    input Real x;
    output Real y;
    output Real c;
  algorithm
    assert(x > -10, "x too small");
    y := 2*x;
    c := 3*x;
  end g;
  function wf
    input Real dp;
    output Real m_flow;
  protected
    Real slope;
  algorithm
    if dp >= 10 then
      m_flow := dp;
    else
      (m_flow, slope) := g(dp);
      if dp > 0 then
        m_flow := g(slope);
      else
        m_flow := g(-slope);
      end if;
    end if;
  end wf;
  Real m = wf(4*(time - 0.5));
end BranchLocalSlope;
"#;

#[test]
fn a_value_no_later_statement_uses_stays_branch_local() {
    let result = simulate("BranchLocalSlope", BRANCH_LOCAL_SLOPE)
        .expect("the slope is read only inside the arm that defines it");
    let m = column(&result, "m");
    for (sample, time) in result.times.iter().enumerate() {
        let dp = 4.0 * (time - 0.5);
        let slope = 3.0 * dp;
        let expected = if dp > 0.0 { 2.0 * slope } else { -2.0 * slope };
        assert!(
            (m[sample] - expected).abs() < 1e-9,
            "m({time}) = {}",
            m[sample]
        );
    }
}

fn eval_error(model: &str, source: &str) -> Option<String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca_sim::eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .unwrap_or_else(|error| panic!("{model} evaluates: {error:?}"))
        .report
        .error
}

#[test]
fn the_evaluation_probe_reports_a_read_of_a_value_the_executed_path_never_wrote() {
    let error = eval_error("Scalars", &SCALARS.replace("CALL", "f(-0.5 - time)"))
        .expect("u <= 0 reads t without a value");
    assert!(error.contains("`t` is used without a value"), "{error}");
    let defined = eval_error("Scalars", &SCALARS.replace("CALL", "f(2 - time)"));
    assert_eq!(defined, None, "u > 0 writes t before its use");
}

/// A read inside a loop, inside a nested conditional, or after a loop that may
/// write the value is not owned by the top-level assertion: a typed refusal.
#[test]
fn reads_of_a_partial_value_below_the_top_level_are_refused() {
    let source = |body: &str| {
        format!(
            "model M\n  function f\n    input Boolean c;\n    input Boolean d;\n    output Real y;\n  protected\n    Real t;\n  algorithm\n{body}  end f;\n  Real y = f(false, true);\nend M;\n"
        )
    };
    for (label, body) in [
        (
            "loop",
            "    if c then t := 1; end if;\n    y := 0;\n    for i in 1:3 loop y := y + t; end for;\n",
        ),
        (
            "nested conditional",
            "    if c then t := 1; end if;\n    y := 0;\n    if d then y := t; end if;\n",
        ),
        (
            "after loop",
            "    for i in 1:3 loop if c then t := 1; end if; end for;\n    y := t;\n",
        ),
    ] {
        let error = Compiler::new()
            .model("M")
            .compile_str(&source(body), "M.mo")
            .err()
            .unwrap_or_else(|| panic!("{label} read of a partial value is refused"));
        assert!(
            format!("{error:?}").contains("only some branches"),
            "{label}: {error:?}"
        );
    }
}

/// A local written beside an early `return`, then again by every iteration of
/// a later loop before the loop reads it. On the path past the `return` the
/// local has no value until the loop writes it.
const AFTER_EARLY_RETURN: &str = r#"
model AfterEarlyReturn
  function f
    input Real x;
    output Real y;
  protected
    Real d, scale;
  algorithm
    y := 0;
    scale := 1;
    if x < 0 then
      d := 1;
      y := d;
      return;
    end if;
    BETWEEN
    for i in 1:4 loop
      if y > 50 then
        break;
      end if;
      d := scale*i;
      if i == 4 then
        return;
      end if;
      y := y + d;
    end for;
  end f;
  Real y = f(if time < 0.5 then -1 else 1);
end AfterEarlyReturn;
"#;

/// A statement that does not write the local says nothing about it: only the
/// path that skips the statement excludes the paths that leave the local
/// undefined. The return leaves each of these under one condition: a
/// conditional that writes, one that writes nothing, and a loop.
#[test]
fn a_statement_between_leaves_an_unwritten_local_undefined() {
    for between in [
        "scale := 1;",
        "scale := 1; if x > 5 then scale := 2; end if;",
        "assert(x < 5, \"in range\");",
        "for j in 1:2 loop scale := j/2; end for;",
    ] {
        let result = simulate(
            "AfterEarlyReturn",
            &AFTER_EARLY_RETURN.replace("BETWEEN", between),
        )
        .unwrap_or_else(|error| panic!("`{between}`: {error}"));
        let y = column(&result, "y");
        assert_eq!(y.first(), Some(&1.0), "`{between}` returns early");
        assert_eq!(y.last(), Some(&6.0), "`{between}` runs the loop");
    }
}

/// The branch that writes the local returns only one level deeper, so the
/// written path can also continue into the loop. A Newton solver with a
/// zero-step certificate has this shape: the certificate computes a direction
/// and returns if it holds; otherwise the loop computes the direction anew.
const WRITTEN_PATH_CONTINUES: &str = r#"
model WrittenPathContinues
  function f
    input Real x;
    input Real tol;
    output Real y;
  protected
    Real d, scale;
  algorithm
    y := 0;
    scale := 1;
    if x < tol then
      d := 2*x;
      if d < tol then
        y := 1;
        return;
      end if;
    end if;
    scale := 1;
    for i in 1:3 loop
      if y > 50 then
        break;
      end if;
      d := -x*scale;
      if i == 3 then
        return;
      end if;
      y := y + d;
    end for;
  end f;
  Real y = f(if time < 0.25 then 0.25 elseif time < 0.5 then 0.75 else 2, 1);
end WrittenPathContinues;
"#;

/// The three paths of one function give their values: the certificate
/// returns, the written path continues into the loop, and the path that
/// never wrote the local reaches the loop without it.
#[test]
fn a_written_path_that_continues_keeps_the_other_path_undefined() {
    let result = simulate("WrittenPathContinues", WRITTEN_PATH_CONTINUES)
        .unwrap_or_else(|error| panic!("every path writes `d` before it reads it: {error}"));
    let y = column(&result, "y");
    let (mut returned, mut continued, mut unwritten) = (0, 0, 0);
    for (sample, time) in result.times.iter().enumerate() {
        let expected = if *time < 0.24 {
            returned += 1;
            1.0
        } else if *time > 0.26 && *time < 0.49 {
            continued += 1;
            -1.5
        } else if *time > 0.51 {
            unwritten += 1;
            -4.0
        } else {
            continue;
        };
        assert_eq!(y[sample], expected, "y({time})");
    }
    assert!(
        returned > 0 && continued > 0 && unwritten > 0,
        "each path is sampled: {returned}, {continued}, {unwritten}"
    );
}

/// A branch that always fails never reaches the read after it, so it leaves
/// no undefined path there.
#[test]
fn a_branch_that_always_fails_leaves_no_undefined_path() {
    let result = simulate(
        "Failing",
        r#"
model Failing
  function f
    input Real x;
    output Real y;
  protected
    Real d;
    Boolean ok;
  algorithm
    ok := x > -5;
    y := 0;
    if ok then
      d := 6;
    end if;
    if not ok then
      y := 0;
      assert(false, "bad");
    end if;
    y := d;
  end f;
  Real y = f(time);
end Failing;
"#,
    )
    .expect("the taken path writes `d`");
    assert_eq!(column(&result, "y").last(), Some(&6.0));
}

/// A read past an early `return` runs only where the function did not
/// return, whatever stands between: the local the other branch wrote has a
/// value there.
#[test]
fn a_read_past_an_early_return_is_on_the_path_that_did_not_return() {
    for (rest, expected) in [
        ("y := d;", 2.0),
        ("scale := 3; y := d*scale;", 6.0),
        ("assert(x < 5, \"in range\"); y := d*scale;", 2.0),
        ("for j in 1:2 loop scale := j; end for; y := d*scale;", 4.0),
        ("for j in 1:2 loop y := y + d; end for;", 4.0),
        (
            "assert(x < 5, \"in range\"); for j in 1:3 loop if y > 50 then break; end if; \
             y := y + d; if j == 3 then return; end if; end for;",
            6.0,
        ),
    ] {
        let source = format!(
            r#"
model Past
  function f
    input Real x;
    output Real y;
  protected
    Real d, scale;
  algorithm
    y := 0;
    scale := 1;
    if x < 0 then
      y := 1;
      return;
    else
      d := 2;
    end if;
    {rest}
  end f;
  Real y = f(if time < 0.5 then -1 else 1);
end Past;
"#
        );
        let result = simulate("Past", &source).unwrap_or_else(|error| panic!("`{rest}`: {error}"));
        let y = column(&result, "y");
        assert_eq!(y.first(), Some(&1.0), "`{rest}` returns early");
        assert_eq!(y.last(), Some(&expected), "`{rest}`");
    }
}

/// A read of the previous iteration's value past the same early `return` is
/// refused before the run: the loop has no value of the local to start from,
/// so it must not check for one on entry, where a valid call would stop.
#[test]
fn a_loop_does_not_demand_an_entry_value_the_early_return_left_out() {
    let source = AFTER_EARLY_RETURN
        .replace("BETWEEN", "assert(x < 5, \"in range\");")
        .replace("      d := scale*i;\n", "")
        .replace(
            "      if i == 4 then",
            "      if i > 1 then\n        y := y + d;\n      end if;\n      d := scale*i;\n      if i == 4 then",
        )
        .replace("      end if;\n      y := y + d;\n    end for", "      end if;\n    end for");
    let error = Compiler::new()
        .model("AfterEarlyReturn")
        .compile_str(&source, "AfterEarlyReturn.mo")
        .expect_err("the first iteration has no value of `d`");
    assert!(
        format!("{error:?}").contains("only some branches"),
        "{error:?}"
    );
}

/// The product decides who raises an unassigned-value check: the stateless
/// native schedule has no solver or event iteration, so the check owns an
/// event action and no relation root; a simulation localizes it with a root.
#[test]
fn an_unassigned_value_check_owns_a_root_only_where_a_solver_localizes_it() {
    let source = SCALARS.replace("CALL", "f(2 - time)");
    let compiled = Compiler::new()
        .model("Scalars")
        .compile_str(&source, "Scalars.mo")
        .expect("Scalars compiles");
    let native = rumoca_phase_solve::lower_solve_package(&compiled.dae).expect("native lowers");
    assert!(!native.problem.events.actions.is_empty());
    assert!(
        native.problem.events.root_conditions.is_empty(),
        "the native product carries no relation root"
    );
    let simulated =
        rumoca_sim::lower_for_simulation_with_overrides(&compiled.dae, &SimOptions::default())
            .expect("simulation lowers");
    assert!(!simulated.problem.events.root_conditions.is_empty());
}
