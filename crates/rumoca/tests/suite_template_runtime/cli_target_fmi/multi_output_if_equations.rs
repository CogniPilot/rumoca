//! #1017: a multi-output call in a run-time if-equation branch runs only
//! while its branch is selected, in the event-capable FMI components too.
//! `guarded` asserts x > 0, so evaluating it in the inactive branch (t < 0.5)
//! fails the simulation. Expected values are also OpenModelica's.
use super::*;

#[test]
fn packaged_fmi_runs_a_multi_output_call_only_in_its_branch() {
    if !conformance_prerequisites_are_available() {
        return;
    }
    assert_pinned_fmpy();
    let standards = standard_roots();
    let work = tempdir().expect("FMI multi-output if-equation work");
    let driver = work.path().join("multi_output_if.py");
    fs::write(&driver, DRIVER).unwrap();
    let compiled = rumoca::Compiler::new()
        .model("BranchOnly")
        .compile_str(SOURCE, "BranchOnly.mo")
        .unwrap();
    for (target, standard) in [("fmi2", &standards.0), ("fmi3", &standards.1)] {
        let fmu = build_named_fmu(work.path(), &compiled, target, "BranchOnly");
        validate_source_package(&fmu, standard);
        checked_output(
            Command::new("python3").arg(&driver).arg(&fmu.archive),
            &format!("{target} multi-output call only in its branch"),
        );
    }
}

const SOURCE: &str = r#"
model BranchOnly
  function guarded
    input Real x;
    output Real a, b;
  algorithm
    assert(x > 0, "the inactive branch's call was evaluated");
    a := 1 / x;
    b := 2 / x;
  end guarded;
  Real x = time - 0.5;
  Real a, b;
equation
  if x > 0 then
    (a, b) = guarded(x);
  else
    a = 0;
    b = 0;
  end if;
end BranchOnly;
"#;

const DRIVER: &str = r#"
import sys
from fmpy import simulate_fmu

result = simulate_fmu(sys.argv[1], stop_time=1.0, output_interval=0.05, output=['a', 'b'])
def at(t):
    row = min(result, key=lambda r: abs(r['time'] - t))
    assert abs(row['time'] - t) < 1e-9, (t, row['time'])
    return (row['a'], row['b'])
assert at(0.25) == (0.0, 0.0), at(0.25)
a, b = at(1.0)
assert abs(a - 2.0) < 1e-9 and abs(b - 4.0) < 1e-9, (a, b)
"#;
