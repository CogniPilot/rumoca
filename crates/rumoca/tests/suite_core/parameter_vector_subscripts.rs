//! A record array element indexed through a compile-time Integer vector:
//! MSL `PolyphaseElectroMagneticConverter` writes
//! `iSymmetricalComponent[indexNonPos[k]] = Complex(0, 0)` in a `for` loop
//! over a `final parameter Integer indexNonPos[:]` that a function returns.
//! Once `k` is expanded, `indexNonPos[k]` is a compile-time subscript
//! (MLS §4.5), so the element is the scalarized record it names.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const MODEL: &str = r#"
within;
record Pair
  Real re;
  Real im;
end Pair;
function pick
  input Integer m;
  output Integer ind[m - 1];
algorithm
  ind := 2:m;
end pick;
model RecordIndexedThroughVector
  parameter Integer m = 3;
  final parameter Integer idx[:] = pick(m);
  Pair x[m];
equation
  x[1] = Pair(time + 1, 2*time + 1);
  for k in 1:size(idx, 1) loop
    x[idx[k]] = Pair(k, -k);
  end for;
end RecordIndexedThroughVector;
"#;

fn value(report: &rumoca_sim::EvalAtReport, name: &str) -> f64 {
    report
        .solver_y
        .iter()
        .find(|slot| slot.name.replace(' ', "") == name)
        .unwrap_or_else(|| panic!("missing {name}"))
        .value
}

#[test]
fn a_record_element_indexed_through_a_parameter_vector_is_that_element() {
    let compiled = Compiler::new()
        .model("RecordIndexedThroughVector")
        .compile_str(MODEL, "RecordIndexedThroughVector.mo")
        .unwrap_or_else(|error| panic!("compiles: {error:?}"));
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the checked DAE evaluates");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    let report = &probe.report;
    // idx = {2, 3}: k = 1 writes x[2], k = 2 writes x[3].
    for (name, expected) in [
        ("x[2].re", 1.0),
        ("x[2].im", -1.0),
        ("x[3].re", 2.0),
        ("x[3].im", -2.0),
    ] {
        assert_eq!(value(report, name), expected, "{name}");
    }
}
