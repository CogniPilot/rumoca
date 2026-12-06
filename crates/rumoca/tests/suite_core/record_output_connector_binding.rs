//! A record-typed output connector with a declaration binding binds its fields.
//! MSL's quasi-static `SaliencyCageWinding` declares
//! `ComplexOutput i[2] = electroMagneticConverter.i`, with
//! `connector ComplexOutput = output Complex`; the binding was dropped, so the
//! damper cage currents had no equation (MLS §7.2, §9.1).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const MODEL: &str = r#"
within;
package RecordOutput
  record Pair
    Real re;
    Real im;
  end Pair;
  connector PairOutput = output Pair;
  model Source
    Pair i[2];
  equation
    i[1] = Pair(time + 1, 2);
    i[2] = Pair(3, time + 4);
  end Source;
  model ArrayBinding
    Source sub;
    PairOutput y[2] = sub.i;
  end ArrayBinding;
  model ElementBinding
    Source sub;
    PairOutput y = sub.i[2];
  end ElementBinding;
  model ConstructorBinding
    PairOutput y = Pair(5, 6);
  end ConstructorBinding;
end RecordOutput;
"#;

fn values(model: &str) -> Vec<(String, f64)> {
    let compiled = Compiler::new()
        .model(&format!("RecordOutput.{model}"))
        .compile_str(MODEL, "RecordOutput.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .unwrap_or_else(|error| panic!("{model} evaluates: {error:?}"));
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    probe
        .report
        .solver_y
        .iter()
        .map(|slot| (slot.name.replace(' ', ""), slot.value))
        .collect()
}

fn value(values: &[(String, f64)], name: &str) -> f64 {
    values
        .iter()
        .find(|(slot, _)| slot == name)
        .unwrap_or_else(|| panic!("missing {name} in {values:?}"))
        .1
}

#[test]
fn a_record_output_connector_array_takes_its_binding() {
    let values = values("ArrayBinding");
    for (name, expected) in [
        ("y[1].re", 1.0),
        ("y[1].im", 2.0),
        ("y[2].re", 3.0),
        ("y[2].im", 4.0),
    ] {
        assert_eq!(value(&values, name), expected, "{name}");
    }
}

#[test]
fn a_record_output_connector_takes_an_element_binding() {
    let values = values("ElementBinding");
    assert_eq!(value(&values, "y.re"), 3.0);
    assert_eq!(value(&values, "y.im"), 4.0);
}

#[test]
fn a_record_output_connector_takes_a_constructor_binding() {
    let values = values("ConstructorBinding");
    assert_eq!(value(&values, "y.re"), 5.0);
    assert_eq!(value(&values, "y.im"), 6.0);
}
