use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"model ZeroCoefficientProbe
  parameter Real gain=2;
  final parameter Real offDiagonal=0;
  final parameter Real I[2,2]=[gain,offDiagonal;offDiagonal,gain];
  Real x[2];
equation
  I*x={1,2};
end ZeroCoefficientProbe;
model ParentCoefficientProbe
  parameter Real gain=2;
  parameter Real parent=0;
  final parameter Real offDiagonal=parent;
  final parameter Real I[2,2]=[gain,offDiagonal;offDiagonal,gain];
  Real x[2];
equation
  I*x={1,2};
end ParentCoefficientProbe;
"#;

fn check(model: &str, overrides: Vec<(String, f64)>, expected: [f64; 2]) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "ZeroCoefficient.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.2,
            dt: Some(0.05),
            param_overrides: overrides,
            ..Default::default()
        },
    )
    .unwrap();
    for (name, expected) in [("x[1]", expected[0]), ("x[2]", expected[1])] {
        let index = result.names.iter().position(|n| n == name).unwrap();
        assert!(!result.data[index].is_empty());
        for &actual in &result.data[index] {
            assert!(
                (actual - expected).abs() < 1e-9,
                "{model}: {name}={actual}, expected {expected}"
            );
        }
    }
}

#[test]
fn fixed_zero_tensor_coefficients_keep_live_diagonal_parameters() {
    check("ZeroCoefficientProbe", vec![], [0.5, 1.0]);
    check(
        "ZeroCoefficientProbe",
        vec![("gain".into(), 4.0)],
        [0.25, 0.5],
    );
}

#[test]
fn final_tensor_bindings_do_not_freeze_changeable_parent_zeros() {
    check("ParentCoefficientProbe", vec![], [0.5, 1.0]);
    check(
        "ParentCoefficientProbe",
        vec![("parent".into(), 0.5)],
        [1.0 / 3.75, 3.5 / 3.75],
    );
}

#[test]
fn zero_valued_parent_binding_stays_symbolic_in_flat() {
    let compiled = Compiler::new()
        .model("ParentCoefficientProbe")
        .compile_str(SOURCE, "ZeroCoefficient.mo")
        .unwrap();
    let binding = &compiled.flat.variables[&rumoca_core::VarName::new("offDiagonal")].binding;
    assert!(
        matches!(binding, Some(rumoca_core::Expression::VarRef { name, .. }) if name.as_str() == "parent"),
        "binding changed: {binding:?}"
    );
}

const RETURNED_COEFFICIENT: &str = r#"
record Scale
  Real factor;
  Real length;
end Scale;

function selectScale
  input Real source;
  input Real fallback;
  input Real length;
  output Scale result;
algorithm
  result.factor := if source > -1 then source else fallback * length;
  result.length := length;
  assert(length >= 0, "negative length");
end selectScale;

model ReturnedCoefficient
  parameter Real n = 3;
  final parameter Real source = -2;
  final parameter Scale a = selectScale(source, 0, n);
  final parameter Scale b = selectScale(1, 0, n);
  Real x;
  Real y;
  Real i;
  Real j;
equation
  a.factor * i = time - x;
  der(x) = i;
  b.factor * j = time - y;
  der(y) = j;
end ReturnedCoefficient;

model CheckedCoefficient
  parameter Real n = 3;
  final parameter Scale a = selectScale(-2, 0, n);
  Real x;
equation
  x = a.factor * time;
end CheckedCoefficient;

model TunableCoefficient
  parameter Real n = 0;
  final parameter Scale a = selectScale(-2, 1, n);
  Real y;
  Real j;
equation
  a.factor * j = time - y;
  der(y) = j;
end TunableCoefficient;

record Switched
  Real factor;
  Real mark;
end Switched;

function makeSwitched
  input Real gate;
  input Real n;
  input Real fallback;
  output Switched s;
protected
  Real u;
  Real mark;
algorithm
  if gate > 0.0 then
    u := 0.0 * n;
    assert(n > 1, "active arm");
    mark := gate;
  else
    if gate < -1 then
      u := fallback;
      mark := gate + 1;
    else
      u := 0.0 / n;
      mark := gate;
    end if;
  end if;
  s.factor := u + (if gate > -2 then 0.0 else 0.0 * n);
  s.mark := mark;
  assert(n >= 0, "negative length");
end makeSwitched;

model RetainedSwitch
  parameter Real n = 4;
  Switched a = makeSwitched(time - 0.05, n, 0.0);
  Real x;
  Real i;
equation
  a.factor * der(x) = time - x;
  i = a.mark;
end RetainedSwitch;

function splitScale
  input Real gate;
  input Real fraction;
  output Scale result;
algorithm
  if gate > 0.05 then
    result.factor := (1.0 - fraction) * (1.0 + gate);
  else
    result.factor := 1.0 - fraction;
  end if;
  result.length := gate;
  assert(fraction <= 1.0, "fraction exceeds one");
end splitScale;

model SplitCoefficient
  parameter Real n = 0.5;
  Scale a = splitScale(time, n);
  Real y;
equation
  der(y) * a.factor = time - y;
end SplitCoefficient;

"#;

fn returned_coefficient(model: &str, length: f64) -> Result<Vec<(String, f64)>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(RETURNED_COEFFICIENT, "ReturnedCoefficient.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            param_overrides: vec![("n".into(), length)],
            ..Default::default()
        },
    )
    .map_err(|error| error.to_string())?;
    Ok(result
        .names
        .into_iter()
        .zip(result.data)
        .map(|(name, values)| (name, *values.last().unwrap()))
        .collect())
}

#[test]
fn returned_fields_keep_their_callers_and_their_own_incidence() {
    let values = returned_coefficient("ReturnedCoefficient", 4.0).unwrap();
    for (name, expected) in [("i", 1.0), ("x", 0.1), ("j", 1.0 - (-0.1_f64).exp())] {
        let (_, actual) = values.iter().find(|(key, _)| key == name).unwrap();
        assert!((actual - expected).abs() < 1e-6, "{name}={actual}");
    }
}

#[test]
fn a_record_call_still_checks_assertions_with_a_zero_result_field() {
    let error = returned_coefficient("CheckedCoefficient", -1.0).unwrap_err();
    assert!(error.contains("negative length"), "{error}");
}

#[test]
fn a_tunable_parent_of_a_returned_field_keeps_its_derivative() {
    let values = returned_coefficient("TunableCoefficient", 1.0).unwrap();
    let (_, actual) = values.iter().find(|(key, _)| key == "j").unwrap();
    assert!(
        (actual - (1.0 - (-0.1_f64).exp())).abs() < 1e-6,
        "j={actual}"
    );
}

#[test]
fn continuous_returned_field_requires_agreement_of_all_reachable_assignments() {
    let values = returned_coefficient("RetainedSwitch", 4.0).unwrap();
    for (name, expected) in [("x", 0.1), ("i", 0.05), ("a.factor", 0.0)] {
        let (_, actual) = values.iter().find(|(key, _)| key == name).unwrap();
        assert!((actual - expected).abs() < 1e-9, "{name}={actual}");
    }
    let error = returned_coefficient("RetainedSwitch", 1.0).unwrap_err();
    assert!(error.contains("active arm"), "{error}");
}

#[test]
fn closed_instance_proves_exact_cancellation_in_a_continuous_record_owner() {
    let model = "SplitCoefficient";
    let compiled = Compiler::new()
        .model(model)
        .compile_str(RETURNED_COEFFICIENT, "SplitCoefficient.mo")
        .unwrap();
    let bind = |fraction| {
        rumoca_phase_structural::bind_instance_parameters(&compiled.dae, |name| {
            (name == "n").then_some(fraction)
        })
        .unwrap()
    };
    assert!(bind(1.0_f64.next_down()).is_none());
    assert_eq!(bind(1.0).unwrap().1, ["n"]);
    assert!(bind(1.0_f64.next_up()).is_none());

    let values = returned_coefficient(model, 1.0).unwrap();
    for (name, expected) in [("y", 0.1), ("a.length", 0.1), ("a.factor", 0.0)] {
        let (_, actual) = values.iter().find(|(key, _)| key == name).unwrap();
        assert!((actual - expected).abs() < 1e-9, "{name}={actual}");
    }
}

#[test]
fn closed_coefficient_instances_use_their_own_parameters_in_both_directions() {
    for product in ["a.factor * j", "j * a.factor"] {
        let source = RETURNED_COEFFICIENT
            .replace("parameter Real n = 0;", "parameter Real n = 2;")
            .replace("a.factor * j", product);
        let compiled = Compiler::new()
            .model("TunableCoefficient")
            .compile_str(&source, "TunableCoefficient.mo")
            .unwrap();
        let options = |n| SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            param_overrides: vec![("n".into(), n)],
            ..Default::default()
        };
        let zero = rumoca_sim::build_simulation(&compiled.dae, &options(0.)).unwrap();
        let live = rumoca_sim::build_simulation(&compiled.dae, &options(1.)).unwrap();
        for (instance, expected) in [(&zero, 1.), (&live, 1. - (-0.1_f64).exp()), (&zero, 1.)] {
            let result = instance.run().unwrap();
            let j = result.names.iter().position(|name| name == "j").unwrap();
            let value = *result.data[j].last().unwrap();
            assert!((value - expected).abs() < 1e-6, "{product}: j={value}");
        }
        assert!(compiled.dae.inspect(|view| {
            view.variables()
                .any(|(_, var)| var.name().to_string() == "n" && var.is_tunable())
        }));
        let open =
            rumoca_sim::lower_for_simulation_with_overrides(&compiled.dae, &options(1.)).unwrap();
        rumoca_sim::refresh_prepared_vectors(&open, 0., &[("n".into(), 2.)]).unwrap();
    }
}

#[test]
fn a_zero_instance_keeps_the_record_call_and_its_assertions() {
    let source = RETURNED_COEFFICIENT
        .replace("length >= 0", "length > 0")
        .replace("a.factor * j = time - y;", "j = a.factor * time;");
    let compiled = Compiler::new()
        .model("TunableCoefficient")
        .compile_str(&source, "TunableCoefficient.mo")
        .unwrap();
    let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default()).unwrap_err();
    assert!(error.to_string().contains("negative length"), "{error}");
}

#[test]
fn a_retained_scalar_call_can_remove_a_derivative_only_for_the_zero_instance() {
    let source = r#"model Capacitor
  function capacitance
    input Real nominal;
    input Real voltage;
    output Real c;
  algorithm
    c := if voltage < 0 then nominal/(1-voltage) else nominal*(1+voltage);
  end capacitance;
  parameter Real fraction = 1;
  Real v(start=0), i, c;
equation
  c = capacitance(1-fraction, v);
  i = c*der(v);
  i = time-v;
end Capacitor;"#;
    let compiled = Compiler::new()
        .model("Capacitor")
        .compile_str(source, "Capacitor.mo")
        .unwrap();
    let bind = |fraction| {
        rumoca_phase_structural::bind_instance_parameters(&compiled.dae, |name| {
            (name == "fraction").then_some(fraction)
        })
        .unwrap()
    };
    assert!(bind(1.0_f64.next_down()).is_none());
    assert!(bind(1.0_f64.next_up()).is_none());
    assert_eq!(bind(1.0).unwrap().1, ["fraction"]);
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(result.times.last(), Some(&1.0));
    for name in ["c", "i", "v"] {
        let column = result.names.iter().position(|n| n == name).unwrap();
        for (&time, &actual) in result.times.iter().zip(&result.data[column]) {
            let expected = if name == "v" { time } else { 0.0 };
            assert!((actual - expected).abs() < 1e-12, "{name} at {time}");
        }
    }
}
