//! Which state keeps its start when the initial equations are too few to fix
//! every guessed state (MLS 3.7 §8.6, and its non-normative §8.6.2 "Start
//! Value Recommended Priority"): the start set nearest the top of the model is
//! the most confident, and a start that is exactly a parameter has the
//! confidence of that parameter's binding.
//!
//! The first three models are the §8.6.2 examples M1, M2 and M3 with their
//! variables made states, so the tie between them is an initial equation.

use std::process::Command;

use tempfile::tempdir;

const LIBRARY: &str = "package P
  model M1
    Real x(start = 4.0);
    Real y(start = 5.0);
  initial equation
    x = y;
  equation
    der(x) = 0;
    der(y) = 0;
  end M1;
  model M2
    parameter Real xStart = 4.0;
    parameter Real yStart = 5.0;
    Real x(start = xStart);
    Real y(start = yStart);
  initial equation
    x = y;
  equation
    der(x) = 0;
    der(y) = 0;
  end M2;
  model MLocal
    parameter Real xStart = 4.0;
    Real x(start = xStart);
  equation
    der(x) = 0;
  end MLocal;
  model MLocalWrapped
    parameter Real xStart = 4.0;
    MLocal m(xStart = xStart);
  end MLocalWrapped;
  model UseM1 \"a top-level start modifier outranks the declared start beside it\"
    M1 m(x(start = 3.0));
  end UseM1;
  model UseM1Y \"the same for the other state\"
    M1 m(y(start = 7.0));
  end UseM1Y;
  model UseM2 \"a start that is a parameter has that parameter's confidence\"
    M2 m(xStart = 3.0);
  end UseM2;
  model M2Each
    parameter Real xStart = 4.0;
    parameter Real yStart = 5.0;
    Real x[2](each start = xStart);
    Real y[2](each start = yStart);
  initial equation
    x = y;
  equation
    der(x) = zeros(2);
    der(y) = zeros(2);
  end M2Each;
  model UseM2Each \"the same for a start shared by the elements of an array\"
    M2Each m(xStart = 3.0);
  end UseM2Each;
  model UseM2Default \"left at its class defaults, the two starts tie and the first slot is solved\"
    M2 m;
  end UseM2Default;
  model UseM2Array \"an array of components bound from the top keeps that level in each element\"
    M2 m[2](xStart = {3.0, 3.5});
  end UseM2Array;
  model UseM3 \"the parameter chain counts before the start's own level\"
    MLocal mx;
    MLocalWrapped my(xStart = 3.0);
  initial equation
    mx.x = my.m.x;
  end UseM3;
  model UseM3Swapped \"and does so whichever state comes first\"
    MLocalWrapped my(xStart = 3.0);
    MLocal mx;
  initial equation
    mx.x = my.m.x;
  end UseM3Swapped;
  model ExplicitZero \"a start of zero written at the top is a start, not a default\"
    M1 m(x(start = 0.0));
  end ExplicitZero;
  model Mid \"an extends modifier is written at the level of the extending class\"
    extends M1(x(start = 3.0));
  end Mid;
  model UseMid \"so it ties with the sibling declared there, and the first slot is solved\"
    Mid m;
  end UseMid;
  model UseMidOuter \"and a modifier from the top outranks it\"
    Mid m(y(start = 8.0));
  end UseMidOuter;
  model Chain \"two equations over three states keep the most confident one\"
    M1 a(x(start = 3.0));
    Real z;
  initial equation
    z = a.y;
  equation
    der(z) = 0;
  end Chain;
  type Warm = Real(start = 9.0);
  model TypeStart \"a start written on a level outranks one that only the type gives\"
    Real y(start = 5.0);
    Warm x;
  initial equation
    x = y;
  equation
    der(x) = 0;
    der(y) = 0;
  end TypeStart;
  model TypeStartOverNone \"and a start from the type outranks no start at all\"
    Warm x;
    Real z;
  initial equation
    z = x;
  equation
    der(x) = 0;
    der(z) = 0;
  end TypeStartOverNone;
  record Data
    parameter Real T0 = 4.0;
  end Data;
  model RecordStart
    parameter Data data;
    Real x(start = data.T0);
    Real y(start = 5.0);
  initial equation
    x = y;
  equation
    der(x) = 0;
    der(y) = 0;
  end RecordStart;
  model UseRecord \"a field of a record bound from the top has the level of that binding\"
    RecordStart m(data = Data(T0 = 3.0));
  end UseRecord;
  model UseRecordDefault \"and a field left at the record's own default has the record's depth\"
    RecordStart m;
  end UseRecordDefault;
  model RecordArrayStart
    parameter Data d[2];
    Real x(start = d[1].T0);
    Real y(start = 5.0);
  initial equation
    x = y;
  equation
    der(x) = 0;
    der(y) = 0;
  end RecordArrayStart;
  model UseRecordArray \"an element of a record array bound from the top has the level of that binding\"
    RecordArrayStart m(d = {Data(T0 = 3.0), Data(T0 = 3.5)});
  end UseRecordArray;
  model UseRecordArrayDefault \"and left at its default it has the depth of its own declaration\"
    RecordArrayStart m;
  end UseRecordArrayDefault;
  model Vessel
    parameter Real T_start = 300.0;
    Real T(start = T_start);
  equation
    der(T) = 0;
  end Vessel;
  model Lag
    parameter Real y_start = 0.0;
    input Real u;
    Real y(start = y_start);
  initial equation
    der(y) = 0;
  equation
    der(y) = (u - y) / 10;
  end Lag;
  model PreferredVessel \"its energy is the declared state, its temperature the preferred one\"
    parameter Real T_start = 300.0;
    Real U;
    Real T(start = T_start, stateSelect = StateSelect.prefer);
  equation
    U = 4184*(T - 273.15);
    der(U) = 0;
  end PreferredVessel;
  model SteadyLagBesidePreferredVessel \"a selected state is as confident as the start it carries\"
    PreferredVessel vessel(T_start = 333.15);
    Lag lag(u = vessel.T);
    Real Tw;
  initial equation
    Tw = vessel.T;
  equation
    der(Tw) = (vessel.T - Tw) / 10;
  end SteadyLagBesidePreferredVessel;
  model SteadyLagBesideVessel \"the shape of a steady FirstOrder reading a tank's temperature\"
    Vessel vessel(T_start = 333.15);
    Lag lag(u = vessel.T);
    Real Tw;
  initial equation
    Tw = vessel.T;
  equation
    der(Tw) = (vessel.T - Tw) / 10;
  end SteadyLagBesideVessel;
end P;
";

/// Simulate `P.<model>` to `t = 0` and return the first sample of `names`.
fn initial_values(model: &str, names: &[&str]) -> Vec<f64> {
    let dir = tempdir().unwrap();
    let file = dir.path().join("P.mo");
    std::fs::write(&file, LIBRARY).unwrap();
    let csv = dir.path().join("result.csv");
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(&file)
        .args(["--model", &format!("P.{model}"), "--t-end", "0", "--output"])
        .arg(&csv)
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    assert!(output.status.success(), "{model}: {output:?}");
    let table = std::fs::read_to_string(&csv).unwrap();
    let mut rows = table.lines();
    let header: Vec<&str> = rows
        .next()
        .expect("the CSV has a header")
        .split(',')
        .map(|name| name.trim_matches('"'))
        .collect();
    let first: Vec<&str> = rows
        .next()
        .expect("the CSV has a sample")
        .split(',')
        .collect();
    names
        .iter()
        .map(|name| {
            let column = header
                .iter()
                .position(|candidate| candidate == name)
                .unwrap_or_else(|| panic!("{model}: {name} is a column: {header:?}"));
            first[column].parse().unwrap()
        })
        .collect()
}

#[test]
fn a_top_level_start_modifier_is_kept_over_a_declared_start() {
    assert_eq!(initial_values("UseM1", &["m.x", "m.y"]), [3.0, 3.0]);
    assert_eq!(initial_values("UseM1Y", &["m.x", "m.y"]), [7.0, 7.0]);
}

#[test]
fn a_start_that_is_a_parameter_has_the_confidence_of_its_binding() {
    assert_eq!(initial_values("UseM2", &["m.x", "m.y"]), [3.0, 3.0]);
    assert_eq!(
        initial_values("UseM2Each", &["m.x[1]", "m.y[1]", "m.x[2]", "m.y[2]"]),
        [3.0; 4]
    );
}

#[test]
fn a_parameter_chain_counts_before_the_start_s_own_level() {
    assert_eq!(initial_values("UseM3", &["mx.x", "my.m.x"]), [3.0, 3.0]);
    assert_eq!(
        initial_values("UseM3Swapped", &["mx.x", "my.m.x"]),
        [3.0, 3.0]
    );
}

#[test]
fn a_start_of_zero_written_at_the_top_is_kept() {
    assert_eq!(initial_values("ExplicitZero", &["m.x", "m.y"]), [0.0, 0.0]);
}

#[test]
fn an_extends_modifier_has_the_level_of_the_extending_class() {
    // A tie at level 2: the first slot is solved, as before the rule.
    assert_eq!(initial_values("UseMid", &["m.x", "m.y"]), [5.0, 5.0]);
    assert_eq!(initial_values("UseMidOuter", &["m.x", "m.y"]), [8.0, 8.0]);
}

#[test]
fn two_equations_over_three_states_keep_the_most_confident_state() {
    assert_eq!(
        initial_values("Chain", &["a.x", "a.y", "z"]),
        [3.0, 3.0, 3.0]
    );
}

#[test]
fn a_start_from_the_type_ranks_between_a_written_start_and_none() {
    assert_eq!(initial_values("TypeStart", &["x", "y"]), [5.0, 5.0]);
    assert_eq!(initial_values("TypeStartOverNone", &["x", "z"]), [9.0, 9.0]);
}

#[test]
fn an_array_of_components_bound_from_the_top_keeps_the_level_in_each_element() {
    assert_eq!(
        initial_values("UseM2Array", &["m[1].x", "m[1].y", "m[2].x", "m[2].y"]),
        [3.0, 3.0, 3.5, 3.5]
    );
}

#[test]
fn a_record_field_has_the_level_its_record_was_bound_on() {
    assert_eq!(initial_values("UseRecord", &["m.x", "m.y"]), [3.0, 3.0]);
    assert_eq!(
        initial_values("UseRecordDefault", &["m.x", "m.y"]),
        [5.0, 5.0]
    );
}

#[test]
fn an_element_of_a_bound_record_array_has_the_level_of_the_array_binding() {
    assert_eq!(
        initial_values("UseRecordArray", &["m.x", "m.y"]),
        [3.0, 3.0]
    );
    assert_eq!(
        initial_values("UseRecordArrayDefault", &["m.x", "m.y"]),
        [5.0, 5.0]
    );
}

#[test]
fn a_steady_lag_beside_a_vessel_leaves_the_vessel_its_start() {
    assert_eq!(
        initial_values("SteadyLagBesideVessel", &["vessel.T", "lag.y", "Tw"]),
        [333.15, 333.15, 333.15]
    );
}

#[test]
fn a_selected_state_is_as_confident_as_the_start_it_carries() {
    assert_eq!(
        initial_values(
            "SteadyLagBesidePreferredVessel",
            &["vessel.T", "lag.y", "Tw"]
        ),
        [333.15, 333.15, 333.15]
    );
}

/// A parameter override is injected as a modification of the root, so it stands
/// where a modifier of the top-level model would and has that modifier's level.
#[test]
fn a_parameter_override_outranks_a_class_default() {
    use rumoca_compile::compile::{Session, SessionConfig, StructuralOverride};
    use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

    let initial = |overrides: &[(String, StructuralOverride)]| {
        let mut session = Session::new(SessionConfig::default());
        session.add_document("P.mo", LIBRARY).unwrap();
        session.set_structural_overrides(overrides);
        let compiled = session.compile_model("P.UseM2Default").unwrap();
        let options = SimOptions {
            t_end: 0.1,
            dt: Some(0.1),
            ..Default::default()
        };
        let result = simulate_dae_with_diagnostics(&compiled.dae, &options).unwrap();
        ["m.x", "m.y"].map(|name| {
            let column = result.names.iter().position(|n| n == name).unwrap();
            result.data[column][0]
        })
    };
    assert_eq!(initial(&[]), [5.0, 5.0]);
    assert_eq!(
        initial(&[("m.xStart".into(), StructuralOverride::Real(3.0))]),
        [3.0, 3.0]
    );
}
