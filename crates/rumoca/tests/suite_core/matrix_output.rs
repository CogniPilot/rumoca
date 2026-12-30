//! Matrix-producing event calls keep their numeric Modelica definition
//! and return data to the caller without granting any host path authority.

use rumoca_compile::Session;
use rumoca_sim::{
    SimExecutionPolicy, SimOptions, lower_dae_for_simulation, simulate_dae_with_diagnostics,
};

const FUNCTIONS: &str = include_str!("fixtures/matrix_output.mo");
const MODEL: &str = r#"
model Series
  parameter String label = "sample.mat";
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0.5, 0.5) then
    Results.logAt(label,x,{x,2*x,3*x});
  end when;
end Series;
"#;

fn fixture(functions: &str, model: &str) -> rumoca_ir_dae::Dae {
    let mut session = Session::default();
    session.add_document("Results.mo", functions).unwrap();
    session.add_document("Series.mo", model).unwrap();
    let compiled = session.compile_model("Series").unwrap();
    serde_json::from_value(serde_json::to_value(&compiled.dae).unwrap()).unwrap()
}

fn options(execution_policy: SimExecutionPolicy) -> SimOptions {
    SimOptions {
        t_end: 1.0,
        dt: Some(0.05),
        execution_policy,
        ..Default::default()
    }
}

#[test]
fn sampled_reports_replace_only_their_own_output_after_each_accepted_tick() {
    let dae = fixture(FUNCTIONS, MODEL);
    for policy in [
        SimExecutionPolicy::Interpreter,
        SimExecutionPolicy::NativeRequired,
    ] {
        let mut opts = options(policy);
        let result = simulate_dae_with_diagnostics(&dae, &opts).unwrap();
        assert_eq!(result.matrix_outputs.len(), 1);
        let matrix = &result.matrix_outputs["sample.mat"];
        assert_eq!(matrix.shape, [9, 2]);
        assert_eq!(matrix.name, "values");
        assert_eq!(matrix.time, 1.0);
        let expected = [
            0., 0., 0., 1., 0., 0., 0.5, 0., 0.5, 2., 0.5, 0., 1., 0., 1., 3., 1., 0.,
        ];
        assert_eq!(matrix.values.len(), expected.len());
        for (&actual, value) in matrix.values.iter().zip(expected) {
            assert!((actual - value).abs() < 1e-10, "{matrix:?}");
        }
        assert_eq!(result.diagnostics.len(), 2);
        for (d, time) in result.diagnostics.iter().zip([0.5, 1.0]) {
            assert_eq!(d.time, time);
            assert!(
                d.message.ends_with(" seconds at memory:///sample.mat"),
                "{d:?}"
            );
        }
        opts.t_end = 0.25;
        let inactive = simulate_dae_with_diagnostics(&dae, &opts).unwrap();
        assert!(inactive.diagnostics.is_empty());
        assert!(inactive.matrix_outputs.is_empty());
    }
}

#[test]
fn output_replay_checks_the_label_and_result_program() {
    let dae = fixture(FUNCTIONS, MODEL);
    let model = lower_dae_for_simulation(&dae, &SimOptions::default()).unwrap();
    let error = rumoca_ir_solve::fmi::scalar_event_profile(&model.problem).unwrap_err();
    assert!(error.contains("only assertion and warning"), "{error}");
    let mut wire = serde_json::to_value(rumoca_sim::solve_model_wire(&model).unwrap()).unwrap();
    let replay = |wire: &serde_json::Value| {
        let bytes = serde_json::to_vec(wire).unwrap();
        rumoca_sim::deserialize_solve_model(&mut serde_json::Deserializer::from_slice(&bytes))
    };
    replay(&wire).unwrap();
    let dest = "/problem/events/actions/0/kind/Matrix/label";
    assert_eq!(wire.pointer(dest).unwrap(), "sample.mat");
    for label in ["", "..", "../escape", "/tmp/out", "D:\\out", "file:///out"] {
        *wire.pointer_mut(dest).unwrap() = label.into();
        assert!(replay(&wire).is_err(), "{label:?}");
    }
    *wire.pointer_mut(dest).unwrap() = "sample.mat".into();
    let mut forged = wire.clone();
    forged["problem"]["events"]["actions"][0]["kind"]["Matrix"]["shape"] =
        serde_json::json!([1, 18]);
    assert!(replay(&forged).is_err());
    let mut forged = wire.clone();
    let program = &mut forged["problem"]["events"]["actions"][0]["kind"]["Matrix"]["program"];
    let call = program["programs"][0]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .find_map(|op| op.get_mut("PureCall"))
        .unwrap();
    call["site"]["owner"] = serde_json::json!(u32::MAX);
    assert!(replay(&forged).is_err());
    let guard = wire["problem"]["events"]["action_conditions"].clone();
    wire["problem"]["events"]["actions"][0]["kind"]["Matrix"]["program"] = guard;
    assert!(replay(&wire).is_err());
}

#[test]
fn a_foreign_declaration_cannot_redirect_an_output_or_replace_the_reset() {
    for (from, to) in [
        ("clear(path);", "clear(\"other.mat\");"),
        ("release(path);", "unlink(path);"),
        ("unlink(path);", "unlink(\"another.mat\");"),
        ("Kind.RegularFile then", "Kind.NoFile then"),
        ("version=version", "version=\"7\""),
        ("version=version", "add=true"),
        ("if ok then", "if not ok then"),
        ("absolute(path)", "absolute(\"alternate.mat\")"),
        ("ModelicaInternal_removeFile", "customRemove"),
    ] {
        assert!(FUNCTIONS.contains(from));
        let dae = fixture(&FUNCTIONS.replace(from, to), MODEL);
        assert!(
            lower_dae_for_simulation(&dae, &SimOptions::default()).is_err(),
            "{to}"
        );
    }
}

#[test]
fn labels_are_local_even_when_a_file_of_the_same_name_exists() {
    let file = tempfile::NamedTempFile::new_in(".").unwrap();
    std::fs::write(file.path(), b"original").unwrap();
    let label = file.path().file_name().unwrap().to_str().unwrap();
    let dae = fixture(FUNCTIONS, &MODEL.replace("sample.mat", label));
    for policy in [
        SimExecutionPolicy::Interpreter,
        SimExecutionPolicy::NativeRequired,
    ] {
        let result = simulate_dae_with_diagnostics(&dae, &options(policy)).unwrap();
        assert_eq!(result.matrix_outputs[label].shape, [9, 2]);
        assert_eq!(std::fs::read(file.path()).unwrap(), b"original");
    }
}

#[test]
fn reject_paths_and_conflicting_event_owners() {
    let call = "Results.logAt(label,x,{x,2*x,3*x});";
    for source in [
        MODEL.replace("sample.mat", "../sample.mat"),
        MODEL.replace(call, &format!("{call}\n    {call}")),
    ] {
        let dae = fixture(FUNCTIONS, &source);
        assert!(lower_dae_for_simulation(&dae, &SimOptions::default()).is_err());
    }
}

#[test]
fn a_standalone_matrix_write_is_an_explicit_model_output() {
    let source = MODEL.replace(
        "Results.logAt(label,x,{x,2*x,3*x});",
        r#"Results.store(label,"xy",[x, 2*x; 3*x, 4*x]);"#,
    );
    let dae = fixture(FUNCTIONS, &source);
    for policy in [
        SimExecutionPolicy::Interpreter,
        SimExecutionPolicy::NativeRequired,
    ] {
        let result = simulate_dae_with_diagnostics(&dae, &options(policy)).unwrap();
        assert!(result.diagnostics.is_empty());
        let output = &result.matrix_outputs["sample.mat"];
        assert_eq!(output.name, "xy");
        assert_eq!(output.time, 1.0);
        assert_eq!(output.shape, [2, 2]);
        for (i, &actual) in output.values.iter().enumerate() {
            assert!((actual - (i + 1) as f64).abs() < 1e-10);
        }
    }
}
