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
        assert!(matrix.mat_bytes().is_none());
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
        ("version=version", "version=\"7.3\""),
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

const INITIAL: &str = include_str!("fixtures/matrix_initial.mo");

#[test]
fn assigned_initial_calls_return_receipts_in_statement_order() {
    // The second Boolean is declared first. The declaration order cannot
    // decide whether the v4 buffer exists when the append runs.
    let dae = fixture(FUNCTIONS, INITIAL);
    for policy in [
        SimExecutionPolicy::Interpreter,
        SimExecutionPolicy::NativeRequired,
    ] {
        let sim = simulate_dae_with_diagnostics(&dae, &options(policy)).unwrap();
        assert!(sim.diagnostics.is_empty());
        for name in ["first", "added", "plain", "compressed"] {
            let column = sim.names.iter().position(|n| n == name).unwrap();
            assert!(!sim.data[column].is_empty());
            assert!(sim.data[column].iter().all(|&value| value == 1.0), "{name}");
        }
        let outputs = &sim.matrix_outputs;
        assert_eq!(outputs.len(), 3);
        for (label, name) in [
            ("first.mat", "xx"),
            ("first.mat", "yy"),
            ("second.mat", "zz"),
            ("last.mat", "other"),
        ] {
            let output = &outputs[label];
            assert_eq!(output.time, 0.0);
            let bytes = output.mat_bytes().unwrap();
            let matrix = rumoca_mat::read_matrix(bytes, name).unwrap();
            assert_eq!((matrix.rows(), matrix.cols()), (2, 3));
            assert_eq!(matrix.column_major(), &[1.5, 0., 2., 11., -3., 12.25]);
        }
        assert_eq!(outputs["first.mat"].mat_bytes().unwrap().len(), 142);
        assert_eq!(outputs["second.mat"].mat_bytes().unwrap()[128], 14);
        assert_eq!(outputs["last.mat"].mat_bytes().unwrap()[128], 15);
    }
}

#[test]
fn assigned_calls_refuse_unavailable_or_unordered_inputs() {
    for (from, to) in [
        ("first.mat", "../escape.mat"),
        ("first.mat\",\"yy", "missing.mat\",\"yy"),
        ("add=true", "add=true,version=\"6\""),
        ("add=true", "add=false"),
        ("version=\"6\"", "version=\"7.3\""),
        ("when initial()", "when sample(0,1)"),
        (
            "    added :=",
            "    Results.say(\"between\");\n    added :=",
        ),
        (
            "    added :=",
            "  end when;\n  when initial() then\n    added :=",
        ),
    ] {
        let dae = fixture(FUNCTIONS, &INITIAL.replace(from, to));
        assert!(
            lower_dae_for_simulation(&dae, &SimOptions::default()).is_err(),
            "{to}"
        );
    }
}

#[test]
fn replay_requires_the_initial_guard_append_operand_and_exact_boolean_producer() {
    let dae = fixture(FUNCTIONS, INITIAL);
    let model = lower_dae_for_simulation(&dae, &SimOptions::default()).unwrap();
    let wire = serde_json::to_value(rumoca_sim::solve_model_wire(&model).unwrap()).unwrap();
    let replay = |wire: &serde_json::Value| {
        let bytes = serde_json::to_vec(wire).unwrap();
        rumoca_sim::deserialize_solve_model(&mut serde_json::Deserializer::from_slice(&bytes))
    };
    replay(&wire).unwrap();
    let mut forged = wire.clone();
    forged["problem"]["events"]["actions"]
        .as_array_mut()
        .unwrap()
        .swap(0, 1);
    assert!(replay(&forged).is_err());
    let first = "/problem/events/actions/0/kind/Matrix";
    for (path, value) in [
        (format!("{first}/receiver"), serde_json::json!(0)),
        (format!("{first}/write"), "Replace7".into()),
        (format!("{first}/receiver"), serde_json::Value::Null),
        (
            format!("{first}/program/programs/0/0/TensorLoad/input_start"),
            serde_json::json!(1),
        ),
        (
            format!("{first}/program/programs/0/1/Const/value"),
            serde_json::json!(1.0),
        ),
        (
            "/problem/events/action_conditions/programs/0/0/LoadP/index".into(),
            serde_json::json!(0),
        ),
        (
            "/problem/discrete/event_iteration_plan/runs/0/owner/MatrixReceipt/action_index".into(),
            serde_json::json!(3),
        ),
    ] {
        let mut forged = wire.clone();
        *forged.pointer_mut(&path).unwrap() = value;
        assert!(replay(&forged).is_err(), "{path}");
    }
}

#[test]
fn fmi_replay_preserves_outputs_and_independent_component_instances() {
    let dae = fixture(FUNCTIONS, INITIAL);
    let opts = options(SimExecutionPolicy::Interpreter);
    let lowered = rumoca_sim::lower_correlated_for_simulation_with_overrides(&dae, &opts).unwrap();
    let component = rumoca_phase_solve::fmi::finish_fmi_component(lowered).unwrap();
    let root = component.runtime_view().retain_assertion_root();
    let wire = rumoca_eval_solve::fmi_wire::retained_fmi_component_wire(&root).unwrap();
    let bytes = serde_json::to_vec(&wire).unwrap();
    let mut de = serde_json::Deserializer::from_slice(&bytes);
    let replay = rumoca_eval_solve::fmi_wire::deserialize_fmi_component(&mut de).unwrap();
    let a = rumoca_sim::simulate_fmi_component(component, &opts).unwrap();
    let b =
        rumoca_sim::simulate_fmi_component(replay, &options(SimExecutionPolicy::NativeRequired))
            .unwrap();
    assert_eq!(a.data, b.data);
    assert_eq!(a.matrix_outputs, b.matrix_outputs);
    let original = a.matrix_outputs["first.mat"].mat_bytes().unwrap();
    let copy = b.matrix_outputs["first.mat"].mat_bytes().unwrap();
    assert!(!std::ptr::eq(original, copy));
}
