//! Gating check for the lazy diffsol WASM addon: a correlated FMI component
//! produced by the main module must survive canonical serialization and
//! checked evaluation-owned Solve/FMI replay, then simulate identically. Derived JVP and
//! structural artifacts are absent from the wire and mechanically reconstructed
//! before component construction. An array model exercises the compact tensor
//! derivative path.

use rumoca::Compiler;
use rumoca_sim::{
    SimOptions, SimSolverMode, lower_correlated_for_simulation_with_overrides,
    lower_dae_for_simulation, simulate_fmi_component,
};

const ARRAY_SOURCE: &str = r#"
model ArrayDecay
  Real x[3](each start = 1.0);
equation
  for i in 1:3 loop
    der(x[i]) = -x[i];
  end for;
end ArrayDecay;
"#;

fn replay_wire(wire: &serde_json::Value) -> Result<rumoca_ir_solve::SolveModel, serde_json::Error> {
    let encoded = serde_json::to_string(wire).expect("encode SolveModel wire fixture");
    let mut deserializer = serde_json::Deserializer::from_str(&encoded);
    rumoca_eval_solve::model_wire::deserialize_solve_model(&mut deserializer)
}

fn assert_array_decay_owns_compact_jvp(model: &rumoca_ir_solve::SolveModel) {
    let directional = &model.artifacts.continuous;
    let compact = directional
        .compact_full_jacobian_v
        .as_ref()
        .expect("ArrayDecay must retain its reconstructed compact JVP");
    assert_eq!(compact.len().expect("compact JVP output width"), 3);
    assert!(
        directional.full_jacobian_v.is_empty(),
        "the compact owner must not duplicate its scalar programs"
    );
}

#[test]
fn solve_model_round_trip_simulates_identically() {
    let compiled = Compiler::new()
        .model("ArrayDecay")
        .compile_str(ARRAY_SOURCE, "array.mo")
        .expect("compile ArrayDecay");
    let opts = SimOptions {
        solver_mode: SimSolverMode::RkLike,
        t_end: 1.0,
        dt: Some(0.05),
        ..Default::default()
    };
    let lowered = lower_correlated_for_simulation_with_overrides(&compiled.dae, &opts)
        .expect("lower correlated model");
    lowered
        .model()
        .problem
        .validate()
        .expect("lowered SolveProblem must satisfy its construction contract");

    // The addon boundary: hand the correlated component construction across as JSON.
    let original_component =
        rumoca_phase_solve::fmi::finish_fmi_component(lowered).expect("finish original component");
    let root = original_component.runtime_view().retain_assertion_root();
    let wire = rumoca_eval_solve::fmi_wire::retained_fmi_component_wire(&root)
        .expect("construct FMI component wire");
    let json = serde_json::to_string(&wire).expect("serialize FMI component");
    let mut deserializer = serde_json::Deserializer::from_str(&json);
    let round_tripped = rumoca_eval_solve::fmi_wire::deserialize_fmi_component(&mut deserializer)
        .expect("replay FMI component");
    let round_tripped_model = round_tripped.runtime_view().model();
    assert_array_decay_owns_compact_jvp(round_tripped_model);
    assert!(
        round_tripped_model
            .artifacts
            .continuous
            .structural
            .derivative()
            .is_some(),
        "checked replay must reconstruct derivative structure"
    );

    let original = simulate_fmi_component(original_component, &opts).expect("simulate original");
    let after = simulate_fmi_component(round_tripped, &opts).expect("simulate round-tripped");

    assert_eq!(
        original.names, after.names,
        "variable names changed after round-trip"
    );
    assert_eq!(
        original.data.len(),
        after.data.len(),
        "series count changed after round-trip"
    );
    for (i, (a, b)) in original.data.iter().zip(after.data.iter()).enumerate() {
        assert_eq!(
            a.len(),
            b.len(),
            "series {i} length changed after round-trip"
        );
        for (j, (va, vb)) in a.iter().zip(b.iter()).enumerate() {
            assert!(
                (va - vb).abs() < 1e-12,
                "series {i}[{j}] differs after round-trip: {va} vs {vb}"
            );
        }
    }

    // Sanity: the indexed array variable is present and physically reasonable.
    let xi = original
        .names
        .iter()
        .position(|n| n == "x[1]")
        .expect("x[1] should be an output of the array model");
    let last = *original.data[xi].last().expect("non-empty x[1] series");
    assert!(
        (last - (-1.0_f64).exp()).abs() < 0.05,
        "x[1](1) should be ~e^-1, got {last}"
    );
}

#[test]
fn solve_model_wire_rejects_caller_supplied_jvp_artifacts() {
    let compiled = Compiler::new()
        .model("ArrayDecay")
        .compile_str(ARRAY_SOURCE, "array.mo")
        .expect("compile ArrayDecay");
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("lower solve model");
    assert_array_decay_owns_compact_jvp(&model);

    let model_wire =
        rumoca_eval_solve::model_wire::solve_model_wire(&model).expect("construct SolveModel wire");
    let mut wire = serde_json::to_value(model_wire).expect("serialize SolveModel");
    assert!(
        wire.get("artifacts").is_none(),
        "derived artifacts must be unrepresentable in the canonical wire"
    );
    wire["artifacts"] = serde_json::json!({
        "continuous": {
            "full_jacobian_v": {
                "programs": [],
                "program_spans": [],
                "output_indices": []
            }
        }
    });

    let error = replay_wire(&wire)
        .expect_err("wire replay must reject caller-supplied derivative artifacts");
    assert!(
        error.to_string().contains("unknown field `artifacts`"),
        "the rejection must identify the unproved artifact claim: {error}"
    );
}

#[test]
fn solve_model_replay_rejects_unproved_root_correlations() {
    let compiled = Compiler::new()
        .model("ArrayDecay")
        .compile_str(ARRAY_SOURCE, "array.mo")
        .expect("compile ArrayDecay");
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("lower solve model");
    let model_wire =
        rumoca_eval_solve::model_wire::solve_model_wire(&model).expect("construct SolveModel wire");
    let wire = serde_json::to_value(model_wire).expect("serialize SolveModel");

    let mut missing_calls = wire.clone();
    missing_calls
        .as_object_mut()
        .expect("SolveModel wire is an object")
        .remove("pure_calls");
    let error = replay_wire(&missing_calls).expect_err("pure-call owner table is mandatory");
    assert!(error.to_string().contains("pure_calls"), "{error}");

    let mut wrong_vector = wire.clone();
    wrong_vector["initial_y"] =
        serde_json::to_value(rumoca_ir_solve::SolveInitialValues::from(vec![1.0, 1.0])).unwrap();
    let error =
        replay_wire(&wrong_vector).expect_err("runtime vector extent is construction-owned");
    assert!(error.to_string().contains("initial_y"), "{error}");

    let mut wrong_metadata = wire.clone();
    wrong_metadata["visible_projection"][0]["binding"] = serde_json::json!("forged");
    let error = replay_wire(&wrong_metadata)
        .expect_err("visible names and metadata are one correlated projection");
    assert!(
        error
            .to_string()
            .contains("shape differs from original storage extent"),
        "{error}"
    );

    for removed in ["visible_names", "visible_value_rows", "variable_meta"] {
        let mut legacy = wire.clone();
        legacy[removed] = serde_json::json!([]);
        let error = replay_wire(&legacy).expect_err("old visible owners have no reader");
        assert!(error.to_string().contains(removed), "{error}");
    }
    let mut legacy_schema = wire.clone();
    legacy_schema["schema_version"] = serde_json::json!(3);
    let error = replay_wire(&legacy_schema).expect_err("old model schema has no reader");
    assert!(
        error
            .to_string()
            .contains("unsupported SolveModel schema_version"),
        "{error}"
    );

    let mut unsupported = wire;
    unsupported["schema_version"] = serde_json::json!(
        rumoca_eval_solve::model_wire::SOLVE_MODEL_SCHEMA_VERSION.saturating_add(1)
    );
    let error = replay_wire(&unsupported).expect_err("unsupported wire schema must fail closed");
    assert!(
        error
            .to_string()
            .contains("unsupported SolveModel schema_version"),
        "{error}"
    );
}

#[test]
fn solve_model_wire_view_fails_closed_before_serialization() {
    let compiled = Compiler::new()
        .model("ArrayDecay")
        .compile_str(ARRAY_SOURCE, "array.mo")
        .expect("compile ArrayDecay");
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("lower solve model");

    let mut wrong_vector = model.clone();
    let mut values = wrong_vector.initial_y.to_vec();
    values.pop();
    wrong_vector.initial_y = values.into();
    let error = rumoca_eval_solve::model_wire::solve_model_wire(&wrong_vector)
        .expect_err("wire construction must reject an uncorrelated runtime vector");
    assert!(error.to_string().contains("initial_y"), "{error}");

    let mut unsupported_artifact = model;
    unsupported_artifact.artifacts.continuous.mass_matrix = rumoca_ir_solve::MassMatrix::Diagonal {
        values: vec![1.0, 1.0, 1.0],
    };
    let error = rumoca_eval_solve::model_wire::solve_model_wire(&unsupported_artifact)
        .expect_err("wire construction must not silently omit a semantic artifact");
    assert!(
        error.to_string().contains("non-identity mass matrix"),
        "{error}"
    );
}

const NESTED_OUTPUT_SOURCE: &str = r#"
model Stage
  output Real x(start = 1, fixed = true);
equation
  der(x) = -x;
end Stage;

model NestedOutput
  Stage stage;
  output Real y;
equation
  y = 2*stage.x;
end NestedOutput;
"#;

/// A nested output's declared prefix crosses the FMI component wire and is
/// recorded only where the exported causality does not state it; a payload
/// written under the previous component schema is refused.
#[test]
fn fmi_component_wire_carries_declared_causality() {
    use rumoca_ir_solve::fmi::{FmiCausality, FmiDeclaredCausality};

    let compiled = Compiler::new()
        .model("NestedOutput")
        .compile_str(NESTED_OUTPUT_SOURCE, "nested.mo")
        .expect("compile NestedOutput");
    let lowered =
        lower_correlated_for_simulation_with_overrides(&compiled.dae, &SimOptions::default())
            .expect("lower correlated model");
    let original_component =
        rumoca_phase_solve::fmi::finish_fmi_component(lowered).expect("finish original component");
    let root = original_component.runtime_view().retain_assertion_root();
    let wire = rumoca_eval_solve::fmi_wire::retained_fmi_component_wire(&root)
        .expect("construct FMI component wire");
    let json = serde_json::to_string(&wire).expect("serialize FMI component");
    let mut deserializer = serde_json::Deserializer::from_str(&json);
    let component = rumoca_eval_solve::fmi_wire::deserialize_fmi_component(&mut deserializer)
        .expect("replay FMI component");
    let causality = |name: &str| {
        let variable = component
            .variables()
            .iter()
            .find(|variable| variable.name() == name)
            .unwrap_or_else(|| panic!("`{name}` is published"));
        (variable.causality(), variable.declared_causality())
    };
    assert_eq!(
        causality("stage.x"),
        (FmiCausality::Local, Some(FmiDeclaredCausality::Output))
    );
    assert_eq!(causality("y"), (FmiCausality::Output, None));

    let current = format!(
        "\"schema_version\":{}",
        rumoca_eval_solve::fmi_wire::FMI_COMPONENT_SCHEMA_VERSION
    );
    assert!(json.starts_with(&format!("{{{current}")), "{json}");
    let previous = rumoca_eval_solve::fmi_wire::FMI_COMPONENT_SCHEMA_VERSION - 1;
    let superseded = json.replacen(&current, &format!("\"schema_version\":{previous}"), 1);
    let mut deserializer = serde_json::Deserializer::from_str(&superseded);
    let error = rumoca_eval_solve::fmi_wire::deserialize_fmi_component(&mut deserializer)
        .map(|_| ())
        .expect_err("a superseded FMI component schema is refused");
    assert!(
        error
            .to_string()
            .contains(&format!("unsupported FMI component schema {previous}")),
        "{error}"
    );
}
