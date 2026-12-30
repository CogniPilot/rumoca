use super::*;
use crate::msl_tools::band_table::BandTableMeta;
use serde_json::json;

#[test]
fn collapses_neither_failed_examples_nor_policy_skips_into_component_exclusions() {
    let table = BandTable::sealed(
        serde_json::from_value(json!([
            {"model_name":"Partial", "band":"absent", "exit_reason":"not_attempted"},
            {"model_name":"Modelica.Media.Examples.TwoPhaseWater.BaseProperties", "band":"absent", "exit_reason":"not_attempted"},
            {"model_name":"Modelica.Media.Examples.TwoPhaseWater.TestTwoPhaseStates", "band":"high"},
            {"model_name":"Failed", "band":"absent", "exit_reason":"sim_failed"},
            {"model_name":"Skipped", "band":"absent", "exit_reason":"excluded"}
        ])).unwrap(),
        BandTableMeta { git_commit: "abc1234".into(), ..Default::default() },
    );
    let quality = json!({
        "git_commit": "abc1234", "run_scope": "full", "parity_measured": true,
        "msl_version": "v4.1.0", "partial_model_names": ["Partial"], "partial_models": 1,
        "sim_target_models": 5,
        "trace_accuracy_stats": {
            "models_compared": 1, "skipped_models": 1, "missing_trace_models": 0,
            "trace_nonidentifiable_models": 0
        }
    });
    let text = render(&table, &quality).unwrap();
    assert!(text.contains("1/3 strict-high (33.33%). 1 failed"));
    assert!(text.contains("1/5 strict-high"));
    assert!(text.contains("1 compared, 1 skipped, 0 missing"));
    for (key, value) in [
        ("git_commit", json!("other")),
        ("run_scope", json!("partial")),
        ("partial_model_names", json!(["Unknown"])),
        ("sim_target_models", json!(4)),
    ] {
        let mut stale = quality.clone();
        stale[key] = value;
        assert!(render(&table, &stale).unwrap().is_empty(), "{key}");
    }
}
