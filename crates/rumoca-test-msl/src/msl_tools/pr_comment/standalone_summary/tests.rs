use super::*;
use crate::msl_tools::band_table::BandTableMeta;
use serde_json::json;

const COMPONENT: &str = "Modelica.Media.Examples.TwoPhaseWater.BaseProperties";
const EXAMPLE: &str = "Modelica.Media.Examples.TwoPhaseWater.TestTwoPhaseStates";

#[test]
fn legacy_and_standalone_reports_use_the_same_denominator() {
    let names = ["Partial", COMPONENT, EXAMPLE, "Failed", "Skipped"];
    let targets = standalone::select("v4.1.0", names, &["Partial".into()].into()).unwrap();
    for legacy in [true, false] {
        let mut rows = vec![
            json!({"model_name":EXAMPLE, "band":"high"}),
            json!({"model_name":"Failed", "band":"absent", "exit_reason":"sim_failed"}),
            json!({"model_name":"Skipped", "band":"absent", "exit_reason":"excluded"}),
        ];
        if legacy {
            for name in ["Partial", COMPONENT] {
                rows.push(
                    json!({"model_name":name, "band":"absent", "exit_reason":"not_attempted"}),
                );
            }
        }
        let table = BandTable::sealed(
            serde_json::from_value(json!(rows)).unwrap(),
            BandTableMeta {
                git_commit: "abc1234".into(),
                ..Default::default()
            },
        );
        let mut quality = json!({
            "git_commit": "abc1234", "run_scope": "full", "parity_measured": true,
            "msl_version": "v4.1.0", "partial_model_names": ["Partial"], "partial_models": 1,
            "sim_target_models": rows.len(),
            "trace_accuracy_stats": {
                "models_compared": 1, "skipped_models": 1, "missing_trace_models": 0,
                "trace_nonidentifiable_models": 0
            }
        });
        for name in names {
            quality["model_states"][name] = json!({
                "stage":"compiled","trace":{"unscored":"not_simulated"},
                "certified":false,"roster":false,"compared_channels":0,"stage_seconds":{}
            });
        }
        if !legacy {
            quality["standalone_exclusions"] = json!(targets.exclusions);
        }
        let roster = report_targets(&mut quality).unwrap().unwrap();
        assert_eq!(quality["sim_target_models"], 3);
        let text = render(&table, &quality, &roster).unwrap();
        assert!(text.contains("1/3 strict-high (33.33%) at `abc1234`"));
        assert!(!text.contains("1/5"));
        assert!(text.contains("1 compared, 1 skipped, 0 missing"));
        assert!(text.contains("1 failed or did not run"));
        for (key, value) in [
            ("git_commit", json!("other")),
            ("run_scope", json!("partial")),
            ("sim_target_models", json!(4)),
        ] {
            let mut stale = quality.clone();
            stale[key] = value;
            assert!(render(&table, &stale, &roster).unwrap().is_empty(), "{key}");
        }
    }
}
