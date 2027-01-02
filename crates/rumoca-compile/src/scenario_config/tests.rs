use super::*;

#[test]
fn direct_scenario_parse_requires_typed_rumoca_marker() {
    let error = parse_scenario_config_file(
        r#"
[model]
name = "Examples.Ball"
"#,
    )
    .expect_err("a scenario without the authoritative marker must reject");
    assert!(error.to_string().contains("missing required `[rumoca]`"));

    let parsed = parse_scenario_config_file(
        r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"
"#,
    )
    .expect("the parsed marker admits the scenario");
    assert_eq!(parsed.rumoca.version, "1");
    assert_eq!(parsed.rumoca.task, ScenarioTask::Simulate);
}

#[test]
fn discovers_colocated_config_and_resolves_effective_settings() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config_path = temp.path().join("rumoca-scenario.toml");
    fs::write(
        &config_path,
        r#"
source_roots = ["libs/msl"]

[rumoca]
version = "1"
task = "simulate"

[model]
file = "Ball.mo"
name = "Examples.Ball"

[sim]
solver = "bdf"
t_end = 12.0
dt = 0.01
atol = 1e-7
rtol = 1e-6
source_root_overrides = ["libs/custom"]
"#,
    )
    .expect("write config");

    let config = ScenarioConfig::discover(temp.path())
        .expect("discover")
        .expect("exists");
    let fallback = EffectiveSimulationConfig {
        solver: "auto".to_string(),
        t_end: 5.0,
        dt: None,
        atol: None,
        rtol: None,
        output_dir: String::new(),
        source_root_paths: vec!["fallback".to_string()],
    };
    let effective = config
        .effective_for_model("Examples.Ball", &fallback)
        .unwrap();

    assert_eq!(effective.solver, "bdf");
    assert_eq!(effective.t_end, 12.0);
    assert_eq!(effective.dt, Some(0.01));
    assert_eq!(effective.atol, Some(1.0e-7));
    assert_eq!(effective.rtol, Some(1.0e-6));
    assert!(
        effective
            .source_root_paths
            .iter()
            .any(|path| path.ends_with("libs/msl")),
        "resolved paths: {:?}",
        effective.source_root_paths
    );
    assert!(
        effective
            .source_root_paths
            .iter()
            .any(|path| path.ends_with("libs/custom")),
        "resolved paths: {:?}",
        effective.source_root_paths
    );

    let all_paths = config.resolve_all_source_root_paths();
    assert_eq!(all_paths.len(), 2);
    assert!(all_paths.iter().any(|path| path.ends_with("libs/msl")));
    assert!(all_paths.iter().any(|path| path.ends_with("libs/custom")));
}

#[test]
fn load_or_default_without_colocated_configs_is_empty() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config = ScenarioConfig::load_or_default(temp.path()).expect("load");
    assert!(config.configs.is_empty());
    assert!(config.resolve_all_source_root_paths().is_empty());
}

#[test]
fn load_or_default_ignores_unrelated_toml_files() {
    let temp = tempfile::tempdir().expect("tempdir");
    fs::write(
        temp.path().join("Cargo.toml"),
        r#"
[package]
name = "not-a-rumoca-scenario"
version = "0.8.13"
"#,
    )
    .expect("write cargo toml");

    let config = ScenarioConfig::load_or_default(temp.path()).expect("load");
    assert!(config.configs.is_empty());
    assert!(
        config.diagnostics.is_empty(),
        "unexpected diagnostics: {:?}",
        config.diagnostics
    );
}

#[test]
fn load_or_default_reports_malformed_scenario_file() {
    let temp = tempfile::tempdir().expect("tempdir");
    fs::write(
        temp.path().join("rumoca-scenario.toml"),
        r#"
[rumoca]
version = "1"
task = "simulate"
[model
"#,
    )
    .expect("write scenario toml");

    let config = ScenarioConfig::load_or_default(temp.path()).expect("load");
    assert!(config.configs.is_empty());
    assert!(
        config
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.contains("Failed to parse TOML config")),
        "expected malformed scenario diagnostic, got {:?}",
        config.diagnostics
    );
}

#[test]
fn write_preset_updates_colocated_model_scenario() {
    let temp = tempfile::tempdir().expect("tempdir");
    let source_path = temp.path().join("Examples").join("Ball.mo");
    fs::create_dir_all(source_path.parent().expect("source parent")).expect("mkdir");
    fs::write(
        &source_path,
        r#"
within Examples;
model Ball
  Real x;
equation
  der(x) = 1;
end Ball;
"#,
    )
    .expect("write model");

    write_model_simulation_preset(
        temp.path(),
        "Examples.Ball",
        SimulationModelOverride {
            solver: Some("bdf".to_string()),
            t_end: Some(3.0),
            dt: Some(0.1),
            atol: Some(1.0e-7),
            rtol: Some(1.0e-6),
            ..Default::default()
        },
    )
    .expect("write preset");

    let config_path = source_path.with_file_name("rumoca-scenario.ball.toml");
    let text = fs::read_to_string(&config_path).expect("read colocated config");
    assert!(text.contains("[rumoca]"));
    assert!(text.contains("version = \"1\""));
    assert!(text.contains("name = \"Examples.Ball\""));
    assert!(text.contains("[sim]"));
    assert!(text.contains("solver = \"bdf\""));
    assert!(text.contains("atol ="));
    assert!(text.contains("rtol ="));
    assert!(
        temp.path()
            .read_dir()
            .expect("temp root entries")
            .all(|entry| {
                !entry
                    .expect("temp root entry")
                    .file_name()
                    .to_string_lossy()
                    .starts_with(".rumoca")
            }),
        "scenario config must not create hidden rumoca project state"
    );

    let snapshot = load_simulation_snapshot_for_model(
        temp.path(),
        "Examples.Ball",
        &EffectiveSimulationConfig::default(),
    )
    .expect("snapshot");
    assert_eq!(snapshot.effective.solver, "bdf");
    assert_eq!(snapshot.effective.t_end, 3.0);
    assert_eq!(snapshot.effective.atol, Some(1.0e-7));
    assert_eq!(snapshot.effective.rtol, Some(1.0e-6));
}

#[test]
fn write_views_preserves_existing_non_rumoca_sections() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config_path = temp.path().join("rumoca-scenario.interactive.toml");
    fs::write(
        &config_path,
        r#"
source_roots = ["../lib"]

[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"
file = "Ball.mo"

[input]
mode = "auto"
"#,
    )
    .expect("write config");

    write_plot_views_for_model(
        temp.path(),
        "Examples.Ball",
        vec![PlotViewConfig {
            id: "states".to_string(),
            title: "States".to_string(),
            view_type: "timeseries".to_string(),
            x: Some("time".to_string()),
            y: vec!["x".to_string()],
            script: None,
            script_path: None,
        }],
    )
    .expect("write views");

    let text = fs::read_to_string(&config_path).expect("read config");
    assert!(text.contains("[input]"));
    assert!(text.contains("mode = \"auto\""));
    assert!(text.contains("[[plot.views]]"));
}

#[test]
fn plot_view_wildcards_round_trip_through_toml() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config_path = temp.path().join("rumoca-scenario.interactive.toml");
    fs::write(
        &config_path,
        r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"
file = "Ball.mo"
"#,
    )
    .expect("write config");

    write_plot_views_for_model(
        temp.path(),
        "Examples.Ball",
        vec![PlotViewConfig {
            id: "states_outputs".to_string(),
            title: "States and Outputs".to_string(),
            view_type: "timeseries".to_string(),
            x: Some("time".to_string()),
            y: vec![
                "*states".to_string(),
                "*outputs".to_string(),
                "energy".to_string(),
            ],
            script: None,
            script_path: None,
        }],
    )
    .expect("write views");

    let text = fs::read_to_string(&config_path).expect("read config");
    assert!(
        text.contains("\"*states\""),
        "TOML keeps the *states wildcard"
    );
    assert!(
        text.contains("\"*outputs\""),
        "TOML keeps the *outputs wildcard"
    );

    let loaded = load_plot_views_for_model(temp.path(), "Examples.Ball").expect("load views");
    assert_eq!(loaded.len(), 1);
    assert_eq!(
        loaded[0].y,
        vec![
            "*states".to_string(),
            "*outputs".to_string(),
            "energy".to_string(),
        ],
        "wildcards and explicit output names survive the round trip verbatim",
    );
}

#[test]
fn parse_views_payload_preserves_output_wildcards() {
    let payload = serde_json::json!([
        {
            "id": "mixed",
            "title": "Mixed",
            "type": "timeseries",
            "x": "time",
            "y": ["*states", "*outputs", "*all", "power"]
        }
    ]);

    let views = parse_views_payload(&payload).expect("wildcard view payload parses");
    assert_eq!(views.len(), 1);
    assert_eq!(
        views[0].y,
        vec![
            "*states".to_string(),
            "*outputs".to_string(),
            "*all".to_string(),
            "power".to_string(),
        ],
    );
}

#[test]
fn parse_views_payload_accepts_scatter_series_from_editor() {
    let payload = serde_json::json!([
        {
            "id": "scatter_main",
            "title": "Phase",
            "type": "scatter",
            "x": "time",
            "y": ["x"],
            "scatterSeries": [
                { "name": "x vs time", "x": "time", "y": "x" }
            ]
        }
    ]);

    let views = parse_views_payload(&payload).expect("scatter view payload parses");
    assert_eq!(views.len(), 1);
    assert_eq!(views[0].id, "scatter_main");
    assert_eq!(views[0].view_type, "scatter");
}

#[test]
fn input_enabled_scenario_defaults_to_results_panel_viewer() {
    let descriptor = scenario_config_response(
        r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Vehicle"
file = "Vehicle.mo"

[input]
mode = "auto"

[locals.throttle]
type = "float"
default = 0.0

[signals.model_inputs]
throttle = "local:throttle"
"#,
    );

    assert_eq!(
        descriptor
            .get("viewerMode")
            .and_then(serde_json::Value::as_str),
        Some("results_panel")
    );
    assert_eq!(
        descriptor
            .get("inputEnabled")
            .and_then(serde_json::Value::as_bool),
        Some(true)
    );
}

#[test]
fn write_preset_preserves_unmanaged_sim_keys() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config_path = temp.path().join("rumoca-scenario.toml");
    fs::write(
        &config_path,
        r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"
file = "Ball.mo"

[sim]
mode = "realtime"
output = "ball.html"
solver = "auto"
"#,
    )
    .expect("write config");

    write_model_simulation_preset(
        temp.path(),
        "Examples.Ball",
        SimulationModelOverride {
            solver: Some("bdf".to_string()),
            t_end: Some(4.0),
            ..Default::default()
        },
    )
    .expect("write preset");

    let text = fs::read_to_string(&config_path).expect("read config");
    assert!(text.contains("mode = \"realtime\""));
    assert!(text.contains("output = \"ball.html\""));
    assert!(text.contains("solver = \"bdf\""));
    assert!(text.contains("t_end = 4.0"));
}

#[test]
fn clear_preset_preserves_unmanaged_sim_keys() {
    let temp = tempfile::tempdir().expect("tempdir");
    let config_path = temp.path().join("rumoca-scenario.toml");
    fs::write(
        &config_path,
        r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"
file = "Ball.mo"

[sim]
mode = "lockstep"
output = "ball.html"
solver = "bdf"
t_end = 2.0
dt = 0.01
"#,
    )
    .expect("write config");

    clear_model_simulation_preset(temp.path(), "Examples.Ball").expect("clear preset");

    let text = fs::read_to_string(&config_path).expect("read config");
    assert!(text.contains("[sim]"));
    assert!(text.contains("mode = \"lockstep\""));
    assert!(text.contains("output = \"ball.html\""));
    assert!(!text.contains("solver ="));
    assert!(!text.contains("t_end ="));
    assert!(!text.contains("dt ="));
}

#[test]
fn from_files_reads_config_without_filesystem() {
    // The browser editor path: parse an in-memory file set (no disk access).
    let files = vec![
        (
            PathBuf::from("rumoca-scenario.Ball.toml"),
            r#"
[rumoca]
version = "1"
task = "simulate"

[model]
name = "Examples.Ball"

[sim]
solver = "bdf"
t_end = 7.0
"#
            .to_string(),
        ),
        (PathBuf::from("Ball.mo"), "model Ball end Ball;".to_string()),
    ];

    let config = ScenarioConfig::from_files(Path::new(""), files);
    let effective = config
        .effective_for_model("Examples.Ball", &EffectiveSimulationConfig::default())
        .unwrap();
    assert_eq!(effective.solver, "bdf");
    assert_eq!(effective.t_end, 7.0);
}

#[test]
fn from_files_colocates_new_config_next_to_model_source() {
    // A new preset for a model whose .mo lives in a subdirectory should write a
    // colocated `rum.<stem>.toml` next to it, resolved from the in-memory map.
    let files = vec![(
        PathBuf::from("models/Ball.mo"),
        "model Ball end Ball;".to_string(),
    )];
    let mut config = ScenarioConfig::from_files(Path::new(""), files);
    config
        .set_model_simulation_preset(
            "Ball",
            SimulationModelOverride {
                solver: Some("bdf".to_string()),
                ..SimulationModelOverride::default()
            },
        )
        .unwrap();
    let (path, text) = config
        .compute_write_for_model("Ball")
        .expect("write exists")
        .expect("render ok");
    assert_eq!(path, PathBuf::from("models/rumoca-scenario.ball.toml"));
    assert!(text.contains("solver = \"bdf\""));
    assert!(text.contains("[rumoca]"));
}

#[test]
fn codegen_default_owner_preserves_selected_profile_identity() {
    let a = Path::new("models/rumoca-scenario.a-b.toml");
    let b = Path::new("models/rumoca-scenario.a_b.toml");
    let text = "[rumoca]\nversion=\"1\"\ntask=\"codegen\"\n[model]\nfile=\"M.mo\"\nname=\"M\"\n[codegen]\ntarget=\"c-ode\"";
    let config = parse_scenario_config_file(text).unwrap();
    assert_eq!(
        scenario_codegen_output_path(a, &config).unwrap(),
        Path::new("models/rumoca-scenario.a-b_out")
    );
    assert_eq!(
        scenario_codegen_output_path(b, &config).unwrap(),
        Path::new("models/rumoca-scenario.a_b_out")
    );
    let descriptor = scenario_config_response_for_path(text, a);
    assert_eq!(descriptor["defaultOutputDir"], "rumoca-scenario.a-b_out");
}

#[test]
fn scenario_marker_round_trips_both_tasks_without_inventing_authored_fields() {
    use serde_json::json;
    let workspace = ScenarioConfig::from_files(Path::new(""), Vec::new());
    for (task, name) in [
        (ScenarioTask::Simulate, "simulate"),
        (ScenarioTask::Codegen, "codegen"),
    ] {
        let (_, text) = workspace
            .default_scenario_config_for_task("M", task)
            .unwrap();
        let mut config = scenario_config_full_to_json(&text)["config"].clone();
        assert_eq!(config["rumoca"], json!({"version":"1","task":name}));
        config["rumoca"]["extension"] = json!("keep");
        let written = scenario_config_text_from_json(&config).unwrap();
        assert_eq!(
            parse_scenario_config_file(&written).unwrap().rumoca.task,
            task
        );
        assert_eq!(
            scenario_config_full_to_json(&written)["config"]["rumoca"],
            config["rumoca"]
        );
    }
    for document in [
        json!({}),
        json!({"rumoca":null}),
        json!({"rumoca":["1","simulate"]}),
        json!({"rumoca":{"version":"1"}}),
        json!({"rumoca":{"task":"simulate"}}),
        json!({"rumoca":{"version":1,"task":"simulate"}}),
        json!({"rumoca":{"version":"2","task":"simulate"}}),
        json!({"rumoca":{"version":"1","task":"typo"}}),
    ] {
        assert!(
            scenario_config_text_from_json(&document).is_err(),
            "{document}"
        );
        if let Ok(toml) = toml::to_string(&document) {
            assert!(parse_scenario_config_file(&toml).is_err(), "{toml}");
        }
    }
}

#[test]
fn virtual_creation_preserves_an_unindexed_scenario() {
    let path = PathBuf::from("rumoca-scenario.m.toml");
    for text in [
        "[broken",
        "[rumoca]\nversion='2'\ntask='simulate'\n[model]\nname='M'",
    ] {
        let mut workspace =
            ScenarioConfig::from_files(Path::new(""), vec![(path.clone(), text.into())]);
        assert!(
            workspace
                .set_model_simulation_preset("M", SimulationModelOverride::default())
                .is_err()
        );
        assert!(workspace.compute_write_for_model("M").is_none());
    }
}

#[test]
fn editor_preserves_raw_toml_when_numbers_would_be_lost() {
    for value in [
        "inf",
        "-inf",
        "nan",
        "9007199254740993",
        "-9007199254740993",
    ] {
        let response = scenario_config_full_to_json(&format!("[extra]\nk=[{value}]"));
        assert_eq!(response["ok"], false);
        assert!(response.get("config").is_none());
    }
    let response = scenario_config_full_to_json("[extra]\nk=[9007199254740991]");
    assert_eq!(response["config"]["extra"]["k"][0], 9007199254740991_i64);
}

#[test]
fn invalid_preset_fields_and_root_entries_are_not_omitted() {
    use serde_json::json;
    for bad in [
        json!({"dt":"typo"}),
        json!({"solver":1}),
        json!({"sourceRootOverrides":["a",3]}),
    ] {
        assert!(simulation_override_from_json(&bad).is_none());
    }
    assert!(source_roots_from_json(&json!({"sourceRootPaths":[42]})).is_none());
    let preset = simulation_override_from_json(&json!({"tEnd":2,"dt":null})).unwrap();
    assert_eq!(preset.t_end, Some(2.0));
    assert_eq!(preset.dt, None);
    let base = "[rumoca]\nversion='1'\ntask='simulate'\n[sim]\nsolver=";
    assert!(parse_scenario_config_file(&format!("{base}'RK_Like'")).is_ok());
    assert!(parse_scenario_config_file(&format!("{base}'rk-typo'")).is_err());
}
