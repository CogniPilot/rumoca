use super::*;

struct ArtifactDirectory(PathBuf);

impl ArtifactDirectory {
    fn new(name: &str) -> Self {
        let path =
            std::env::temp_dir().join(format!("rumoca-worker-{name}-{}", std::process::id()));
        fs::create_dir_all(&path).expect("create artifact directory");
        Self(path)
    }
}

impl Drop for ArtifactDirectory {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn compile(source: &str, name: &str) -> Box<DaeCompilationResult> {
    let mut session = Session::default();
    session.add_document("artifact.mo", source).unwrap();
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery(name)
        .expect("compile source DAE")
}

fn state_names(dae: &rumoca_compile::compile::Dae) -> Vec<String> {
    dae.inspect(|view| {
        view.variables()
            .filter(|(_, variable)| variable.role() == VariableRole::State)
            .map(|(_, variable)| variable.name().to_string())
            .collect()
    })
}

#[test]
fn structural_artifact_records_the_dae_that_produced_solve() {
    // MLS §8.6: preserve x's fixed initial value while eliminating v = -x.
    let compiled = compile(
        "model SelectedDerivative
          Real x(start=1, fixed=true);
          Real v;
          Real a;
        equation
          der(x) = v;
          der(v) = a;
          v = -x;
        end SelectedDerivative;",
        "SelectedDerivative",
    );
    assert_eq!(state_names(&compiled.dae), ["x", "v"]);
    let directory = ArtifactDirectory::new("structural-artifact");
    let mut request = worker_tests::simulation_request("SelectedDerivative");
    request.output_dir = directory.0.clone();
    request.emit_json = true;
    request.emit_modelica = true;
    let progress = ProgressLog::new(&request.model_name, directory.0.join("progress.jsonl"));
    let result = build_worker_prepared_simulation(
        &compiled.dae,
        &SimOptions::default(),
        &progress,
        &request,
    )
    .map_err(|failure| failure.err)
    .expect("build prepared simulation");
    assert!(result.solve_error.is_none(), "{:?}", result.solve_error);
    let artifact: rumoca_compile::compile::Dae =
        serde_json::from_slice(&fs::read(directory.0.join("ir-structural-dae.json")).unwrap())
            .expect("structural artifact replays checked constructors");
    assert_eq!(state_names(&artifact), ["x"]);
    let bytes = fs::read(directory.0.join("ir-solve.json")).unwrap();
    let solve = rumoca_eval_solve::model_wire::deserialize_solve_model(
        &mut serde_json::Deserializer::from_slice(&bytes),
    )
    .expect("Solve artifact replays");
    assert_eq!(solve.state_scalar_count(), 1);
    assert_eq!(solve.problem.solver_name(0).unwrap(), "x");
}

#[test]
fn failed_reduction_does_not_publish_an_input_dae_as_structural_output() {
    let compiled = compile(
        "model Underdetermined
          Real x;
          Real y;
        equation
          der(x) = 1;
          der(x) = 2;
        end Underdetermined;",
        "Underdetermined",
    );
    let directory = ArtifactDirectory::new("failed-structural-artifact");
    let mut request = worker_tests::simulation_request("Underdetermined");
    request.output_dir = directory.0.clone();
    request.emit_json = true;
    request.emit_modelica = true;
    let outputs = [
        "ir-structural-dae.json",
        "ir-structural-dae.mo",
        "ir-solve.json",
    ];
    for output in outputs {
        fs::write(directory.0.join(output), "prior result").unwrap();
    }
    let foreign = directory.0.join("notes.txt");
    fs::write(&foreign, "keep").unwrap();
    remove_stale_stage_artifacts(&request);
    let progress = ProgressLog::new(&request.model_name, directory.0.join("progress.jsonl"));
    assert!(
        build_worker_prepared_simulation(
            &compiled.dae,
            &SimOptions::default(),
            &progress,
            &request,
        )
        .is_err()
    );
    for output in outputs {
        assert!(!directory.0.join(output).exists(), "published {output}");
    }
    assert_eq!(fs::read_to_string(foreign).unwrap(), "keep");
}

/// A timing-only request simulates and records its steps and timings, but
/// writes no trace; the same request without the flag writes one.
#[test]
fn a_timing_only_request_writes_no_trace() {
    let source = "model Decay\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\n  annotation(experiment(StopTime = 1));\nend Decay;\n";
    for timing_only in [false, true] {
        let directory = ArtifactDirectory::new(&format!("timing-only-{timing_only}"));
        let mut session = Session::default();
        session.add_document("decay.mo", source).unwrap();
        let mut request = super::worker_tests::simulation_request("Decay");
        request.output_dir = directory.0.clone();
        request.explicit_sim_target = true;
        request.timing_only = timing_only;
        let row = run_model_request(&mut session, &request, false);
        assert_eq!(row.sim_status.as_deref(), Some("sim_ok"), "{row:?}");
        let steps = row
            .sim_settings
            .as_ref()
            .map(|settings| settings.steps)
            .expect("the run records its settings");
        assert!(steps > 0, "{steps}");
        assert!(row.sim_run_seconds.is_some());
        assert_eq!(row.sim_trace_file.is_some(), !timing_only, "{row:?}");
        assert_eq!(
            artifact_path(&request, "sim-trace.json").is_file(),
            !timing_only
        );
    }
}

/// The trace file keeps its format while it is written from the simulation
/// result in place: the same keys in the same order, one data row per name
/// and one value per time.
#[test]
fn a_written_trace_keeps_its_format() {
    let source = "model Decay\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\n  annotation(experiment(StopTime = 1));\nend Decay;\n";
    let directory = ArtifactDirectory::new("trace-format");
    let mut session = Session::default();
    session.add_document("decay.mo", source).unwrap();
    let mut request = super::worker_tests::simulation_request("Decay");
    request.output_dir = directory.0.clone();
    request.explicit_sim_target = true;
    let row = run_model_request(&mut session, &request, false);
    assert_eq!(row.sim_status.as_deref(), Some("sim_ok"), "{row:?}");
    let text = fs::read_to_string(artifact_path(&request, "sim-trace.json")).unwrap();
    let trace: serde_json::Value = serde_json::from_str(&text).unwrap();
    let keys = trace
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect::<Vec<_>>();
    assert_eq!(
        keys[..5],
        ["model_name", "n_states", "times", "names", "data"]
    );
    assert_eq!(trace["model_name"], "Decay");
    assert_eq!(trace["n_states"], 1);
    let times = trace["times"].as_array().unwrap();
    let names = trace["names"].as_array().unwrap();
    let data = trace["data"].as_array().unwrap();
    assert!(times.len() > 1, "{}", times.len());
    assert!(names.iter().any(|name| name == "x"), "{names:?}");
    assert_eq!(data.len(), names.len());
    for column in data {
        assert_eq!(column.as_array().unwrap().len(), times.len());
    }
}
