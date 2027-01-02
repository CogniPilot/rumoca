#[cfg(unix)]
mod offline;

use super::*;

use clap::Parser;
use serde_json::{Value, json};

const COMMIT: &str = "0123456789abcdef0123456789abcdef01234567";
const VERSION: &str = "1.2.0";
const MODEL: &str = "Example.Validation.Pulse";
const CONFIG_BYTES: &[u8] =
    br#"[{"library":"Example","libraryVersion":"1","libraryVersionNameForTests":"latest"}]"#;

fn html() -> String {
    format!(
        r##"Tested Library: Example_latest
<pre>{{&quot;version&quot;:&quot;{VERSION}&quot;,&quot;sha&quot;:&quot;{COMMIT}&quot;}}</pre>
Test started: 2026-09-08 08:00:00<br/>
OpenModelica Version: v2.0-test<br>
<table><tr><th>Total</th></tr><tr><td>1</td><td>1</td><td>1</td><td>1</td><td>1</td><td>1</td><td>1</td><td>1</td><td>1</td></tr></table>
<tr><th>Model</th><th>Simulate</th><th>Compile</th></tr>
<tr class="invalid"><td><a href="files/Example_latest_Pulse.err">{MODEL}</a></td><td bgcolor="#00FF00">0.01</td><td bgcolor="#00FF00">0.02</td></tr> "##
    )
}

fn example() -> Library {
    let mut lib = plan::libraries(CONFIG_BYTES, None).unwrap().pop().unwrap();
    lib.roster = Some(plan::parse(&lib, html().as_bytes()).unwrap());
    lib
}

#[test]
fn retains_flagged_models_and_checks_roster_identity_and_count() {
    let lib = example();
    let r = lib.roster.as_ref().unwrap();
    assert_eq!(r.models, [MODEL]);
    assert!(r.nonstandard.contains(MODEL));
    assert_eq!(r.version, VERSION);
    for bad in [
        html().replace("<td>1", "<td>2"),
        html().replace("Example_latest", "Other"),
        html().replace(MODEL, "Example.A/br"),
        html().replace(MODEL, "Example."),
        html().replace(MODEL, "Example..Pulse"),
        html().replace(MODEL, "Example.2vars"),
        html().replace(MODEL, "Example2.Pulse"),
        html().replace(MODEL, "Example"),
        html().replace(MODEL, "Wrong.Pulse"),
        html().replace(COMMIT, "HEAD"),
        format!("{}{}", html(), html()),
    ] {
        assert!(plan::parse(&lib, bad.as_bytes()).is_err());
    }
    let empty = html().replace("<td>1", "<td>0");
    let empty = empty.split_once("<tr class").unwrap().0;
    assert!(
        plan::parse(&lib, empty.as_bytes())
            .unwrap()
            .models
            .is_empty()
    );
}

#[test]
fn publishes_the_full_roster_and_identifies_the_omc_simulation_cohort() {
    let lib = example();
    let extra = r##"<tr><td><a href="files/compile.err">Example.Compile</a></td><td>-</td><td>-</td></tr>
<tr><td><a href="files/run.err">Example.Run</a></td><td>-</td><td bgcolor="#00FF00">0.01</td></tr>"##;
    let page = html().replacen("<td>1", "<td>3", 1).replace(
        "<td>1</td><td>1</td><td>1</td></tr></table>",
        "<td>2</td><td>1</td><td>1</td></tr></table>",
    ) + extra;
    let roster = plan::parse(&lib, page.as_bytes()).unwrap();
    assert_eq!(roster.models.len(), 3);
    assert_eq!(roster.upstream.compiled, 2);
    assert_eq!(roster.upstream.simulated, 1);
    assert_eq!(roster.upstream.excluded["Example.Compile"], "compilation");
    assert_eq!(roster.upstream.excluded["Example.Run"], "simulation");
    assert!(!roster.upstream.excluded.contains_key(MODEL));
    for broken in [
        page.replace("#00FF00", "#FF0000"),
        page.replace("Compile</th>", "Broken</th>"),
    ] {
        assert!(plan::parse(&lib, broken.as_bytes()).is_err());
    }
}

#[test]
fn configuration_names_are_unique_and_package_requests_are_data_only() {
    assert!(plan::libraries(br#"[{"library":"P"},{"library":"P"}]"#, None).is_err());
    assert!(plan::libraries(CONFIG_BYTES, Some("Wrong")).is_err());
    let config=br#"[{"library":"Lib","libraryVersion":"default","configExtraName":"noopt","runOnceBeforeTesting":["irrelevant"]}]"#;
    assert_eq!(plan::libraries(config, None).unwrap()[0].id, "Lib_noopt");
    let mut lib = example();
    lib.extras = vec![("Modelica".into(), "default".into())];
    let r = lib.roster.as_ref().unwrap();
    let script = stage::install_script(&lib, r).unwrap();
    assert!(script.contains("installPackage(Example, \"1.2.0\", exactMatch=true)"));
    assert!(script.contains("installPackage(Modelica, \"\", exactMatch=false)"));
    lib.extras[0].1 = "bad\"text".into();
    assert!(stage::install_script(&lib, r).is_err());
    lib.extras[0] = ("Bad.Name".into(), "1.0".into());
    assert!(stage::install_script(&lib, r).is_err());
}

#[test]
fn shards_spread_related_examples_without_losing_models() {
    for size in [1, 179, 180, 181, 360, 391, 1879] {
        let models: Vec<_> = (0..size).map(|i| format!("Example.M{i:04}")).collect();
        let mut lib = example();
        lib.roster.as_mut().unwrap().models = models.clone();
        let mut libraries = [lib, example()];
        let tasks = plan::distribute(&mut libraries).unwrap();
        let count = models.len().div_ceil(180);
        assert_eq!(tasks.len(), count + 1);
        let planned = &libraries[0].roster.as_ref().unwrap().models;
        assert_eq!(planned.len(), size);
        let mut start = 0;
        for (lane, task) in tasks[..count].iter().enumerate() {
            assert_eq!((task.library, task.start), (0, start));
            assert!(task.end - task.start <= 180);
            let chunk = &planned[task.start..task.end];
            assert!(chunk.iter().eq(models.iter().skip(lane).step_by(count)));
            start = task.end;
        }
        assert_eq!(start, size);
        let last = &tasks[count];
        assert_eq!((last.library, last.start, last.end), (1, 0, 1));
    }
}

#[test]
fn external_parity_requires_an_isolated_directory_and_an_exact_roster() {
    let parse = |more: &[&str]| {
        crate::Cli::try_parse_from(
            ["xtask", "verify", "msl-parity", "--library-root", "pkg"]
                .into_iter()
                .chain(more.iter().copied()),
        )
    };
    assert!(parse(&[]).is_err());
    assert!(parse(&["--sim-targets-file", "names"]).is_err());
    let common = ["--sim-targets-file", "names", "--results-dir", "out"];
    let command = parse(&common).unwrap().command;
    let crate::Commands::Verify(super::super::VerifyArgs {
        command: super::super::VerifyCommand::MslParity(args),
    }) = command
    else {
        panic!("expected a parity run")
    };
    let config = args.to_parity_config_json();
    assert_eq!(config["library_root"], "pkg");
    assert_eq!(config["all_omc_targets"], true);
    assert!(!args.uses_baseline_relative_quality_gate());
    for pair in [
        ["--shard", "1/3"],
        ["--quality-baseline", "baseline"],
        ["--sim-limit", "3"],
    ] {
        assert!(parse(&[&common[..], &pair].concat()).is_err());
    }
}

#[test]
fn parity_resolves_both_libraries_from_the_workspace_before_serializing() {
    let workspace = tempfile::tempdir().unwrap();
    let root = workspace.path();
    fs::create_dir(root.join("rumoca")).unwrap();
    let mut dirs = Options {
        library_root: Some(PathBuf::from("rumoca")),
        omc_library_root: Some(PathBuf::from("omc")),
    };
    assert!(dirs.resolve(root).is_err());
    fs::create_dir(root.join("omc")).unwrap();
    dirs.resolve(root).unwrap();
    let mut config = serde_json::Map::new();
    dirs.apply(&mut config);
    for (key, path) in [("library_root", "rumoca"), ("omc_library_root", "omc")] {
        let expected = root.join(path).canonicalize().unwrap();
        assert_eq!(config[key], json!(expected));
    }
    assert_eq!(config["all_omc_targets"], true);
}

fn fixture(root: &Path, measured: bool) -> Plan {
    let mut lib = example();
    let roster = lib.roster.as_ref().unwrap();
    let dir = root.join("library-results-0");
    fs::create_dir_all(&dir).unwrap();
    let save = |file: &str, payload: Value| write(&dir.join(file), &payload).unwrap();
    save(
        "inputs.json",
        json!({"task":0,"index_sha256":"index","roster_sha256":roster.digest,
        "packages":{"Example":{"sha":COMMIT,"version":VERSION}}}),
    );
    let status = if measured { "sim_ok" } else { "sim_failed" };
    save(
        "msl_results.json",
        json!({"git_commit":COMMIT,"msl_version":"external","model_results":[{
        "model_name":MODEL,"phase_reached":"Success","is_balanced":true,"sim_status":status}]}),
    );
    let compared = usize::from(measured);
    let mut trace = json!({"git_commit":COMMIT,"models":{},"models_candidate":compared,
        "models_compared":compared,"skipped_models":0,"missing_trace_models":0});
    if measured {
        trace["models"][MODEL] = json!({"model_name":MODEL,"samples_compared":12,"compared_variables":3,"max_channel_bounded_normalized_l1":0.0});
        trace["agreement_high"] = json!(1);
        trace["agreement_bands"] = json!({"high_agreement":1});
        trace["summary"] =
            json!({"initial_condition":{"models_with_unmeasured_initial_conditions":0}});
        save(
            "msl_band_table.json",
            json!({"git_commit":COMMIT,"omc_version":"1.25",
            "counts":{"compared_models":1,"high":1},"rows":[{"model_name":MODEL,"band":"high","compared_variables":3,"max_channel_bounded_normalized_l1":0.0}]}),
        );
    }
    save(
        "omc_simulation_reference.json",
        json!({"git_commit":COMMIT,"omc_version":"1.25",
        "msl_version":"external","models":{(MODEL):{"status":"success"}},"trace_comparison":trace}),
    );
    save("sim_trace_comparison.json", trace);
    Plan {
        config_sha256: "conf".into(),
        index_sha256: "index".into(),
        focused: true,
        tasks: plan::distribute(std::slice::from_mut(&mut lib)).unwrap(),
        libraries: vec![lib],
    }
}

fn public(root: &Path) -> Value {
    serde_json::from_slice(&fs::read(root.join("results.json")).unwrap()).unwrap()
}

#[test]
fn reports_measured_traces_separately_from_completion() {
    for measured in [true, false] {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        let plan = fixture(root, measured);
        assert_eq!(
            report::render(&plan, root, root, COMMIT, 42).is_ok(),
            measured
        );
        let results = &public(root)["libraries"][0]["results"];
        assert_eq!(results["totals"]["received"], 1);
        assert_eq!(results["totals"]["omc_completed"], 1);
        assert_eq!(results["totals"]["high"], usize::from(measured));
        assert_eq!(results["totals"]["compared"], usize::from(measured));
        let page = fs::read_to_string(root.join("libraries/Example_latest.md")).unwrap();
        assert_eq!(page.contains("Parity unmeasured"), !measured);
        assert!(page.contains("Pulse` †"));
    }
}

#[test]
fn a_missing_or_inconsistent_result_stays_visible_and_cannot_count() {
    for (file, key, wrong) in [
        ("inputs.json", "task", json!(1)),
        ("sim_trace_comparison.json", "summary", json!({})),
        ("msl_results.json", "git_commit", json!("stale")),
        ("msl_results.json", "model_results", json!([])),
        (
            "omc_simulation_reference.json",
            "models",
            json!({"Other":{"status":"success"}}),
        ),
        ("msl_band_table.json", "omc_version", json!("stale")),
        (
            "msl_band_table.json",
            "counts",
            json!({"compared_models":1,"high":0}),
        ),
        (
            "sim_trace_comparison.json",
            "agreement_bands",
            json!({"high_agreement":0}),
        ),
        (
            "sim_trace_comparison.json",
            "models",
            json!({(MODEL):{"model_name":MODEL,"samples_compared":0,"compared_variables":3,"max_channel_bounded_normalized_l1":0.0}}),
        ),
        ("sim_trace_comparison.json", "models_compared", json!(7)),
        ("msl_band_table.json", "", Value::Null),
    ] {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        let plan = fixture(root, true);
        let path = root.join("library-results-0").join(file);
        if key.is_empty() {
            fs::remove_file(&path).unwrap();
        } else {
            let mut record: Value = serde_json::from_slice(&read(&path).unwrap()).unwrap();
            record[key] = wrong;
            write(&path, &record).unwrap();
        }
        assert!(report::render(&plan, root, root, COMMIT, 42).is_err());
        let result = &public(root)["libraries"][0]["results"];
        assert_eq!(result["totals"]["received"], 0);
        assert_eq!(result["models"][0]["phase"], "unreported");
        assert!(!result["problems"].as_array().unwrap().is_empty());
    }
}

#[test]
fn parity_uses_the_upstream_simulations_even_when_tasks_are_missing() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    for stopped in [None, Some("compilation"), Some("simulation")] {
        let mut plan = fixture(root, true);
        let r = plan.libraries[0].roster.as_mut().unwrap();
        r.models
            .extend((1..1879).map(|i| format!("Example.Model{i}")));
        r.upstream.total = 1879;
        r.upstream.compiled = 1859;
        r.upstream.simulated = 1855;
        r.upstream.verified = 1780;
        for i in 1..=24 {
            let phase = if i <= 20 { "compilation" } else { "simulation" };
            let index = if stopped == Some(phase) && (i == 1 || i == 21) {
                0
            } else {
                i
            };
            r.upstream
                .excluded
                .insert(r.models[index].clone(), phase.into());
        }
        plan.tasks.push(Task {
            library: 0,
            start: 1,
            end: 1879,
        });
        assert!(report::render(&plan, root, root, COMMIT, 42).is_err());
        let results = &public(root)["libraries"][0]["results"];
        assert_eq!(results["totals"]["received"], 1);
        assert_eq!(results["totals"]["high"], 1);
        let c = &results["cohort"];
        assert_eq!(c["compile_targets"], 1859);
        assert_eq!(c["compiled"], usize::from(stopped != Some("compilation")));
        assert_eq!(c["simulation_targets"], 1855);
        assert_eq!(c["high_target"], 1763);
        for key in ["simulated", "references", "compared", "high"] {
            assert_eq!(c[key], usize::from(stopped.is_none()), "{key}");
        }
    }
}
