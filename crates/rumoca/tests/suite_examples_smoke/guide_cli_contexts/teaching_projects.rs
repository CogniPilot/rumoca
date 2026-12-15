//! Disposable caller-owned projects for the guide's literal placeholder paths.

use std::path::Path;
use std::process::Command;

use super::{Entry, repository_root};

const MODEL: &str = "model Model\n  Real x(start=1, fixed=true);\n  Real v(start=0, fixed=true);\nequation\n  der(x)=v;\n  der(v)=-x;\nend Model;\n";

fn write(root: &Path, path: &str, source: &str) {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().expect("fixture parent")).unwrap();
    std::fs::write(path, source).unwrap();
}

fn fixtures(root: &Path) {
    write(root, "Model.mo", MODEL);
    write(root, "MyModel.mo", &MODEL.replace("Model", "MyModel"));
    write(root, "models/Ball.mo", &MODEL.replace("Model", "Ball"));
    write(root, "src/Model.mo", MODEL);
    for name in ["my.jinja", "my_template.jinja"] {
        write(root, name, "caller-owned flat template: {{ model_name }}\n");
    }
    let source = repository_root().join("examples/codegen/checked_dae_report");
    for name in ["target.toml", "checked_dae_report.txt.jinja"] {
        write(
            root,
            &format!("path/to/my_target/{name}"),
            &std::fs::read_to_string(source.join(name)).unwrap(),
        );
    }
}

pub(super) fn selected(entry: &Entry) -> bool {
    matches!(
        entry.page.as_str(),
        "codegen/custom-targets.md"
            | "simulation/inspect.md"
            | "language/support-status.md"
            | "tools/fmt-lint.md"
    ) || (entry.page == "tools/cli.md"
        && entry.argv.iter().all(|argv| {
            matches!(
                argv.first().map(String::as_str),
                Some("compile" | "cache" | "completions")
            )
        }))
        || (entry.page == "codegen/targets.md" && entry.argv == vec![vec!["targets".to_owned()]])
}

pub(super) fn execute(entries: &[Entry]) {
    let mut executed = 0;
    for entry in entries.iter().filter(|entry| selected(entry)) {
        assert!(
            !entry.argv.is_empty(),
            "teaching context contains no CLI command: {}",
            entry.location()
        );
        let dir = tempfile::tempdir().expect("disposable teaching project");
        fixtures(dir.path());
        for argv in &entry.argv {
            let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
                .args(argv)
                .arg("--cache-dir")
                .arg(dir.path().join("cache"))
                .current_dir(dir.path())
                .output()
                .expect("execute the original teaching-context argv");
            assert!(
                output.status.success(),
                "{} {argv:?}\n{}\n{}",
                entry.location(),
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr)
            );
            executed += 1;
        }
        verify_artifacts(entry, dir.path());
    }
    assert_eq!(
        executed, 31,
        "review teaching-context execution roster changes"
    );
    eprintln!("{executed} actual CLI teaching-project commands executed");
}

pub(super) fn first_model() {
    let output = super::python()
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/suite_examples_smoke/guide_cli_contexts/first_model.py"),
        )
        .arg(repository_root())
        .arg(env!("CARGO_BIN_EXE_rumoca"))
        .output()
        .expect("execute both authored first-model commands");
    assert!(
        output.status.success(),
        "{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    eprintln!("{}", String::from_utf8_lossy(&output.stdout));
}

pub(super) fn aca01(entries: &[Entry]) {
    let entry = entries
        .iter()
        .find(|entry| entry.page == "fea/aca01.md")
        .expect("inventoried ACA01 command");
    let [argv] = entry.argv.as_slice() else {
        panic!("the ACA01 guide should show one CLI command");
    };
    let [args @ .., flag, filename] = argv.as_slice() else {
        panic!("the ACA01 guide should name its CSV output");
    };
    assert_eq!(flag, "-o");
    assert_eq!(filename, "aca01.csv");

    let dir = tempfile::tempdir().expect("disposable ACA01 output directory");
    let csv = dir.path().join(filename);
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .args(args)
        .arg(flag)
        .arg(&csv)
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .current_dir(repository_root())
        .output()
        .expect("execute the ACA01 guide command");
    assert!(
        output.status.success(),
        "{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    verify_aca01_trace(&std::fs::read_to_string(csv).unwrap());
}

fn verify_aca01_trace(csv: &str) {
    let mut rows = csv.lines();
    let names: Vec<_> = rows.next().expect("ACA01 CSV header").split(',').collect();
    let columns = ["tipDisplacement", "tipRotation", "rootMoment"].map(|name| {
        names
            .iter()
            .position(|candidate| *candidate == name)
            .unwrap_or_else(|| panic!("missing {name} in ACA01 CSV"))
    });
    let time = names.iter().position(|name| *name == "time").unwrap();
    for expected_time in [0.0, 0.001] {
        let row = rows.next().expect("ACA01 CSV initial and final samples");
        let values: Vec<_> = row.split(',').collect();
        assert!((values[time].parse::<f64>().unwrap() - expected_time).abs() <= 1e-12);
        let [tip, rotation, moment] = columns.map(|column| values[column].parse::<f64>().unwrap());
        for (actual, expected) in
            [tip, rotation, -moment]
                .into_iter()
                .zip([1.142857143e-3, 0.857142857e-3, -0.2])
        {
            assert!((actual - expected).abs() <= 0.005 * expected.abs());
        }
    }
    assert!(
        rows.next().is_none(),
        "ACA01 uses its authored sampling interval"
    );
}

fn verify_artifacts(entry: &Entry, root: &Path) {
    let has_argument = |argument: &str| entry.argv.iter().flatten().any(|value| value == argument);
    if entry.page == "codegen/custom-targets.md" && has_argument("my_template.jinja") {
        assert_eq!(
            std::fs::read_to_string(root.join("out.txt")).unwrap(),
            "caller-owned flat template: Model\n"
        );
    }
    if entry.page == "codegen/custom-targets.md" && has_argument("path/to/my_target") {
        let report = std::fs::read_to_string(root.join("out/Model_checked_dae.txt")).unwrap();
        assert!(
            report.contains("model Model")
                && report.contains("variables 2")
                && report.contains("checked-dae-report"),
            "{report}"
        );
    }
    if entry.page == "simulation/inspect.md" && has_argument("m.json") {
        let json: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(root.join("m.json")).unwrap()).unwrap();
        assert!(json.get("schema_version").is_some(), "{json}");
    }
    if entry.page == "tools/cli.md" && has_argument("out.json") {
        let json: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(root.join("out.json")).unwrap()).unwrap();
        assert!(json.is_object(), "{json}");
        assert!(
            std::fs::read_dir(root.join("out"))
                .unwrap()
                .next()
                .is_some()
        );
    }
}
