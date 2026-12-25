//! Native simulation must capture the existing strict selection and invalidate
//! it when the package namespace or a local redeclaration changes.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn simulate(base: &Path, roots: &[&Path]) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_rumoca"));
    command
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(base.join("local/Probe.mo"))
        .args([
            "--model",
            "Probe",
            "--t-end",
            "0.001",
            "--dt",
            "0.001",
            "--verbose",
        ])
        .arg("--cache-dir")
        .arg(base.join("cache"))
        .arg("-o")
        .arg(base.join("result.csv"));
    for root in roots {
        command.arg("--source-root").arg(root);
    }
    command.output().expect("run rumoca sim")
}

fn check_result(base: &Path, output: Output, expected: &str, reused: bool) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    assert_eq!(
        stderr.contains("Reused strict source closure"),
        reused,
        "{stderr}"
    );
    let output = fs::read_to_string(base.join("result.csv")).unwrap();
    assert_eq!(output.lines().next(), Some("time,item.value,y"));
    assert_eq!(output.lines().nth(1), Some(expected));
}

fn write_root(root: &Path, first: u32) {
    fs::create_dir_all(root).unwrap();
    fs::write(
        root.join("package.mo"),
        "package DemoLibrary end DemoLibrary;",
    )
    .unwrap();
    fs::write(
        root.join("Contract.mo"),
        "within DemoLibrary; partial model Contract output Real value; end Contract;",
    )
    .unwrap();
    fs::write(
        root.join("First.mo"),
        format!(
            "within DemoLibrary; model First extends Contract; equation value = {first}; end First;"
        ),
    )
    .unwrap();
    fs::write(
        root.join("Second.mo"),
        "within DemoLibrary; model Second extends Contract; equation value = 5; end Second;",
    )
    .unwrap();
}

/// A saved source selection under `base`'s cache. The store keeps each entry
/// in a subfolder named by the first two digits of its key.
fn saved_selection(base: &Path) -> PathBuf {
    let paths = |dir: &Path| -> Vec<PathBuf> {
        fs::read_dir(dir)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .collect()
    };
    paths(&base.join("cache/source-roots-v2/strict-source-closures"))
        .into_iter()
        .filter(|path| path.is_dir())
        .flat_map(|shard| paths(&shard))
        .find(|path| path.extension().is_some_and(|extension| extension == "bin"))
        .expect("the first run saves its selection")
}

#[test]
fn source_selection_follows_sibling_imports_redeclares_and_root_order() {
    let temp = tempfile::tempdir().unwrap();
    let base = temp.path();
    let primary = base.join("primary/DemoLibrary");
    let alternate = base.join("alternate/DemoLibrary");
    write_root(&primary, 2);
    write_root(&alternate, 9);
    let local = base.join("local");
    fs::create_dir(&local).unwrap();
    fs::write(
        local.join("Helper.mo"),
        "model Helper import Default = DemoLibrary.First; replaceable model Choice = Default constrainedby DemoLibrary.Contract; Choice item; output Real y = item.value; end Helper;",
    )
    .unwrap();
    let entry = local.join("Probe.mo");
    fs::write(&entry, "model Probe extends Helper; end Probe;").unwrap();

    let roots = [primary.as_path(), alternate.as_path()];
    check_result(base, simulate(base, &roots), "0,2,2", false);
    check_result(base, simulate(base, &roots), "0,2,2", true);
    let closure = saved_selection(base);
    let serialized = fs::read(&closure).unwrap();
    let contains = |name: &[u8]| serialized.windows(name.len()).any(|window| window == name);
    assert!(contains(b"First.mo") && !contains(b"Second.mo"));
    fs::write(closure, "incomplete entry").unwrap();
    check_result(base, simulate(base, &roots), "0,2,2", false);
    check_result(base, simulate(base, &roots), "0,2,2", true);

    let reversed = [alternate.as_path(), primary.as_path()];
    check_result(base, simulate(base, &reversed), "0,9,9", false);
    check_result(base, simulate(base, &reversed), "0,9,9", true);

    fs::write(
        &entry,
        "model Probe extends Helper(redeclare model Choice = DemoLibrary.Second); end Probe;",
    )
    .unwrap();
    check_result(base, simulate(base, &roots), "0,5,5", false);
    check_result(base, simulate(base, &roots), "0,5,5", true);

    fs::write(
        primary.join("Unrelated.mo"),
        "within DemoLibrary; model Broken",
    )
    .unwrap();
    let failed = simulate(base, &roots);
    assert!(!failed.status.success());
    assert!(String::from_utf8_lossy(&failed.stderr).contains("Unrelated.mo"));
}
