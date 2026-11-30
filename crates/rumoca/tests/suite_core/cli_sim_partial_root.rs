//! A partial class cannot be the simulation model (MLS §4.6): `rumoca sim`
//! refuses it with `EL008` instead of simulating it, even when the class is
//! otherwise complete. Compiling it still succeeds, so tools that classify
//! partial classes keep working.

use std::process::Command;

use tempfile::tempdir;

const SOURCE: &str = "partial model PartialDecay
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
end PartialDecay;
";

fn run(args: &[&str]) -> std::process::Output {
    let dir = tempdir().unwrap();
    let file = dir.path().join("PartialDecay.mo");
    std::fs::write(&file, SOURCE).unwrap();
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg(args[0])
        .arg(&file)
        .args(&args[1..])
        .current_dir(dir.path())
        .output()
        .unwrap_or_else(|err| panic!("run rumoca: {err}"))
}

#[test]
fn a_partial_root_is_refused_as_the_simulation_model() {
    let output = run(&["sim", "--model", "PartialDecay", "--t-end", "1"]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success(),
        "a partial root must not simulate: {output:?}"
    );
    assert!(
        stderr.contains("[EL008]") && stderr.contains("partial"),
        "the refusal names EL008 and says why: {stderr}"
    );
}

#[test]
fn a_partial_root_still_compiles_to_a_dae() {
    let output = run(&["compile", "--model", "PartialDecay", "--emit", "dae-json"]);
    assert!(output.status.success(), "{output:?}");
}
