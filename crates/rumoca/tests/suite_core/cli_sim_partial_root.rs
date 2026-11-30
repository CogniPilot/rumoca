//! A partial class cannot be the simulation model (MLS §4.6): `rumoca sim`
//! refuses it with `EL008` at the class name instead of simulating it, even
//! when the class is otherwise complete. Compiling it still succeeds, so tools
//! that classify partial classes keep working.

use std::path::{Path, PathBuf};
use std::process::Command;

use tempfile::{TempDir, tempdir};

const SOURCE: &str = "partial model PartialDecay
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
end PartialDecay;
";

fn fixture() -> (TempDir, PathBuf) {
    let dir = tempdir().unwrap();
    let file = dir.path().join("PartialDecay.mo");
    std::fs::write(&file, SOURCE).unwrap();
    (dir, file)
}

fn run(file: &Path, args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg(args[0])
        .arg(file)
        .args(&args[1..])
        .current_dir(file.parent().unwrap())
        .output()
        .unwrap_or_else(|err| panic!("run rumoca: {err}"))
}

#[test]
fn a_partial_root_is_refused_as_the_simulation_model() {
    let (_dir, file) = fixture();
    let output = run(&file, &["sim", "--model", "PartialDecay", "--t-end", "1"]);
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

/// The refusal carries the class name as its source span: the bytes of
/// `PartialDecay` in `partial model PartialDecay`. (The plain `sim` CLI prints
/// a simulation error as `[CODE] message` without any location, for every
/// code, so the span is asserted on the lowering error itself.)
#[test]
fn the_refusal_points_at_the_class_name() {
    let compiled = rumoca::Compiler::new()
        .model("PartialDecay")
        .compile_str(SOURCE, "PartialDecay.mo")
        .unwrap_or_else(|error| panic!("a partial root compiles: {error:?}"));
    let error = rumoca_sim::lower_solve_problem(&compiled.dae)
        .expect_err("a partial root is refused by Solve lowering");
    assert_eq!(error.code(), "EL008", "{error}");
    let span = error
        .source_span()
        .unwrap_or_else(|| panic!("the refusal carries a source span: {error}"));
    let name = SOURCE.find("PartialDecay").unwrap();
    assert_eq!(
        (span.start.0, span.end.0),
        (name, name + "PartialDecay".len()),
        "the span covers the class name"
    );
}

#[test]
fn a_partial_root_still_compiles_to_a_dae() {
    let (_dir, file) = fixture();
    let output = run(
        &file,
        &["compile", "--model", "PartialDecay", "--emit", "dae-json"],
    );
    assert!(output.status.success(), "{output:?}");
}
