//! A direct `rumoca sim` that fails with a spanned diagnostic shows where:
//! the file, line and column the error is labelled at, as every other source
//! diagnostic of the CLI does. Before, the simulation path printed only
//! `[CODE] message`, so a refusal issued with its source span reached the
//! user without it.

use std::process::Command;

use tempfile::tempdir;

/// Solve lowering refuses an external C function it cannot execute (`EL001`),
/// at the function's source.
const SOURCE: &str = "model ExternalCallFixture
  Real x(start = 1, fixed = true);
  Real y;
  function f
    input Real u;
    output Real v;
  external \"C\" v = cos(u);
  end f;
equation
  der(x) = -x;
  y = f(x);
end ExternalCallFixture;
";

fn strip_ansi(text: &str) -> String {
    let mut plain = String::with_capacity(text.len());
    let mut in_escape = false;
    for c in text.chars() {
        match (in_escape, c) {
            (false, '\u{1b}') => in_escape = true,
            (false, c) => plain.push(c),
            (true, c) if c.is_ascii_alphabetic() => in_escape = false,
            (true, _) => {}
        }
    }
    plain
}

#[test]
fn a_spanned_simulation_failure_names_its_file_line_and_column() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("ExternalCallFixture.mo");
    std::fs::write(&file, SOURCE).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("sim")
        .arg(&file)
        .args(["--model", "ExternalCallFixture"])
        .current_dir(dir.path())
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    assert!(!output.status.success(), "the model is refused: {output:?}");
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("[EL001]"),
        "the lowering code survives: {stderr}"
    );
    // The call `f(x)` on line 11, column 7: the error's own location, not the
    // line-4 location of the warning the same run prints for `f`.
    assert!(
        stderr.contains("ExternalCallFixture.mo:11:7"),
        "the failure names its file, line and column: {stderr}"
    );
}
