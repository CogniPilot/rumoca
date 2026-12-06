//! The numerics packages are part of the compiler: a model that names one
//! compiles with no library on the path when it asks for them (`--numerics`,
//! SPEC_0055 NUM-030, NUM-032), and without asking it is told how.

use std::path::Path;
use std::process::Command;

use tempfile::tempdir;

const MODEL: &str = "model UsesClip
  Real x(start = 1, fixed = true);
  Real y = Rumoca.MathUtilities.clip(3, 0, 2);
equation
  der(x) = -x;
end UsesClip;
";

/// Run `rumoca sim` on `UsesClip` from `source` with nothing on `MODELICAPATH`
/// and an empty cache, adding `extra` arguments; returns the output and the
/// result CSV's path.
fn sim(
    source: &str,
    source_root: Option<&Path>,
    extra: &[&str],
) -> (std::process::Output, tempfile::TempDir) {
    let dir = tempdir().unwrap();
    let file = dir.path().join("UsesClip.mo");
    std::fs::write(&file, source).unwrap();
    let csv = dir.path().join("result.csv");
    let mut command = Command::new(env!("CARGO_BIN_EXE_rumoca"));
    command
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(&file)
        .args(["--model", "UsesClip", "--t-end", "1", "--output"])
        .arg(&csv)
        .arg("--cache-dir")
        .arg(dir.path().join("cache"));
    if let Some(root) = source_root {
        command.arg("--source-root").arg(root);
    }
    command.args(extra);
    let output = command
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    (output, dir)
}

/// Simulate `UsesClip` from `source`, asking for the numerics, and return the
/// last sample of `y`.
fn simulated_y(source: &str, source_root: Option<&Path>) -> f64 {
    let (output, dir) = sim(source, source_root, &["--numerics"]);
    assert!(output.status.success(), "{output:?}");
    let csv = dir.path().join("result.csv");
    let table = std::fs::read_to_string(&csv).unwrap();
    let mut rows = table.lines();
    let header = rows.next().expect("the CSV has a header");
    let column = header
        .split(',')
        .position(|name| name.trim_matches('"') == "y")
        .unwrap_or_else(|| panic!("y is a column: {header}"));
    let last = rows.next_back().expect("the CSV has samples");
    last.split(',').nth(column).unwrap().parse().unwrap()
}

#[test]
fn a_model_uses_an_embedded_package_with_no_library_path() {
    assert_eq!(simulated_y(MODEL, None), 2.0);
}

#[test]
fn without_asking_the_cli_says_how_to_add_the_numerics() {
    let (output, _dir) = sim(MODEL, None, &[]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success()
            && stderr.contains("ER002")
            && stderr.contains("--numerics")
            && stderr.contains("modelica/"),
        "the CLI refuses and names both ways in: {stderr}"
    );
}

#[test]
fn a_package_on_the_source_path_replaces_the_embedded_one() {
    let library = tempdir().unwrap();
    let package = library.path().join("Rumoca");
    std::fs::create_dir(&package).unwrap();
    std::fs::write(
        package.join("package.mo"),
        "package Rumoca
package MathUtilities
  function clip
    input Real value;
    input Real lower;
    input Real upper;
    output Real result = 42;
  algorithm
  end clip;
end MathUtilities;
end Rumoca;
",
    )
    .unwrap();
    assert_eq!(simulated_y(MODEL, Some(&package)), 42.0);
}

#[test]
fn a_package_in_the_model_file_replaces_the_embedded_one() {
    let own = format!(
        "package Rumoca
package MathUtilities
  function clip
    input Real value;
    input Real lower;
    input Real upper;
    output Real result = 7;
  algorithm
  end clip;
end MathUtilities;
end Rumoca;
{MODEL}"
    );
    assert_eq!(simulated_y(&own, None), 7.0);
}
