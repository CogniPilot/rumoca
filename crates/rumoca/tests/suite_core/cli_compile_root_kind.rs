//! Which classes can be the compiled model, on every path: a model, block,
//! class or record compiles; a package, function, connector, type or operator
//! is refused (`ER100`) with its kind named and its declaration located, and a
//! missing class is refused by name. No path guesses "resolve/parse failed".

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::tempdir;

const SOURCE: &str = "package PD
  function F
    input Real u;
    output Real y;
  algorithm
    y := u;
  end F;
  package Inner
    constant Real k = 1;
  end Inner;
  connector C
    Real e;
    flow Real f;
  end C;
  record D
    Real x = 1;
    Real y = 2;
  end D;
  model M
    Real x = F(1);
  end M;
end PD;
";

fn run(dir: &Path, args: &[&str]) -> Output {
    let file = dir.join("PD.mo");
    fs::write(&file, SOURCE).expect("write source");
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg(args[0])
        .arg(&file)
        .args(&args[1..])
        .current_dir(dir)
        .output()
        .expect("run rumoca")
}

/// Each way to compile or simulate `model`, and what it printed on stderr.
fn refusals(model: &str) -> Vec<(&'static str, String)> {
    let dir = tempdir().expect("tempdir");
    [
        ("compile", vec!["compile", "--model", model]),
        (
            "compile flat-json",
            vec!["compile", "--model", model, "--emit", "flat-json"],
        ),
        ("sim", vec!["sim", "--model", model, "--t-end", "1"]),
    ]
    .into_iter()
    .map(|(path, args)| {
        let output = run(dir.path(), &args);
        assert!(!output.status.success(), "{path}: {model} must be refused");
        (path, String::from_utf8_lossy(&output.stderr).into_owned())
    })
    .collect()
}

/// What every refusal shares: the typed code, and none of the old guess or an
/// internal-compiler note.
fn assert_plain_refusal(path: &str, stderr: &str) {
    assert!(!stderr.contains("resolve/parse failed"), "{path}: {stderr}");
    assert!(!stderr.contains("internal compiler"), "{path}: {stderr}");
    assert!(stderr.contains("ER100"), "{path}: {stderr}");
}

fn assert_refused(model: &str, kind: &str, location: &str) {
    for (path, stderr) in refusals(model) {
        assert_plain_refusal(path, &stderr);
        assert!(
            stderr.contains(&format!("{model} is a {kind}")),
            "{path}: {stderr}"
        );
        assert!(stderr.contains(location), "{path}: {stderr}");
    }
}

/// `function F`: its name is at line 2, column 12.
#[test]
fn a_function_root_is_refused_by_kind_at_its_declaration() {
    assert_refused("PD.F", "function", "PD.mo:2:12");
}

/// `package Inner`: its name is at line 8, column 11.
#[test]
fn a_package_root_is_refused_by_kind_at_its_declaration() {
    assert_refused("PD.Inner", "package", "PD.mo:8:11");
}

/// `connector C`: its name is at line 11, column 13. A lone connector's flow
/// variables have no connection equations, so it is no model.
#[test]
fn a_connector_root_is_refused_by_kind_at_its_declaration() {
    assert_refused("PD.C", "connector", "PD.mo:11:13");
}

/// A class missing from a package that exists is refused at the package:
/// `package PD`, whose name is at line 1, column 9.
#[test]
fn a_root_missing_from_its_package_is_refused_at_the_package() {
    for (path, stderr) in refusals("PD.Nope") {
        assert_plain_refusal(path, &stderr);
        assert!(stderr.contains("PD has no class Nope"), "{path}: {stderr}");
        assert!(stderr.contains("PD.mo:1:9"), "{path}: {stderr}");
    }
}

/// A name with nothing in the source to point at (no such top-level class, or
/// no such enclosing package) is refused by name alone.
#[test]
fn a_root_with_nothing_to_point_at_is_refused_by_name() {
    for model in ["Nope", "Zz.Nope"] {
        for (path, stderr) in refusals(model) {
            assert_plain_refusal(path, &stderr);
            assert!(
                stderr.contains(&format!("{model} is not defined")),
                "{path}: {stderr}"
            );
        }
    }
}

/// MLS 3.7 lets a record be instantiated, and `sim` and flat output already
/// compiled one: every DAE emit compiles it too.
#[test]
fn a_record_root_compiles_on_every_dae_emit() {
    let dir = tempdir().expect("tempdir");
    for emit in ["dae-json", "dae-mo"] {
        let output = run(dir.path(), &["compile", "--model", "PD.D", "--emit", emit]);
        assert!(
            output.status.success(),
            "{emit}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}
