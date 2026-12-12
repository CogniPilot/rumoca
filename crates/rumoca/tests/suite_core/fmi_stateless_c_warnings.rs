//! The generated C of a component without continuous states compiles
//! warning-free under `-Wall -Wextra -Werror`. The total-tangent functions of
//! such a component have no states and may have no seed, so a loop over either
//! would never run, and GCC's `-Wtype-limits` refuses `k < 0` on an unsigned
//! counter. Importers build packaged sources with warnings as errors, so a
//! warning there is a build failure.

use std::path::{Path, PathBuf};
use std::process::Command;

const SOURCE: &str = r#"
model NoState
  Real x;
equation
  x = 2 * time;
end NoState;

model NoStateWithParameter
  parameter Real k = 3;
  Real x;
  Real y;
equation
  x = k * time;
  y = x + 1;
end NoStateWithParameter;
"#;

/// The FMI headers of `target`: the FMI 3 headers the fmi-ls-wasm target
/// carries, and the FMI 2 headers vendored as a test fixture.
fn headers(target: &str) -> PathBuf {
    let manifest = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    match target {
        "fmi2" => manifest.join("tests/fixtures/fmi2-headers"),
        _ => manifest.join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"),
    }
}

/// Write the rendered sources of `model` for `target` under `work`; returns
/// the sources directory and its translation units.
fn render(work: &Path, model: &str, target: &str) -> (PathBuf, Vec<PathBuf>) {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(SOURCE, "NoState.mo")
        .unwrap_or_else(|error| panic!("compile {model}: {error:#}"));
    let files = rumoca::render_target_files(&compiled, model, target, None)
        .unwrap_or_else(|error| panic!("render {model} {target}: {error:#}"));
    let sources = work.join(format!("{model}-{target}")).join("sources");
    std::fs::create_dir_all(&sources).expect("create the sources directory");
    let mut units = Vec::new();
    for file in files
        .iter()
        .filter(|file| file.path.starts_with("sources/"))
    {
        let path = sources
            .parent()
            .expect("the sources directory has a parent")
            .join(&file.path);
        std::fs::write(&path, &file.content).expect("write a rendered source");
        if file.path.ends_with(".c") {
            units.push(path);
        }
    }
    (sources, units)
}

#[test]
fn generated_c_without_states_compiles_without_warnings() {
    let work = tempfile::tempdir().expect("a work directory");
    let object = work.path().join("unit.o");
    for model in ["NoState", "NoStateWithParameter"] {
        for target in ["fmi2", "fmi3"] {
            let (sources, units) = render(work.path(), model, target);
            assert!(!units.is_empty(), "{model} {target} renders C sources");
            for unit in &units {
                let output = Command::new("cc")
                    .args(["-std=c11", "-O2", "-Wall", "-Wextra", "-Werror", "-c"])
                    .arg(format!("-I{}", sources.display()))
                    .arg(format!("-I{}", headers(target).display()))
                    .arg(unit)
                    .arg("-o")
                    .arg(&object)
                    .output()
                    .expect("start the C compiler");
                assert!(
                    output.status.success(),
                    "{model} {target} {} did not compile warning-free:\n{}",
                    unit.display(),
                    String::from_utf8_lossy(&output.stderr)
                );
            }
        }
    }
}
