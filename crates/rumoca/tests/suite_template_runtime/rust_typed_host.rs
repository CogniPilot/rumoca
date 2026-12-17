use std::{fs, process::Command};

use rumoca::Compiler;

const MODEL: &str = r#"
function prefixSum
  input Real values[3];
  input Integer count;
  output Real total;
algorithm
  total := 0;
  for index in 1:3 loop
    if index > count then
      break;
    end if;
    total := total + values[index];
  end for;
end prefixSum;
model TypedHostProbe
  input Integer count;
  Real x(start=1, fixed=true);
  Real algebraic;
equation
  algebraic = prefixSum({x, 2*x, 4*x}, count);
  der(x) = algebraic;
end TypedHostProbe;
"#;

#[test]
fn rust_cpu_targets_keep_runtime_integer_pure_calls() {
    let model = Compiler::new()
        .model("TypedHostProbe")
        .compile_str(MODEL, "TypedHostProbe.mo")
        .unwrap();
    for (target, entry) in [
        ("rust-ode", "derivative_rhs"),
        ("rust-fixed-ode", "derivative_rhs_into"),
    ] {
        let files = rumoca::render_target_files(&model, "TypedHostProbe", target, None).unwrap();
        let source = files
            .iter()
            .find(|file| file.path.ends_with(".rs"))
            .expect("Rust artifact");
        assert!(source.content.contains("fn rumoca_typed_"));
        assert!(source.content.contains("let __call"));
        execute(&source.content, entry);
    }
}

fn execute(source: &str, entry: &str) {
    let work = tempfile::tempdir().unwrap();
    fs::write(work.path().join("model.rs"), source).unwrap();
    let driver = format!(
        r#"
mod model;
fn main() {{
    let mut out = [0.0; model::DERIVATIVE_LEN];
    let y = [1.0; model::Y_LEN];
    for (count, expected) in [(0.0, 0.0), (1.0, 1.0), (2.0, 3.0), (3.0, 7.0)] {{
        let p = [count; model::P_LEN];
        model::{entry}(0.0, &y, &p, &mut out).unwrap();
        assert_eq!(out, [expected]);
    }}
}}
"#
    );
    fs::write(work.path().join("main.rs"), driver).unwrap();
    let build = Command::new("rustc")
        .current_dir(work.path())
        .args(["--edition=2024", "main.rs", "-o", "run"])
        .output()
        .unwrap();
    assert!(
        build.status.success(),
        "{}",
        String::from_utf8_lossy(&build.stderr)
    );
    let run = Command::new(work.path().join("run")).output().unwrap();
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
}
