//! Symbolic backends preserve checked names as Python data, not source fragments.

use super::*;

#[test]
fn quoted_symbolic_names_are_valid_python_and_roundtrip() {
    let result = Compiler::new()
        .model("Quoted")
        .compile_str(
            r#"
model Quoted
  Real 'a\'b'(start=0,fixed=true);
  input Real 'in\\put';
  parameter Real 'p"q'=2;
equation
  der('a\'b')='in\\put'+'p"q';
end Quoted;
"#,
            "Quoted.mo",
        )
        .expect("quoted Modelica names compile");
    for target in ["jax-ode", "casadi-ode"] {
        let (directory, files) = rendered_model_target(&result, "Quoted", target);
        let module = files
            .iter()
            .find(|file| file.path.ends_with(".py"))
            .expect("symbolic Python module");
        // Parse the whole file before interpreting only its literal assignments.
        // No generated executable code or third-party Python module is imported.
        let output = Command::new("python")
            .args(["-c", DRIVER])
            .arg(directory.path().join(&module.path))
            .output()
            .expect("Python syntax and literal roundtrip check");
        assert!(
            output.status.success(),
            "{target}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

// These are the checked Solve names (including canonical escaped spelling),
// not the unquoted semantic leaves. Python must preserve the exact spelling.
const DRIVER: &str = r#"
import ast, pathlib, sys
assignments = {}
for node in ast.parse(pathlib.Path(sys.argv[1]).read_text()).body:
    if isinstance(node, ast.Assign) and isinstance(node.targets[0], ast.Name):
        name = node.targets[0].id
        if name in ("STATE_NAMES", "INPUT_NAMES", "PARAM_NAMES"):
            assignments[name] = ast.literal_eval(node.value)
assert assignments == {
    "STATE_NAMES": [r"'a\'b'"],
    "INPUT_NAMES": [r"'in\\put'"],
    "PARAM_NAMES": ["'p\"q'"],
}, assignments
"#;
