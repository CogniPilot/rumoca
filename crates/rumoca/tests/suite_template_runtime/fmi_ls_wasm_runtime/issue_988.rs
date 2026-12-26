use std::fs;
use std::path::Path;
use std::process::Command;

use super::{checked_output, instantiation_token, value_reference_map};

fn write_component(work: &Path, source: &str) {
    let compiled = rumoca::Compiler::new()
        .model("Issue09")
        .compile_str(source, "Issue09.mo")
        .expect("compile the discrete array fixture");
    rumoca::prepare_packaged_target(&compiled, "Issue09", "fmi-ls-wasm-kernel")
        .expect("admit the checked component")
        .write_build_inputs(work)
        .expect("write the FMI-LS-Wasm component sources");
}

fn issue_988_source(width: usize, equation: &str) -> String {
    format!(
        "model Issue09
  parameter Integer id[{width}] = fill(7, {width});
  output Integer k[{width}];
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
  {equation}
end Issue09;"
    )
}

#[test]
fn fmi_ls_wasm_issue_988_executes_loop_and_whole_array_equations() {
    let work = tempfile::tempdir().expect("component work directory");
    for (name, equation) in [
        ("indexed", "for i in 1:2 loop k[i] = id[i]; end for;"),
        ("whole", "k = id;"),
    ] {
        let root = work.path().join(name);
        let source = issue_988_source(2, equation).replace("fill(7, 2)", "{7, 9}");
        write_component(&root, &source);
        let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
        let output = xml
            .lines()
            .find(|line| line.contains("<Int64 name=\"k\""))
            .unwrap();
        assert!(output.contains("initial=\"calculated\""), "{output}");
        run_driver(&root);
    }
}

fn run_driver(root: &Path) {
    let csrc = root.join("csrc");
    let mut units = fs::read_dir(&csrc)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "c"))
        .collect::<Vec<_>>();
    units.sort();
    let refs = value_reference_map(root);
    let driver = include_str!("issue_988_driver.c")
        .replace("@TOKEN@", &instantiation_token(root))
        .replace("@ID@", &refs["id"].to_string())
        .replace("@K@", &refs["k"].to_string())
        .replace("@X@", &refs["x"].to_string());
    let driver_path = root.join("driver.c");
    let binary = root.join("driver");
    fs::write(&driver_path, driver).unwrap();
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror", "-Wvla", "-I"])
            .arg(&csrc)
            .args(units)
            .arg(driver_path)
            .args(["-lm", "-o"])
            .arg(&binary),
        "compile the generated C kernel for the structured discrete equation",
    );
    checked_output(&mut Command::new(binary), "run the generated FMI component");
}

#[test]
fn fmi_ls_wasm_issue_988_keeps_one_copy_loop_for_a_wider_array() {
    let work = tempfile::tempdir().expect("component work directory");
    for width in [2, 257] {
        let root = work.path().join(width.to_string());
        let equation = format!("for i in 1:{width} loop k[i] = id[i]; end for;");
        let source = issue_988_source(width, &equation).replace(
            "equation",
            "  output Integer scalar;\nequation\n  scalar = id[1];",
        );
        write_component(&root, &source);
        let model = fs::read_to_string(root.join("csrc/model.c")).unwrap();
        let (_, helper) = model
            .split_once("static void rmc_copy_structured_parameters")
            .unwrap();
        let (helper, _) = helper.split_once("\n}").unwrap();
        assert_eq!(helper.matches("for (size_t lane").count(), 1);
        assert!(helper.contains(&format!("lane < {width}")));
        assert!(model.contains(&format!("if (seed_before) seed_before[{width}]")));
    }
}

#[test]
fn fmi_ls_wasm_issue_988_checks_the_source_storage_role() {
    let source = issue_988_source(2, "k = id;").replace(
        "parameter Integer id[2] = fill(7, 2)",
        "input Integer id[2](start={7, 9})",
    );
    let compiled = rumoca::Compiler::new()
        .model("Issue09")
        .compile_str(&source, "Issue09.mo")
        .expect("compile the structured input-copy control");
    let error = rumoca::prepare_packaged_target(&compiled, "Issue09", "fmi-ls-wasm-kernel")
        .err()
        .expect("the fixed-source copy view requires a parameter");
    assert!(format!("{error:#}").contains("requires a contiguous parameter copy"));
}

#[test]
fn fmi_ls_wasm_issue_988_retains_scalar_and_real_array_paths() {
    let work = tempfile::tempdir().expect("component work directory");
    let scalar = issue_988_source(2, "k = id;")
        .replace("[2]", "")
        .replace("fill(7, 2)", "7");
    let real = issue_988_source(2, "k = id;").replace("Integer", "Real");
    for (name, source) in [("scalar", scalar), ("real", real)] {
        let root = work.path().join(name);
        write_component(&root, &source);
        let model = fs::read_to_string(root.join("csrc/model.c")).unwrap();
        assert!(!model.contains("rmc_copy_structured_parameters"));
    }
}
