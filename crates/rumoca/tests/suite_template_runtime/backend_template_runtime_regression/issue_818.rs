use std::fs;
use std::process::Command;

use super::{rendered_model_target, run_checked, run_python};
use rumoca::Compiler;

// Both ODE targets in v0.11.0 refused the retained affine residual (issue #818).
const AFFINE_DRIVE: &str = r#"
model AffineDrive
  parameter Real inertia = 0.5;
  input Real torque;
  Real speed(start=0, fixed=true);
  Real drive;
  Real reaction;
equation
  inertia*der(speed) = drive;
  drive + reaction = torque;
  2*drive - reaction = -speed;
end AffineDrive;
"#;

fn compile_affine_drive() -> rumoca::CompilationResult {
    Compiler::new()
        .model("AffineDrive")
        .compile_str(AFFINE_DRIVE, "AffineDrive.mo")
        .expect("the coupled affine equations compile")
}

#[test]
fn c_ode_issue_818_executes_affine_residual_refresh() {
    let (directory, _) = rendered_model_target(&compile_affine_drive(), "AffineDrive", "c-ode");
    let path = directory.path();
    let driver = path.join("driver.c");
    fs::write(&driver, include_str!("issue_818_affine_drive.c")).unwrap();
    let executable = path.join("affine-drive-test");
    run_checked(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(path.join("AffineDrive_ode.c"))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&executable),
        "compile the affine residual C target",
    );
    run_checked(
        &mut Command::new(executable),
        "run the affine residual C target",
    );
}

#[test]
fn casadi_ode_issue_818_executes_affine_residual_refresh() {
    let (directory, _) =
        rendered_model_target(&compile_affine_drive(), "AffineDrive", "casadi-ode");
    run_python(
        &directory.path().join("AffineDrive_casadi_ode.py"),
        include_str!("issue_818_affine_drive.py"),
    );
}
