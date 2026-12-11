//! A branch Solve IR issues directly in a derivative row, without a call,
//! reaches the scalar targets with its values on both sides of the branch.

use super::*;

/// `clip` is small enough that Solve lowering puts its branch in the row
/// itself. The relation is inside the function, so it generates no event.
const SOURCE: &str = r#"
function clip
  input Real u;
  output Real y;
algorithm
  y := u;
  if u > 1 then
    y := 1;
  end if;
end clip;
function clipTo
  input Real u;
  input Real limit;
  output Real y;
algorithm
  y := u;
  if u > limit then
    y := limit;
  end if;
end clipTo;
model Probe
  Real x(start = 2, fixed = true);
  Real z(start = 1.5, fixed = true);
equation
  der(x) = -clip(x);
  der(z) = -clipTo(2 * z, 3 * x);
end Probe;
"#;

/// The states x and z, with der(x) = -clip(x) and
/// der(z) = -clipTo(2 * z, 3 * x): both rows on each side of their branch
/// and at it. The second branch captures two values computed in the row.
const POINTS: [([f64; 2], [f64; 2]); 5] = [
    ([0.5, 0.25], [-0.5, -0.5]),
    ([1.0, 1.0], [-1.0, -2.0]),
    ([2.0, 3.0], [-1.0, -6.0]),
    ([-3.0, -1.0], [3.0, 9.0]),
    ([0.75, 4.0], [-0.75, -2.25]),
];

fn render(target: &str) -> (tempfile::TempDir, Vec<RenderedTargetFile>) {
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(SOURCE, "in_row_selected.mo")
        .expect("the model compiles");
    for ([x, z], derivatives) in POINTS {
        let overrides = [("x".to_owned(), x), ("z".to_owned(), z)];
        let native = rumoca_sim::eval_dae_at(&compiled.dae, &Default::default(), &overrides, 0.0)
            .expect("the native runtime prepares the model")
            .report;
        assert!(native.error.is_none(), "{:?}", native.error);
        let values = native
            .derivatives
            .iter()
            .map(|derivative| derivative.value)
            .collect::<Vec<_>>();
        assert_eq!(values, derivatives, "native, x = {x}, z = {z}");
    }
    let files = rumoca::render_target_files(&compiled, "Probe", target, None)
        .expect("the scalar target prints a branch issued in the row");
    let directory = tempfile::tempdir().expect("temporary generated source directory");
    for file in &files {
        fs::write(directory.path().join(&file.path), &file.content).unwrap();
    }
    (directory, files)
}

#[test]
fn c_ode_evaluates_a_branch_issued_in_the_row_on_both_sides() {
    let (directory, _) = render("c-ode");
    let checks = POINTS
        .iter()
        .map(|([x, z], [dx, dz])| {
            format!(
                "    y[0] = {x:?}; y[1] = {z:?};\n    if (Probe_derivative_rhs(0, y, NULL, out) != 0) return 2;\n    if (out[0] != {dx:?} || out[1] != {dz:?}) return 3;\n"
            )
        })
        .collect::<String>();
    let harness = directory.path().join("probe.c");
    fs::write(
        &harness,
        format!(
            "#include \"Probe_ode.h\"\nint main(void) {{\n    double y[RUMOCA_PROBE_Y_LEN] = {{0}};\n    double out[RUMOCA_PROBE_DERIVATIVE_LEN];\n{checks}    return 0;\n}}\n"
        ),
    )
    .unwrap();
    let executable = directory.path().join("in-row-selected");
    run_checked(
        Command::new("cc")
            .args(["-std=c99", "-Wall", "-Wextra", "-Wpedantic", "-Werror"])
            .arg(&harness)
            .arg(directory.path().join("Probe_ode.c"))
            .arg("-lm")
            .arg("-o")
            .arg(&executable),
        "compile the C branch",
    );
    run_checked(&mut Command::new(executable), "execute the C branch");
}

#[test]
fn rust_ode_evaluates_a_branch_issued_in_the_row_on_both_sides() {
    let (directory, files) = render("rust-ode");
    let module = files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .unwrap();
    fs::copy(
        directory.path().join(&module.path),
        directory.path().join("generated.rs"),
    )
    .unwrap();
    let harness = directory.path().join("main.rs");
    fs::write(
        &harness,
        format!(
            "mod generated; fn main() {{ for (y, derivatives) in {POINTS:?} {{ let mut out = [0.0; 2]; \
             generated::derivative_rhs(0.0, &y, &[], &mut out).unwrap(); assert_eq!(out, derivatives); }} }}"
        ),
    )
    .unwrap();
    let executable = directory.path().join("in-row-selected");
    run_checked(
        Command::new("rustc")
            .args(["--edition=2024", "-Dwarnings"])
            .arg(&harness)
            .arg("-o")
            .arg(&executable),
        "compile the Rust branch",
    );
    run_checked(&mut Command::new(executable), "execute the Rust branch");
}
