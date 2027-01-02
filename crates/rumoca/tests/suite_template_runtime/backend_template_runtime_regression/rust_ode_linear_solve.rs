use super::*;

#[test]
fn rust_ode_linear_solve_checks_the_complete_result_before_publication() {
    let source = "model Coupled
        parameter Real a=0.0;
        Real x(start=0,fixed=true);
        Real y(start=0,fixed=true);
    equation
        der(x)+a*der(y)=1;
        a*der(x)+der(y)=2;
    end Coupled;";
    let compiled = Compiler::new()
        .model("Coupled")
        .compile_str(source, "Coupled.mo")
        .unwrap();
    let (directory, files) = rendered_model_target(&compiled, "Coupled", "rust-ode");
    let module = source_unit(&files, "Coupled_ode.rs");
    let dir = directory.path();
    fs::write(dir.join("generated.rs"), module).unwrap();
    fs::write(dir.join("main.rs"), HOST).unwrap();
    run_checked(
        Command::new("rustc")
            .args([
                "--edition=2024",
                "-Dwarnings",
                "-O",
                "main.rs",
                "-o",
                "driver",
            ])
            .current_dir(dir),
        "compile emitted Rust linear system",
    );
    run_checked(&mut Command::new(dir.join("driver")), "solve linear system");
}

const HOST: &str = r#"mod generated;
use generated::{derivative_rhs, SolveError};
fn main() {
    let mut out = [11.,22.];
    for a in [1., -1., f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
        let error = if a.is_finite() { SolveError::SingularLinearSystem } else { SolveError::NonFinite };
        assert_eq!(derivative_rhs(0., &[0.,0.], &[a], &mut out), Err(error));
        assert_eq!(out, [11.,22.]);
    }
    for a in [0.999999, 0.] {
        derivative_rhs(0., &[0.,0.], &[a], &mut out).unwrap();
        let expected = [(1.-2.*a)/(1.-a*a), (2.-a)/(1.-a*a)];
        for (value,want) in out.iter().zip(expected) {
            assert!((value-want).abs() <= 1e-9*want.abs());
        }
    }
}"#;
