//! Inherited function bindings belong to the function that supplies them
//! (MLS §§7.2, 12.4.4). A protected grid stays out of the call signature.
use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SURVEYS: &str = r#"
partial function Survey
  input Real x;
  output Real z;
protected
  constant Real grid[2,2];
  constant Real scale = 1;
algorithm
  z := scale * grid[1,1] + x * grid[2,1];
end Survey;

function A
  extends Survey(grid=[1,3;4,5],scale=2);
end A;
function B
  extends Survey(grid=[7,9;8,1]);
end B;
"#;

fn compile(expression: &str) -> Result<rumoca::CompilationResult, String> {
    let code = format!("{SURVEYS}\nmodel Test\n  Real z = {expression};\nend Test;");
    Compiler::new()
        .model("Test")
        .compile_str(&code, "Test.mo")
        .map_err(|error| format!("{error:?}"))
}

#[test]
fn identical_algorithms_keep_distinct_protected_bindings() {
    let compiled = compile("A(time) + 10*B(time)").expect("both calls compile");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.,
            ..Default::default()
        },
    )
    .expect("simulate");
    let i = result.names.iter().position(|name| name == "z").unwrap();
    let z = *result.data[i].last().expect("final sample");
    assert!((z - 156.).abs() < 1e-8, "z = {z}");
}

#[test]
fn caller_cannot_override_the_protected_grid() {
    let Err(error) = compile("A(time,grid=[3,4;5,6])") else {
        panic!("grid was accepted as a public argument")
    };
    assert!(error.contains("EF016") && error.contains("grid"), "{error}");
}
