//! rumoca's embedded numerics packages (`Rumoca.*`) are on a user model's
//! path only when asked for (SPEC_0055 NUM-030). A model that names them
//! without asking gets the unresolved reference with a note naming both ways
//! in: `--numerics`, or rumoca's `modelica/` directory as a source root.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = "model UsesClip
  Real y = Rumoca.MathUtilities.clip(3, 0, 2);
end UsesClip;
";

fn modelica_root() -> String {
    std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica")
        .to_string_lossy()
        .into_owned()
}

fn final_y(compiled: &rumoca::CompilationResult) -> f64 {
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("UsesClip runs: {error}"));
    let index = result
        .names
        .iter()
        .position(|name| name == "y")
        .expect("y is recorded");
    *result.data[index].last().expect("y has samples")
}

#[test]
fn a_model_naming_the_numerics_without_asking_gets_a_named_error() {
    let error = Compiler::new()
        .model("UsesClip")
        .compile_str(SOURCE, "UsesClip.mo")
        .expect_err("Rumoca.* is not on the path unless asked for");
    let message = format!("{error:#}");
    assert!(
        message.contains("unresolved")
            && message.contains("--numerics")
            && message.contains("modelica/")
            && message.contains("source root"),
        "the unresolved reference names both ways in: {message}"
    );
}

#[test]
fn asked_for_with_numerics_the_model_compiles_and_runs() {
    let compiled = Compiler::new()
        .model("UsesClip")
        .numerics(true)
        .compile_str(SOURCE, "UsesClip.mo")
        .unwrap_or_else(|error| panic!("UsesClip compiles with numerics: {error:#}"));
    assert!(
        (final_y(&compiled) - 2.0).abs() < 1e-12,
        "clip(3, 0, 2) = 2"
    );
}

#[test]
fn a_source_root_with_rumoca_puts_the_numerics_on_the_path() {
    let compiled = Compiler::new()
        .model("UsesClip")
        .source_root(&modelica_root())
        .compile_str(SOURCE, "UsesClip.mo")
        .unwrap_or_else(|error| panic!("UsesClip compiles from the modelica/ root: {error:#}"));
    assert!(
        (final_y(&compiled) - 2.0).abs() < 1e-12,
        "clip(3, 0, 2) = 2"
    );
}
