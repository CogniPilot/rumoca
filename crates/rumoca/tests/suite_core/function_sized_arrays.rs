//! An array size computed by a user function at translation (MLS 3.7 §10.1,
//! §12.4), as `ns = realFFTsamplePoints(f_max, f_resolution, f_max_factor=5)`
//! sizes the buffers of `Modelica.Math.FastFourierTransform.Examples`:
//!
//! - The function is named relative to an enclosing package (MLS 3.7 §5.3),
//!   so it is found by the declaration its reference resolved to, not by the
//!   spelling of the call.
//! - The function body begins with an `assert` on its inputs. An assertion
//!   that holds lets the evaluation continue; one that fails declines it.

use rumoca::Compiler;

const SOURCE: &str = r#"
package Sized
  package Functions
    function samples "As realFFTsamplePoints: a Real ratio rounded up and doubled"
      input Real f_max;
      input Real f_resolution;
      input Integer factor(min = 1) = 5;
      output Integer ns;
    algorithm
      assert(f_resolution > 0, "f_resolution > 0 required");
      ns := 2*integer(ceil(f_max*factor/f_resolution));
    end samples;
  end Functions;
  package Examples
    model RelativeName
      final parameter Integer ns = Functions.samples(4, 0.2, factor = 1);
      Real x[ns];
    equation
      x = fill(1.0, ns);
    end RelativeName;
    model FailedAssertion
      final parameter Integer ns = Functions.samples(4, -0.2, factor = 1);
      Real x[ns];
    equation
      x = fill(1.0, ns);
    end FailedAssertion;
  end Examples;
end Sized;
"#;

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "Sized.mo")
        .map_err(|error| format!("{error:?}"))
}

#[test]
fn a_size_from_a_function_named_relative_to_its_package_evaluates() {
    let compiled = compile("Sized.Examples.RelativeName").expect("RelativeName compiles");
    let dims = compiled.dae.inspect(|view| {
        view.variables()
            .find(|(_, variable)| variable.name().as_str() == "x")
            .map(|(_, variable)| variable.scalar_count())
    });
    assert_eq!(dims, Some(40));
}

#[test]
fn a_size_whose_function_assertion_fails_is_not_evaluated() {
    let error = compile("Sized.Examples.FailedAssertion")
        .expect_err("a failed assertion leaves the size unevaluated");
    assert!(error.contains("ET004"), "unexpected error: {error}");
}
