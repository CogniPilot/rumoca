//! An array size computed by a user function at translation (MLS 3.7 §10.1,
//! §12.4), as `ns = realFFTsamplePoints(f_max, f_resolution, f_max_factor=5)`
//! sizes the buffers of `Modelica.Math.FastFourierTransform.Examples`:
//!
//! - The function is named relative to an enclosing package (MLS 3.7 §5.3),
//!   so it is found by the declaration its reference resolved to, not by the
//!   spelling of the call.
//! - The function body begins with an `assert` on its inputs. An assertion
//!   that holds lets the evaluation continue; one that fails declines it.
//! - The size parameter is structural (MLS 3.7 §10.1, §18.3), so its binding
//!   is its translation-time value and the function gets no run-time call
//!   site. Its `while` loop, left by `break`, has no translation-time bound
//!   and could not be lowered for one. A parameter that is only evaluable
//!   keeps its call: a backend that freezes it owns that fold.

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
    function evenRound "As realFFTsamplePoints: search up to the next multiple of 4"
      input Real f_max;
      input Real f_resolution;
      output Integer ns;
    algorithm
      ns := 2*integer(ceil(f_max/f_resolution));
      while true loop
        if mod(ns, 4) == 0 then
          break;
        end if;
        ns := ns + 2;
      end while;
    end evenRound;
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
    model TunableArguments
      parameter Real f_max = 4.2;
      parameter Integer ns = Functions.evenRound(f_max, 0.2);
      final parameter Integer half = div(ns, 2);
      Real x[half];
    equation
      x = fill(f_max, half);
    end TunableArguments;
    model EvaluableOnly
      parameter Real f_max = 4 annotation(Evaluate = true);
      parameter Integer ns = Functions.samples(f_max, 0.2, factor = 1);
      Real y;
    equation
      y = ns*time;
    end EvaluableOnly;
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

#[test]
fn a_size_from_a_function_with_an_unbounded_loop_needs_no_run_time_call() {
    let compiled = compile("Sized.Examples.TunableArguments").expect("TunableArguments compiles");
    let (half_size, structural) = compiled.dae.inspect(|view| {
        let scalars = |name: &str| {
            view.variables()
                .find(|(_, variable)| variable.name().as_str() == name)
                .map(|(_, variable)| (variable.scalar_count(), variable.is_evaluable()))
        };
        (scalars("x"), scalars("ns"))
    });
    // 2*ceil(4.2/0.2) = 44 is a multiple of 4; half of it sizes x.
    assert_eq!(half_size.map(|(count, _)| count), Some(22));
    assert_eq!(structural.map(|(_, evaluable)| evaluable), Some(true));
}

#[test]
fn an_evaluable_parameter_without_a_structural_use_keeps_its_call() {
    let compiled = compile("Sized.Examples.EvaluableOnly").expect("EvaluableOnly compiles");
    let calls = compiled.dae.inspect(|view| {
        let (_, ns) = view
            .variables()
            .find(|(_, variable)| variable.name().as_str() == "ns")
            .expect("ns is declared");
        let binding = ns.binding().expect("ns keeps its binding");
        let mut calls = 0;
        rumoca_eval_dae::for_each_selected_value_expression(view, binding, |_, node| {
            if matches!(
                node.operation(),
                rumoca_ir_dae::ExpressionOperation::Call { .. }
            ) {
                calls += 1;
            }
        });
        calls
    });
    // ns sizes nothing, so DAE construction leaves its binding as written; a
    // backend that freezes it records the fold and bounds its size.
    assert_eq!(calls, 1);
}
