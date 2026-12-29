//! MLS §7.3. A nested alias inherits the surrounding function's redeclarations.

use super::*;
use rumoca_eval_dae::NumericEvaluator;
use rumoca_ir_dae::source_view::SourceEquationSides;

const SOURCE: &str = r#"
package Operations
  function defaultValue
    input Real x; output Real y;
  algorithm y:=x; end defaultValue;
  function replacement
    input Real x; output Real y;
  algorithm y:=3*x; end replacement;
  function innerOp
    replaceable function estimate = defaultValue;
    input Real x; output Real y;
  algorithm y:=estimate(x)+1; end innerOp;
  function outerOp
    replaceable function outerEstimate = defaultValue;
    function nested = innerOp(redeclare function estimate = outerEstimate);
    input Real x; output Real y;
  algorithm y:=nested(x)+2; end outerOp;
end Operations;
model Probe
  import O = Operations;
  function direct = O.innerOp(redeclare function estimate = O.replacement);
  function composed = O.outerOp(redeclare function outerEstimate = O.replacement);
  parameter Real x = 2;
  Real da;
  Real db;
  Real dc;
equation
  da = direct(x);
  db = composed(x);
  dc = O.outerOp(x);
end Probe;
"#;

fn evaluate_calls(source: &str) -> Vec<f64> {
    let mut session = Session::default();
    session.add_document("probe.mo", source).unwrap();
    let compiled = session.compile_model("Probe").unwrap();
    compiled.dae.inspect(|view| {
        let mut evaluator = NumericEvaluator::with_overrides(view, |variable, _| {
            (variable.name().as_str() == "x").then_some(2.0)
        });
        (0..view.continuous_equation_count())
            .map(|i| view.continuous_equation(i).unwrap())
            .map(|eq| {
                let SourceEquationSides::Equality { right, .. } =
                    view.source_equation_presentation(eq).unwrap().sides()
                else {
                    panic!("expected the equation assigning the call result")
                };
                evaluator.expression(right).unwrap()[0]
            })
            .collect()
    })
}

#[test]
fn redeclared_callee_in_nested_alias_is_local_to_its_enclosing_instance() {
    assert_eq!(evaluate_calls(SOURCE), [7.0, 9.0, 5.0]);
}

#[test]
fn inherited_helper_can_call_the_outer_slot_directly() {
    let source = SOURCE.replace(
        "function nested = innerOp(redeclare function estimate = outerEstimate);",
        "function nested
           input Real x; output Real y;
         algorithm y := outerEstimate(x) + 1; end nested;",
    );
    assert_eq!(evaluate_calls(&source), [7.0, 9.0, 5.0]);
}

#[test]
fn each_level_forwards_its_own_slot_even_when_the_names_repeat() {
    let source = SOURCE
        .replace(
            "function nested = innerOp(redeclare function estimate = outerEstimate);",
            "function nested = middleOp(redeclare function estimate = outerEstimate);",
        )
        .replace(
            "  function outerOp",
            "  function middleOp
                 replaceable function estimate = defaultValue;
                 function helper = innerOp(redeclare function estimate = estimate);
                 input Real x; output Real y;
               algorithm y := helper(x); end middleOp;
               function outerOp",
        );
    assert_eq!(evaluate_calls(&source), [7.0, 9.0, 5.0]);
}
