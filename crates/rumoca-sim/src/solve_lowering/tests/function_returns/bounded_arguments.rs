//! A call can bound a compact range without bounding both sides of its argument.

use super::compile_model;
use crate::{SimOptions, eval_dae_at};
use rumoca_compile::compile::CompilationResult;

fn compile(ascending: &str, descending: &str) -> Result<CompilationResult, String> {
    let source = format!(
        r#"
function count
  input Integer last;
  input Integer stop;
  output Real total;
algorithm
  total := 0;
  for i in 1:last loop
    total := total + i;
  end for;
  for i in -1:-1:stop loop
    total := total + 10*i;
  end for;
end count;
function offset
  input Integer n;
  output Integer y;
algorithm
  y := n+1;
end offset;
function bounded
  input Integer n;
  output Real total;
algorithm
  total := count({ascending}, {descending});
end bounded;
model BoundedArgument
  Real x(start=0, fixed=true);
  Real n(start=0, fixed=true);
equation
  der(x) = bounded(integer(n));
  der(n) = 1;
end BoundedArgument;
"#
    );
    compile_model("BoundedArgument", &source, "bound-argument.mo")
}

#[test]
fn bounded_arguments_preserve_the_open_endpoint_and_empty_ranges() {
    check_bounded_call("min(n, 5)", "max(n, -3)");
}

#[test]
fn bounded_arguments_keep_the_guard_of_the_selected_operand() {
    check_bounded_call("if n < 5 then n else 5", "if -3 >= n then -3 else n");
    check_bounded_call(
        "(if offset(n) <= 5 then offset(n) else 6) - 1",
        "if n > -3 then n else -3",
    );
}

fn check_bounded_call(up: &str, down: &str) {
    let compiled = compile(up, down)
        .unwrap_or_else(|error| panic!("expected finite ranges for {up}, {down}: {error}"));
    let wire = serde_json::to_string(&compiled.dae).unwrap();
    let dae = serde_json::from_str(&wire).unwrap();
    for (n, expected) in [(-50., -60.), (-2., -30.), (0., 0.), (3., 6.), (50., 15.)] {
        let report = eval_dae_at(&dae, &SimOptions::default(), &[("n".into(), n)], 0.)
            .expect("bound call lowers through Solve IR")
            .report;
        assert!(report.error.is_none(), "{n}: {:?}", report.error);
        let dx = report
            .derivatives
            .iter()
            .find(|s| s.name == "der(x)")
            .unwrap();
        assert_eq!(dx.value, expected, "{n}");
    }
}

#[test]
fn bounded_arguments_require_the_correct_endpoint_for_each_direction() {
    for (up, down) in [
        ("max(n, 5)", "-3"),
        ("5", "min(n, -3)"),
        ("if n >= 5 then n else 5", "-3"),
        ("if n <= 5 then -n else 5", "-3"),
    ] {
        let Err(error) = compile(up, down) else {
            panic!("accepted unbounded range in count({up}, {down})");
        };
        assert!(error.contains("function loop domain"), "{error}");
    }
}
