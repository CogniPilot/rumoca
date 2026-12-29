//! Numerical stage analysis uses the same checked tensor evaluator and AD.

use rumoca_eval_solve::{TypedValue, eval_pure_call, eval_pure_call_directional};
use rumoca_ir_dae as dae;
use rumoca_ir_solve::{SolveValueKind, SolveValueType};
use rumoca_phase_solve::{
    FormalDerivativePrograms, FormalResidualProgram, lower_formal_derivative_stages,
};
use rumoca_phase_structural::{FormalDerivativeView, construct_formal_derivatives};

fn compile(source: &str, model: &str) -> std::sync::Arc<dae::Dae> {
    rumoca::Compiler::new()
        .model(model)
        .compile_str(source, "stage_kernels.mo")
        .unwrap()
        .dae
}

fn value(kind: &SolveValueType, values: Vec<f64>) -> TypedValue {
    TypedValue::construct(
        kind.clone(),
        values
            .into_iter()
            .map(|v| SolveValueKind::Real64(v.to_bits()))
            .collect(),
    )
    .unwrap()
}

fn reals(value: &TypedValue) -> Vec<f64> {
    value
        .elements()
        .iter()
        .map(|v| match v {
            SolveValueKind::Real64(v) => f64::from_bits(*v),
            _ => panic!("expected real value"),
        })
        .collect()
}

fn variable(coordinate: dae::CoordinateView<'_>) -> Option<u32> {
    match coordinate {
        dae::CoordinateView::Algebraic(v) => Some(v.index()),
        dae::CoordinateView::Parameter(v) => Some(v.index()),
        dae::CoordinateView::Input(v) => Some(v.index()),
        dae::CoordinateView::Time => None,
        other => panic!("unexpected coordinate {other:?}"),
    }
}

fn source_coordinate<'a>(
    formal: FormalDerivativeView<'_, 'a, '_>,
    id: u32,
) -> (dae::VariableId<'a>, usize) {
    formal
        .source
        .variables()
        .find_map(|(source, _)| {
            (0..=3).find_map(|order| {
                (formal.coordinate(source, order).map(|v| v.index()) == Some(id))
                    .then_some((source, order))
            })
        })
        .unwrap()
}

fn stage_inputs<'source, 'formal>(
    formal: FormalDerivativeView<'_, 'source, 'formal>,
    equation: &FormalResidualProgram<'source, 'formal>,
    point: impl Fn(Option<(&str, usize)>, usize) -> (f64, f64),
) -> (Vec<TypedValue>, Vec<TypedValue>) {
    let mut args = Vec::new();
    let mut directions = Vec::new();
    for (&coordinate, kind) in equation.inputs().iter().zip(equation.site().inputs()) {
        let source = variable(coordinate).map(|id| source_coordinate(formal, id));
        let named =
            source.map(|(id, order)| (formal.source.variable(id).unwrap().name().as_str(), order));
        let (values, seeds): (Vec<_>, Vec<_>) = (0..kind.scalar_count() as usize)
            .map(|i| point(named, i))
            .unzip();
        let primal = value(kind, values);
        args.push(primal.clone());
        directions.extend([primal, value(kind, seeds)]);
    }
    (args, directions)
}

fn evaluate(
    programs: &FormalDerivativePrograms<'_, '_, '_>,
    point: impl Fn(Option<(&str, usize)>, usize) -> (f64, f64),
) -> (Vec<f64>, Vec<f64>, Vec<bool>) {
    let formal = programs.formal();
    let mut residuals = Vec::new();
    let mut tangents = Vec::new();
    let mut assertions = Vec::new();
    for equation in programs.stages().iter().flat_map(|stage| stage.equations()) {
        let (args, directions) = stage_inputs(formal, equation, &point);
        let values = eval_pure_call(programs.table(), equation.site().owner(), &args).unwrap();
        let derivatives =
            eval_pure_call_directional(programs.table(), equation.site().owner(), &directions)
                .unwrap();
        let count = equation.residual_outputs();
        for (i, result) in values.iter().take(count).enumerate() {
            assert_eq!(*result, derivatives[2 * i]);
            residuals.extend(reals(result));
            tangents.extend(reals(&derivatives[2 * i + 1]));
        }
        for (i, result) in values.iter().skip(count).enumerate() {
            assert_eq!(*result, derivatives[2 * count + i]);
            let [SolveValueKind::Boolean(predicate)] = result.elements() else {
                panic!("assertion output");
            };
            assertions.push(*predicate);
        }
    }
    (residuals, tangents, assertions)
}

#[test]
fn tensor_stage_residual_and_ad_include_parameters_inputs_and_time() {
    let source = compile(
        "model Matrix parameter Real p=2; input Real u; Real x[2,2](each fixed=true); equation der(x)=p*x+fill(u+time,2,2); end Matrix;",
        "Matrix",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let (residuals, directions, assertions) = evaluate(&kernels, |source, i| match source {
            Some(("x", 0)) => ((i + 1) as f64, 1.),
            Some(("x", 1)) => (10. + i as f64, 0.),
            Some(("p", 0)) => (2., 0.),
            Some(("u", 0)) => (3., 2.),
            None => (0.5, 3.),
            other => panic!("{other:?}"),
        });
        assert_eq!(residuals, [4.5, 3.5, 2.5, 1.5]);
        assert_eq!(directions, [-7.; 4]);
        assert!(assertions.is_empty());
        let equation = &kernels.stages()[1].equations()[0];
        assert_eq!(
            equation.site().outputs()[0].value_type().dimensions(),
            [2, 2]
        );
        let x = formal
            .source
            .variables()
            .find(|(_, v)| v.name().as_str() == "x")
            .unwrap()
            .0;
        assert_eq!(
            kernels
                .formal()
                .view
                .variable(formal.coordinate(x, 0).unwrap())
                .unwrap()
                .fixed_uniform(),
            Some(true)
        );
    });
}

#[test]
fn loop_stage_uses_a_compact_map_and_exact_binder_values() {
    let source = compile(
        "model Loop Real x[4]; equation for i in 1:4 loop der(x[i])=i*x[i]; end for; end Loop;",
        "Loop",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let (residuals, directions, _) = evaluate(&kernels, |source, i| match source {
            Some(("x", 0)) => ((i + 1) as f64, 1.),
            Some(("x", 1)) => (10., 0.),
            other => panic!("{other:?}"),
        });
        assert_eq!(residuals, [9., 6., 1., -6.]);
        assert_eq!(directions, [-1., -2., -3., -4.]);
        let equation = &kernels.stages()[1].equations()[0];
        let body = kernels
            .table()
            .owner(equation.site().owner())
            .unwrap()
            .body();
        assert!(
            body.operations()
                .iter()
                .any(|i| matches!(i.operation(), rumoca_ir_solve::SolveOperation::Map { .. }))
        );
    });
}

#[test]
fn call_assertions_survive_stage_evaluation_and_ad() {
    let source = compile(
        "function square input Real u; output Real y; algorithm assert(u>0, \"positive\"); y:=u*u; end square; model Function Real x; equation der(x)=square(x); end Function;",
        "Function",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        for x in [2., -2.] {
            let (residuals, directions, assertions) =
                evaluate(&kernels, |source, _| match source {
                    Some(("x", 0)) => (x, 1.),
                    Some(("x", 1)) => (5., 3.),
                    other => panic!("{other:?}"),
                });
            assert_eq!(residuals, [1.]);
            assert_eq!(directions, [3. - 2. * x]);
            assert_eq!(assertions, [x > 0.]);
        }
        let assertion = &kernels.stages()[1].equations()[0].assertions()[0];
        assert_eq!(
            assertion.message().literal(formal.view).as_deref(),
            Some("positive"),
            "the source assertion retains its authored message text"
        );
        assert_ne!(assertion.provenance().span(), rumoca_core::Span::DUMMY);
    });
}

#[test]
fn a_failed_assert_keeps_valid_later_accesses_and_reports_doomed_ones() {
    // After `assert(u > 0)` fails, `t[i]` is still read where `i` is in range
    // (value and direction intact), and where it is out of range the
    // assertion is reported instead of an index fault (MLS 3.7 §8.3.7).
    for access in ["t[i]", "readAt(i,t)", "forward(t,i)", "both(i,t,{0,0,0,0})"] {
        check_guarded_access(access, 0.);
    }
    // The fourth element need not be read. Its fallback still contributes to AD.
    check_guarded_access("orElse(i,t)", 7.);
}

fn check_guarded_access(access: &str, fallback: f64) {
    check_guarded_body(&format!("y := u*{access};"), fallback);
}

#[test]
fn a_guarded_loop_keeps_valid_terms_and_their_directions_after_a_failed_assertion() {
    check_guarded_body("y := 0; for j in 1:2 loop y := y + u*t[i]/2; end for;", 0.);
}

fn check_guarded_body(body: &str, fallback: f64) {
    let source = compile(
        &format!(
            r#"
function readAt
  input Integer k;
  input Real values[:];
  output Real y;
algorithm
  y := values[k];
end readAt;
function forward
  input Real t[:];
  input Integer i;
  output Real y;
algorithm
  y := readAt(i,t);
end forward;
function both
  input Integer k;
  input Real first[:], second[:];
  output Real y;
algorithm
  y := first[k] + second[k];
end both;
function orElse
  input Integer k;
  input Real t[:];
  output Real y;
algorithm
  y := if k <= size(t,1) then t[k] else 7.;
end orElse;
function pick
  input Real u;
  output Real y;
protected
  Real t[3];
  Integer i;
algorithm
  assert(u>0, "positive");
  t := {{10, 20, 30}};
  i := if u > -5 then 2 else 4;
  {body}
end pick;
model Function
  Real x;
equation
  der(x) = pick(x);
end Function;
"#
        ),
        "Function",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        // (x, residual 5 - pick(x), direction 3 - pick'(x), assertion holds)
        for (x, residual, direction, holds) in [
            (2., 5. - 40., 3. - 20., true),
            (-2., 5. + 40., 3. - 20., false),
            (-8., 5. + 8. * fallback, 3. - fallback, false),
        ] {
            let (residuals, directions, assertions) =
                evaluate(&kernels, |source, _| match source {
                    Some(("x", 0)) => (x, 1.),
                    Some(("x", 1)) => (5., 3.),
                    other => panic!("{other:?}"),
                });
            assert_eq!(residuals, [residual], "x = {x}");
            assert_eq!(directions, [direction], "x = {x}");
            assert_eq!(assertions, [holds], "x = {x}");
        }
    });
}

#[test]
fn rotation_stage_kernels_lower_every_coupled_equation() {
    let source = compile(
        include_str!("../fixtures/index_reduction/RateCancellation.mo"),
        "RateCancellation",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        assert_eq!(
            kernels
                .stages()
                .iter()
                .map(|s| s
                    .equations()
                    .iter()
                    .map(|e| e
                        .site()
                        .outputs()
                        .iter()
                        .take(e.residual_outputs())
                        .map(|o| o.value_type().scalar_count() as usize)
                        .sum::<usize>())
                    .sum::<usize>())
                .collect::<Vec<_>>(),
            [38, 44, 47]
        );
        assert!(
            kernels
                .stages()
                .iter()
                .flat_map(|s| s.equations())
                .all(|e| e.site().directional().is_some())
        );
    });
}

#[test]
fn loop_tensor_bodies_preserve_binder_prefix_and_row_major_axes() {
    let source = compile(
        "model Rows Real x[2,2]; equation for i in 1:2 loop der(x[i,:])=-x[i,:]+{i,2*i}; end for; end Rows;",
        "Rows",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let (residuals, directions, _) = evaluate(&kernels, |source, i| match source {
            Some(("x", 0)) => ((i + 1) as f64, 1.),
            Some(("x", 1)) => (10. + i as f64, 0.),
            other => panic!("{other:?}"),
        });
        assert_eq!(residuals, [10., 11., 13., 13.]);
        assert_eq!(directions, [1.; 4]);
    });
}

fn check_asserting_map(kernels: &FormalDerivativePrograms<'_, '_, '_>, broken: Option<usize>) {
    use rumoca_eval_solve::{
        TypedProgramEvalError, eval_pure_call_checked, eval_pure_call_directional_checked,
    };
    let equation = &kernels.stages()[1].equations()[0];
    let site = equation.site();
    let (inputs, directions) = stage_inputs(kernels.formal(), equation, |source, i| {
        let x = match source {
            Some(("x", 0)) if broken == Some(i) => -2.,
            Some(("x", 0)) => 2.,
            Some(("x", 1)) => 5.,
            other => panic!("unexpected map input {other:?}"),
        };
        (x, 1.)
    });
    let primal = eval_pure_call_checked(kernels.table(), site.owner(), &inputs);
    let ad = eval_pure_call_directional_checked(kernels.table(), site.owner(), &directions);
    if broken.is_some() {
        for result in [primal, ad] {
            let Err(TypedProgramEvalError::AssertionFailed { failure }) = result else {
                panic!("point {broken:?} did not stop the call: {result:?}");
            };
            assert_eq!(
                failure.source_span(),
                equation.assertions()[0].provenance().span()
            );
        }
    } else {
        let primal = primal.unwrap();
        let ad = ad.unwrap();
        assert_eq!(reals(&primal[0]), [1.; 3]);
        assert_eq!(ad[0], primal[0]);
        assert_eq!(reals(&ad[1]), [-3.; 3]);
    }
}

#[test]
fn an_asserting_map_checks_each_point_in_the_primal_and_directional_fold() {
    let source = compile(
        r#"function positive
             input Real u;
             output Real y;
           algorithm
             assert(u > 0, "positive");
             y := u*u;
           end positive;
           model LoopAssertion
             Real x[3];
           equation
             for i in 1:3 loop
               der(x[i]) = positive(x[i]);
             end for;
           end LoopAssertion;"#,
        "LoopAssertion",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let equation = &kernels.stages()[1].equations()[0];
        let site = equation.site();
        assert!(site.has_source_assertion_flow());
        let assertion = &equation.assertions()[0];
        assert_eq!(
            assertion.message().literal(formal.view).as_deref(),
            Some("positive")
        );
        for broken in [None, Some(0), Some(1), Some(2)] {
            check_asserting_map(&kernels, broken);
        }
    });
}

#[test]
fn vector_conversion_preserves_tensor_and_scalar_values_and_ad() {
    let source = compile(
        "model Dimensions Real x[1,3,1]; Real v[3],z,w[1],one[1,1],u[1]; equation der(x)=zeros(1,3,1); v=vector(x); z=v[1]; w=vector(z); one=fill(v[1],1,1); u=vector(one); end Dimensions;",
        "Dimensions",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let (residuals, directions, _) = evaluate(&kernels, |source, i| match source {
            Some(("x", 0)) => ((i + 1) as f64, 1.),
            Some(("x", 1)) => (0., 0.),
            Some(("v", 0)) => ((i + 1) as f64, 2.),
            Some(("z" | "one", 0)) => (1., 3.),
            Some(("w" | "u", 0)) => (1., 4.),
            other => panic!("{other:?}"),
        });
        assert_eq!(residuals, [0.; 10]);
        assert_eq!(directions.iter().filter(|&&v| v == 0.).count(), 3);
        assert_eq!(directions.iter().filter(|&&v| v == 1.).count(), 7);
    });
}

#[test]
fn third_derivative_keeps_invariant_scales_in_the_residual_and_tangent() {
    let source = compile(
        r#"model ScaledChain
             parameter Real p = 2;
             Real x, y, v, a, j;
           equation
             der(x) = -x;
             y = sum({p*x, x*p}) + x/p;
             v = der(y);
             a = der(v);
             j = der(a);
           end ScaledChain;"#,
        "ScaledChain",
    );
    let formal = construct_formal_derivatives(&source).unwrap();
    formal.inspect(|formal| {
        let y = formal
            .source
            .variables()
            .find(|(_, v)| v.name().as_str() == "y")
            .unwrap()
            .0;
        assert!(formal.coordinate(y, 3).is_some());
        let kernels = lower_formal_derivative_stages(formal).unwrap();
        let (residuals, tangents, _) = evaluate(&kernels, |source, _| {
            let (name, order) = source.unwrap();
            let sign = if order % 2 == 0 { 1. } else { -1. };
            match name {
                "p" => (2., 0.),
                "x" => (2. * sign, sign),
                "y" | "a" => (9. * sign, 4.5 * sign),
                "v" | "j" => (-9. * sign, -4.5 * sign),
                _ => panic!("unexpected variable {name}"),
            }
        });
        assert!(!residuals.is_empty());
        assert!(residuals.iter().all(|r| *r == 0.), "{residuals:?}");
        assert!(tangents.iter().all(|r| *r == 0.), "{tangents:?}");
    });
}
