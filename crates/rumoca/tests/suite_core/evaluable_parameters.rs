//! STRUCT-T10(a): `final` and `Evaluate=true` parameters with evaluable
//! bindings are read as their values, while every declaration stays and
//! ordinary parameters keep their runtime meaning.

use rumoca::Compiler;
use rumoca_ir_dae as dae;
use rumoca_phase_structural::fold_evaluable_parameters;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const FOLDED: &str = "
model Folded
  parameter Real n[3] = {0, 0, 1} annotation(Evaluate = true);
  final parameter Real e[3] = n / sqrt(n * n);
  parameter Real k = 2;
  final parameter Real kk = 2 * k;
  parameter Integer m = 2 annotation(Evaluate = true);
  parameter Real tEvent = 0.45 annotation(Evaluate = true);
  parameter Real w0 = 3 annotation(Evaluate = true);
  parameter Real wFree(fixed = false) annotation(Evaluate = true);
  Real x(start = 1, fixed = true);
  Real y[3];
  Real w;
  discrete Real d(start = 0, fixed = true);
initial equation
  w = w0;
  wFree = w0 + 1;
equation
  der(x) = -e[3] * x * kk / m;
  y = e * x + {0, 0, wFree};
  der(w) = 0;
  when time > tEvent then
    d = m;
  end when;
  assert(e[3] > 0, \"the axis keeps a positive third component\");
end Folded;";

fn compile(source: &str, name: &str) -> std::sync::Arc<dae::Dae> {
    Compiler::new()
        .model(name)
        .compile_str(source, "evaluable_parameters.mo")
        .unwrap()
        .dae
}

fn evaluable(model: &dae::Dae) -> Vec<String> {
    model.inspect(|view| {
        view.variables()
            .filter(|(_, variable)| variable.is_evaluable())
            .map(|(_, variable)| variable.name().to_string())
            .collect()
    })
}

/// Names of every parameter an expression coordinate reads.
fn read_parameters(model: &dae::Dae) -> Vec<String> {
    model.inspect(|view| {
        let mut names = (0..view.expression_count())
            .filter_map(|index| view.expression(view.expression_id(index)?))
            .filter_map(|node| match node.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(id)) => {
                    Some(view.variable(id.into()).unwrap().name().to_string())
                }
                _ => None,
            })
            .collect::<Vec<_>>();
        names.sort();
        names.dedup();
        names
    })
}

fn declarations(model: &dae::Dae) -> Vec<(String, dae::VariableRole, bool)> {
    model.inspect(|view| {
        view.variables()
            .map(|(_, variable)| {
                (
                    variable.name().to_string(),
                    variable.role(),
                    variable.binding().is_some(),
                )
            })
            .collect()
    })
}

#[test]
fn only_final_and_evaluate_parameters_over_evaluable_bindings_are_marked() {
    let source = compile(FOLDED, "Folded");
    assert_eq!(evaluable(&source), ["n", "e", "m", "tEvent", "w0"]);
}

/// A conditional binding reads every branch: a translation-time condition that
/// would select a literal does not make the ordinary parameter in the other
/// branch disappear, so the parameter stays unmarked and construction accepts
/// the model (the MSL `ThermalAmbientSMPM.constTr` shape).
#[test]
fn a_binding_with_an_ordinary_branch_is_not_marked() {
    let source = compile(
        "model Branches
           final parameter Boolean useFirst = false;
           parameter Real ordinary = 2;
           final parameter Real k = if useFirst then ordinary else 3;
           Real x(start = 1, fixed = true);
         equation
           der(x) = -k * x;
         end Branches;",
        "Branches",
    );
    assert_eq!(evaluable(&source), ["useFirst"]);
}

#[test]
fn an_explicit_evaluate_false_outranks_final() {
    let source = compile(
        "model Refused
           final parameter Real k = 2 annotation(Evaluate = false);
           final parameter Real c = 3;
           Real x(start = 1, fixed = true);
         equation
           der(x) = -k * c * x;
         end Refused;",
        "Refused",
    );
    assert_eq!(evaluable(&source), ["c"]);
}

#[test]
fn a_dependent_parameter_of_evaluable_parameters_is_evaluable() {
    let source = compile(
        "model Dependent
           parameter Real n[3] = {0, 3, 4} annotation(Evaluate = true);
           parameter Real k = 2;
           Real x(start = 1, fixed = true);
         protected
           parameter Real e[3] = n / sqrt(n * n);
           parameter Real ek = e[2] * k;
           parameter Real refused = 2 * e[3] annotation(Evaluate = false);
           parameter Real independent = 5;
         equation
           der(x) = -(e[3] + ek + refused + independent) * x;
         end Dependent;",
        "Dependent",
    );
    assert_eq!(evaluable(&source), ["n", "e"]);
    let folded = fold_evaluable_parameters(&source).unwrap().unwrap();
    assert_eq!(
        read_parameters(&folded),
        ["ek", "independent", "k", "refused"],
        "a dependent parameter reading an ordinary one stays a parameter"
    );
}

#[test]
fn folding_replaces_every_evaluable_read_and_keeps_every_declaration() {
    let source = compile(FOLDED, "Folded");
    let folded = fold_evaluable_parameters(&source)
        .unwrap()
        .expect("evaluable parameters are read");
    assert_eq!(declarations(&source), declarations(&folded));
    assert_eq!(evaluable(&source), evaluable(&folded));
    let before = read_parameters(&source);
    for name in ["n", "e", "m", "tEvent", "w0"] {
        assert!(before.iter().any(|item| item == name), "{name}: {before:?}");
    }
    assert_eq!(read_parameters(&folded), ["k", "kk", "wFree"]);
}

#[test]
fn folded_values_drive_event_initial_and_continuous_rows() {
    let source = compile(FOLDED, "Folded");
    let result = simulate_dae_with_diagnostics(
        &source,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).unwrap();
        &result.data[index]
    };
    for (row, &time) in result.times.iter().enumerate() {
        let x = (-2.0 * time).exp();
        let d = if time > 0.45 { 2.0 } else { 0.0 };
        for (name, expected) in [("x", x), ("y[3]", x + 4.0), ("w", 3.0), ("d", d)] {
            // The event instant reports both limits; only its sides are fixed.
            if name == "d" && (time - 0.45).abs() < 1e-6 {
                continue;
            }
            let actual = column(name)[row];
            assert!(
                (actual - expected).abs() < 1e-4,
                "{name} at {time}: {actual} != {expected}"
            );
        }
    }
}

#[test]
fn an_assertion_over_a_folded_parameter_is_still_enforced() {
    let text = FOLDED.replace(
        "assert(e[3] > 0, \"the axis keeps a positive third component\");",
        "assert(m < 2, \"m stays below two\");",
    );
    let source = compile(&text, "Folded");
    let folded = fold_evaluable_parameters(&source).unwrap().unwrap();
    assert!(!read_parameters(&folded).iter().any(|item| item == "m"));
    let result = simulate_dae_with_diagnostics(
        &source,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    );
    let Err(error) = result else {
        panic!("the folded assertion fails");
    };
    let error = format!("{error:?}");
    assert!(error.contains("m stays below two"), "{error}");
}

/// The `m_flow_nominal`/`m_flow_small` pair of `Modelica.Fluid` pipe flow
/// models: each binding reads the other only in the branch a folded
/// `Evaluate=true` flag never selects, so the folded bindings form no cycle.
const FOLDED_BRANCH_CYCLE: &str = "
model FoldedBranchCycle
  parameter Boolean use_eps = false annotation(Evaluate = true);
  parameter Real g(start = 1, fixed = false);
  parameter Real a = if use_eps then 2*b else g;
  parameter Real b = if use_eps then 3 else 100*a;
  Real x(start = 0, fixed = true);
initial equation
  g = 0.5;
equation
  der(x) = b;
end FoldedBranchCycle;";

#[test]
fn a_folded_condition_selects_its_branch_and_drops_the_unselected_reads() {
    let model = compile(FOLDED_BRANCH_CYCLE, "FoldedBranchCycle");
    let folded = fold_evaluable_parameters(&model)
        .expect("folding succeeds")
        .expect("use_eps is read and evaluable");
    // The unselected arms read `b` from `a` and `a` from `b`; only the
    // selected `g` and `100*a` survive.
    assert_eq!(binding_reads(&folded, "a"), vec!["g".to_string()]);
    assert_eq!(binding_reads(&folded, "b"), vec!["a".to_string()]);
    assert!(
        !read_parameters(&folded)
            .iter()
            .any(|item| item == "use_eps")
    );

    let result = simulate_dae_with_diagnostics(
        &model,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("FoldedBranchCycle simulates: {error}"));
    let index = result
        .names
        .iter()
        .position(|name| name == "x")
        .expect("x is recorded");
    let x = *result.data[index].last().expect("x has samples");
    // b = 100*a = 100*g = 50, so x(1) = 50.
    assert!((x - 50.0).abs() < 1e-6, "x(1) = {x}");
}

/// Evaluated parameter reads, distinct from the complete source arm DAG.
fn binding_reads(model: &dae::Dae, name: &str) -> Vec<String> {
    model.inspect(|view| {
        let (_, variable) = view
            .variables()
            .find(|(_, variable)| variable.name().to_string() == name)
            .unwrap_or_else(|| panic!("{name} is declared"));
        let binding = variable.binding().expect("the declaration has a binding");
        let mut names = Vec::new();
        rumoca_eval_dae::for_each_selected_value_expression(view, binding, |_, node| {
            if let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(id)) =
                node.operation()
            {
                names.push(view.variable(id.into()).unwrap().name().to_string());
            }
        });
        names.sort();
        names.dedup();
        names
    })
}

const ARRAY_BUILTINS: &str = "
record MassSplit
  Real m;
  Real c;
end MassSplit;
function bodyTranspose input Real B[2, 3]; output Real y[3, 2]; algorithm y := transpose(B); end bodyTranspose;
function bodyIdentity input Integer n; output Integer y[n, n]; algorithm y := identity(n); end bodyIdentity;
function bodyDiagonal input Real v[3]; output Real y[3, 3]; algorithm y := diagonal(v); end bodyDiagonal;
function bodyOuter input Real v[3]; output Real y[3, 3]; algorithm y := outerProduct(v, v); end bodyOuter;
function bodyCross input Real v[3]; output Real y[3]; algorithm y := cross(v, {0, 0, 1}); end bodyCross;
function bodySkew input Real v[3]; output Real y[3, 3]; algorithm y := skew(v); end bodySkew;
function bodySmooth input Real v; output Real y; algorithm y := smooth(0, v); end bodySmooth;
function bodyNoEvent input Real v; output Real y; algorithm y := noEvent(v); end bodyNoEvent;
function bodyBlock
  input Real v[3];
  output Real y[3, 3];
algorithm
  y := zeros(3, 3);
  y[1:2, 2:3] := {{v[1], v[2]}, {v[3], v[1]}};
  y[3, 1:2] := {v[2], v[3]};
end bodyBlock;
function split
  input Real total;
  output MassSplit head;
algorithm
  head.m := total - 0.5;
  head.c := 2 * head.m;
end split;
model ArrayBuiltins
  parameter Real a[3] = {1, 2, 3} annotation(Evaluate = true);
  parameter Real B[2, 3] = {{1, 2, 3}, {4, 5, 6}} annotation(Evaluate = true);
  final parameter Real t[3, 2] = transpose(B);
  final parameter Integer i[3, 3] = identity(3);
  final parameter Real d[3, 3] = diagonal(a);
  final parameter Real o[3, 3] = outerProduct(a, a);
  final parameter Real c[3] = cross(a, {0, 0, 1});
  final parameter Real k[3, 3] = skew(a);
  final parameter Real sm = smooth(0, a[1]);
  final parameter Real ne = noEvent(a[2]);
  final parameter Real ft[3, 2] = bodyTranspose(B);
  final parameter Integer fi[3, 3] = bodyIdentity(3);
  final parameter Real fd[3, 3] = bodyDiagonal(a);
  final parameter Real fo[3, 3] = bodyOuter(a);
  final parameter Real fc[3] = bodyCross(a);
  final parameter Real fk[3, 3] = bodySkew(a);
  final parameter Real fsm = bodySmooth(a[1]);
  final parameter Real fne = bodyNoEvent(a[2]);
  final parameter MassSplit p = split(a[3]);
  final parameter Real fb[3, 3] = bodyBlock(a);
  Real x(start = 1, fixed = true);
equation
  der(x) = -(sum(t) + sum(i) + sum(d) + sum(o) + sum(c) + sum(k) + sm + ne
    + sum(ft) + sum(fi) + sum(fd) + sum(fo) + sum(fc) + sum(fk) + fsm + fne
    + p.m + p.c + sum(fb)) * x;
end ArrayBuiltins;";

/// MLS 3.7 §4.5, §18.6: a `final` parameter bound through an array builtin
/// (§10.3: `transpose`, `identity`, `diagonal`, `outerProduct`, `cross`, `skew`)
/// or a value-transparent one (§3.7.4: `smooth`, `noEvent`), in
/// the binding itself or inside the body of the function it calls, or through
/// a record output a function assigns field by field (§11.2.1), or through a
/// block of a matrix a function assigns by slices (§10.5), is evaluated
/// at translation like any other evaluable binding.
#[test]
fn bindings_through_array_and_transparent_builtins_are_evaluable() {
    let source = compile(ARRAY_BUILTINS, "ArrayBuiltins");
    let mut marked = evaluable(&source);
    marked.sort();
    let mut expected = [
        "a", "B", "t", "i", "d", "o", "c", "k", "sm", "ne", "ft", "fi", "fd", "fo", "fc", "fk",
        "fsm", "fne", "p.m", "p.c", "fb",
    ];
    expected.sort_unstable();
    assert_eq!(marked, expected);
}

/// The folded value of `name` in row-major order, and its declared extents.
fn folded_value(model: &dae::Dae, name: &str) -> (Vec<f64>, Vec<u32>) {
    model.inspect(|view| {
        let (id, variable) = view
            .variables()
            .find(|(_, variable)| variable.name().as_str() == name)
            .unwrap_or_else(|| panic!("`{name}` is declared"));
        let values = rumoca_eval_dae::NumericEvaluator::new(view)
            .source_initial_values(id)
            .unwrap_or_else(|error| panic!("`{name}` has a value: {error}"))
            .materialize()
            .into_iter()
            .map(|value| match value {
                rumoca_eval_dae::NumericSourceScalar::Real(value) => value,
                rumoca_eval_dae::NumericSourceScalar::Integer(value) => value as f64,
                other => panic!("`{name}` holds a non-numeric {other:?}"),
            })
            .collect();
        (values, variable.value_type().dimensions().to_vec())
    })
}

/// The admitted parameters of `ArrayBuiltins` fold to their MLS values with
/// their declared shapes, the binding and the function-body forms alike, and
/// no expression reads them afterwards.
#[test]
fn bindings_through_array_and_transparent_builtins_fold_to_their_values() {
    let source = compile(ARRAY_BUILTINS, "ArrayBuiltins");
    let folded = fold_evaluable_parameters(&source)
        .unwrap()
        .expect("ArrayBuiltins reads evaluable parameters");
    let expected: [(&[&str], &[f64], &[u32]); 11] = [
        (&["t", "ft"], &[1.0, 4.0, 2.0, 5.0, 3.0, 6.0], &[3, 2]),
        (
            &["i", "fi"],
            &[1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0],
            &[3, 3],
        ),
        (
            &["d", "fd"],
            &[1.0, 0.0, 0.0, 0.0, 2.0, 0.0, 0.0, 0.0, 3.0],
            &[3, 3],
        ),
        (
            &["o", "fo"],
            &[1.0, 2.0, 3.0, 2.0, 4.0, 6.0, 3.0, 6.0, 9.0],
            &[3, 3],
        ),
        (&["c", "fc"], &[2.0, -1.0, 0.0], &[3]),
        (
            &["k", "fk"],
            &[0.0, -3.0, 2.0, 3.0, 0.0, -1.0, -2.0, 1.0, 0.0],
            &[3, 3],
        ),
        (&["sm", "fsm"], &[1.0], &[]),
        (&["ne", "fne"], &[2.0], &[]),
        (&["p.m"], &[2.5], &[]),
        (&["p.c"], &[5.0], &[]),
        (
            &["fb"],
            &[0.0, 1.0, 2.0, 0.0, 3.0, 1.0, 2.0, 3.0, 0.0],
            &[3, 3],
        ),
    ];
    for (names, values, extents) in expected {
        for name in names {
            assert_eq!(
                folded_value(&folded, name),
                (values.to_vec(), extents.to_vec()),
                "{name}"
            );
        }
    }
    let read = read_parameters(&folded);
    assert!(
        expected
            .iter()
            .flat_map(|(names, _, _)| names.iter())
            .all(|name| !read.iter().any(|read| read == name)),
        "every admitted parameter is folded: {read:?}"
    );
}

/// MLS 3.7 §10.6.13: an Integer actual of a function's Real input is a Real
/// inside the body, so a `final` parameter bound to `cube(2097152)` is the
/// finite Real `2^63`, evaluated at translation, not an Integer overflow that
/// leaves the parameter unevaluated.
#[test]
fn an_integer_actual_of_a_real_input_is_evaluated_as_a_real() {
    let source = compile(
        "function cube
           input Real x;
           output Real y;
         algorithm
           y := x * x * x;
         end cube;
         model RealInputs
           final parameter Real big = cube(2097152);
           Real x(start = 1, fixed = true);
         equation
           der(x) = -big * 1e-19 * x;
         end RealInputs;",
        "RealInputs",
    );
    assert_eq!(evaluable(&source), ["big"]);
    let folded = fold_evaluable_parameters(&source)
        .unwrap()
        .expect("RealInputs reads an evaluable parameter");
    assert_eq!(
        folded_value(&folded, "big"),
        (vec![2f64.powi(63)], Vec::new())
    );
}
