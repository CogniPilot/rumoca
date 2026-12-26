//! MLS 3.7 §12.2: a dimension of a function local may call another function
//! of the inputs, as `Modelica.Electrical.Polyphase.Functions` sizes
//! `oBase[numberOfSymmetricBaseSystems(m)]`. Each call site proves the input
//! values, and the extent is the value the called function returns for them.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const MODELS: &str = r#"
package Extents
  function bases
    input Integer m;
    output Integer n;
  algorithm
    n := if mod(m, 2) == 0 then 2 else 1;
  end bases;
  function total
    input Integer m;
    output Real y;
  protected
    Real o[bases(m)] = fill(1.0, bases(m));
  algorithm
    y := sum(o) + m;
  end total;
  model M
    Real even = total(4)*time;
    Real odd = total(3)*time;
  end M;
end Extents;
"#;

const RUNTIME_MATRIX_RESULT: &str = r#"
model RuntimeMatrixResult
  function makePoints
    input Integer n;
    output Real points[:,3];
  algorithm
    points := fill(2.0,n,3);
  end makePoints;

  function readPoints
    input Integer n;
    output Real result;
  algorithm
    result := sum(makePoints(n));
  end readPoints;

  output Real observed = readPoints(if time < 0.05 then 2 else 3);
end RuntimeMatrixResult;
"#;

#[test]
fn ordinary_function_calls_return_runtime_sized_tensors() {
    assert_runtime_matrix_result(RUNTIME_MATRIX_RESULT);
}

#[test]
fn a_runtime_integer_formal_can_size_a_proven_fill_result() {
    let source = RUNTIME_MATRIX_RESULT.replace("points[:,3]", "points[n,3]");
    assert_runtime_matrix_result(&source);
    let mismatched = source.replace("fill(2.0,n,3)", "fill(2.0,n + 1,3)");
    let error = Compiler::new()
        .model("RuntimeMatrixResult")
        .compile_str(&mismatched, "RuntimeMatrixResult.mo")
        .expect_err("the fill length must prove the declared extent");
    assert!(
        error
            .to_string()
            .contains("extent depends on the value of scalar `n`"),
        "{error}"
    );
}

fn assert_runtime_matrix_result(source: &str) {
    let compiled = Compiler::new()
        .model("RuntimeMatrixResult")
        .compile_str(source, "RuntimeMatrixResult.mo")
        .expect("the result keeps its runtime row extent");
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.125,
                execution_policy,
                ..SimOptions::default()
            },
        )
        .unwrap();
        let observed = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        let values = &result.data[observed];
        assert_eq!(values.first(), Some(&12.0), "{execution_policy:?}");
        assert_eq!(values.last(), Some(&18.0), "{execution_policy:?}");
    }
}

#[test]
fn ordinary_runtime_results_size_bound_and_assigned_locals() {
    let source = r#"
model RuntimeResultLocals
  function makePoints
    input Integer n;
    output Real points[:,3];
  algorithm
    points := fill(2.0,n,3);
  end makePoints;

  function readPoints
    input Integer n;
    output Real result;
  protected
    Real bound[:,:] = makePoints(n);
    Real assigned[:,3];
  algorithm
    assigned := makePoints(n + 1);
    result := sum(bound) + 2 * sum(assigned);
  end readPoints;

  output Real observed = readPoints(if time < 0.05 then 2 else 3);
end RuntimeResultLocals;
"#;
    let compiled = Compiler::new()
        .model("RuntimeResultLocals")
        .compile_str(source, "RuntimeResultLocals.mo")
        .expect("both locals keep their call result descriptors");
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.125,
                execution_policy,
                ..SimOptions::default()
            },
        )
        .unwrap();
        let observed = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        let values = &result.data[observed];
        assert_eq!(values.first(), Some(&48.0), "{execution_policy:?}");
        assert_eq!(values.last(), Some(&66.0), "{execution_policy:?}");
    }
}

const RUNTIME_TENSOR_ARGUMENT: &str = r#"
model RuntimeDescriptorArgument
  function makePoints
    input Integer n;
    output Real points[:,:];
  algorithm
    points := fill(2.0, n, if n == 2 then 3 else 4);
  end makePoints;

  function reducePoints
    input Real points[:,3];
    output Real result;
  algorithm
    result := sum(points) + size(points, 1);
  end reducePoints;

  function advance
    input Integer n;
    output Real result;
  protected
    Real points[:,:] = makePoints(n);
  algorithm
    result := reducePoints(points);
  end advance;

  output Real observed = advance(if time < 0.05 then 2 else 3);
end RuntimeDescriptorArgument;
"#;

#[test]
fn ordinary_runtime_tensor_arguments_keep_the_formal_axes_in_dae() {
    let compiled = Compiler::new()
        .model("RuntimeDescriptorArgument")
        .compile_str_dae(RUNTIME_TENSOR_ARGUMENT, "RuntimeDescriptorArgument.mo")
        .expect("the call receives a descriptor and preserves the declared width");
    let serialized = serde_json::to_string(&compiled.dae).unwrap();
    let replayed: rumoca_ir_dae::Dae = serde_json::from_str(&serialized).unwrap();
    replayed.inspect(|view| {
        let receiver = (0..view.function_count())
            .filter_map(|index| view.function_id(index))
            .filter_map(|id| view.function(id))
            .find(|function| function.name().as_str().ends_with(".reducePoints"))
            .expect("the receiving function is declared");
        let parameter = receiver.parameter_types().iter().next().unwrap();
        assert_eq!(
            view.value_type(parameter).unwrap().runtime_axes(),
            Some(
                [
                    rumoca_core::ExtentConstraint::Flexible,
                    rumoca_core::ExtentConstraint::Fixed(3),
                ]
                .as_slice()
            )
        );
    });
}

#[test]
fn ordinary_runtime_tensor_arguments_bind_both_execution_policies() {
    let compile = |source| {
        Compiler::new()
            .model("RuntimeDescriptorArgument")
            .compile_str_dae(source, "RuntimeDescriptorArgument.mo")
            .expect("both controls have compatible declared tensor axes")
    };
    let matching_source = RUNTIME_TENSOR_ARGUMENT.replace("else 4", "else 3");
    let matching = compile(&matching_source);
    let mismatched = compile(RUNTIME_TENSOR_ARGUMENT);
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let options = SimOptions {
            t_end: 0.125,
            execution_policy,
            ..SimOptions::default()
        };
        let result = simulate_dae_with_diagnostics(&matching.dae, &options)
            .expect("the runtime formal receives each concrete row count");
        let index = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        assert_eq!(
            result.data[index].first(),
            Some(&14.0),
            "{execution_policy:?}"
        );
        assert_eq!(
            result.data[index].last(),
            Some(&21.0),
            "{execution_policy:?}"
        );
        let error = simulate_dae_with_diagnostics(&mismatched.dae, &options)
            .expect_err("a later matrix must satisfy the formal's fixed width");
        assert!(
            error
                .to_string()
                .contains("axis 2 requires extent 3 but the value has 4"),
            "{execution_policy:?}: {error}"
        );
    }
}

const RUNTIME_DEPENDENT_ARGUMENT: &str = r#"
model RuntimeDependentArgument
  function makePoints
    input Integer n;
    output Real points[:,3];
  algorithm
    points := fill(2.0, n, 3);
  end makePoints;

  function reducePair
    input Real first[:,3];
    input Real second[size(first, 1),3];
    input Real padded[size(first, 1) + 1,3];
    output Real result;
  protected
    Real total = sum(second);
  algorithm
    result := sum(first) + total + sum(padded);
  end reducePair;

  function advance
    input Integer n;
    output Real result;
  protected
    Real points[:,3] = makePoints(n);
  algorithm
    result := reducePair(points, points, makePoints(n + 1));
  end advance;

  output Real observed = advance(if time < 0.05 then 2 else 3);
end RuntimeDependentArgument;
"#;

#[test]
fn a_dependent_runtime_formal_checks_the_prior_descriptor_on_entry() {
    let compiled = Compiler::new()
        .model("RuntimeDependentArgument")
        .compile_str_dae(RUNTIME_DEPENDENT_ARGUMENT, "RuntimeDependentArgument.mo")
        .expect("the dependent extent is checked on entry");
    compiled.dae.inspect(|view| {
        let receiver = (0..view.function_count())
            .filter_map(|index| view.function_id(index))
            .filter_map(|id| view.function(id))
            .find(|function| function.name().as_str().ends_with(".reducePair"))
            .unwrap();
        let mut statements = receiver.statements();
        for _ in 0..2 {
            assert!(matches!(
                statements.next(),
                Some(rumoca_ir_dae::FunctionStatementView::Assertion { .. })
            ));
        }
    });
}

#[test]
fn dependent_runtime_arguments_check_each_invocation_in_both_policies() {
    let compile = |source| {
        Compiler::new()
            .model("RuntimeDependentArgument")
            .compile_str_dae(source, "RuntimeDependentArgument.mo")
            .expect("all controls have compatible declared widths")
    };
    let bad_second = RUNTIME_DEPENDENT_ARGUMENT.replace(
        "reducePair(points, points, makePoints(n + 1))",
        "reducePair(points, makePoints(if n < 3 then n else n + 1), makePoints(n + 1))",
    );
    let bad_padded = RUNTIME_DEPENDENT_ARGUMENT.replace(
        "makePoints(n + 1)",
        "makePoints(if n < 3 then n + 1 else n + 2)",
    );
    let good = compile(RUNTIME_DEPENDENT_ARGUMENT);
    let bad_controls = [
        ("second", compile(&bad_second)),
        ("padded", compile(&bad_padded)),
    ];
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let options = SimOptions {
            t_end: 0.125,
            execution_policy,
            ..SimOptions::default()
        };
        let result = simulate_dae_with_diagnostics(&good.dae, &options)
            .expect("all dependent extents match on both sides of the change");
        let observed = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        assert_eq!(
            result.data[observed].first(),
            Some(&42.0),
            "{execution_policy:?}"
        );
        assert_eq!(
            result.data[observed].last(),
            Some(&60.0),
            "{execution_policy:?}"
        );
        for (formal, control) in &bad_controls {
            let error = simulate_dae_with_diagnostics(&control.dae, &options)
                .expect_err("the later call violates the dependent extent");
            let expected =
                format!("Function parameter {formal} has an unexpected extent on axis 1");
            assert!(
                error.to_string().contains(&expected),
                "{execution_policy:?}: {error}"
            );
        }
    }
}

#[test]
fn fixed_argument_can_satisfy_a_descriptor_dependent_formal() {
    let original = "reducePair(points, points, makePoints(n + 1))";
    let fixed_call = "reducePair(points, fill(1.0, 2, 3), makePoints(n + 1))";
    let guarded_source = RUNTIME_DEPENDENT_ARGUMENT.replace(
        original,
        "if n == 2 then reducePair(makePoints(n), fill(1.0, 2, 3), makePoints(n + 1)) else 18.0",
    );
    let unguarded_source = RUNTIME_DEPENDENT_ARGUMENT.replace(original, fixed_call);
    let compile = |source| {
        Compiler::new()
            .model("RuntimeDependentArgument")
            .compile_str_dae(source, "RuntimeDependentArgument.mo")
            .expect("a fixed actual has a checked call-entry extent")
    };
    let guarded = compile(&guarded_source);
    let unguarded = compile(&unguarded_source);
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let options = SimOptions {
            t_end: 0.125,
            execution_policy,
            ..SimOptions::default()
        };
        let result = simulate_dae_with_diagnostics(&guarded.dae, &options)
            .expect("the guarded invocation always satisfies the formal");
        let index = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        assert_eq!(
            result.data[index].first(),
            Some(&36.0),
            "{execution_policy:?}"
        );
        assert_eq!(
            result.data[index].last(),
            Some(&18.0),
            "{execution_policy:?}"
        );
        let error = simulate_dae_with_diagnostics(&unguarded.dae, &options)
            .expect_err("the later invocation requires more rows than the fixed actual");
        assert!(
            error
                .to_string()
                .contains("Function parameter second has an unexpected extent on axis 1"),
            "{execution_policy:?}: {error}"
        );
    }
}

fn simulate_to_one(source: &str, model: &str) -> rumoca_sim::SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "Extents.mo")
        .expect("the model compiles");
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .expect("the model simulates")
}

#[test]
fn a_local_extent_calls_a_function_of_the_inputs() {
    let result = simulate_to_one(MODELS, "Extents.M");
    let last = |name: &str| {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .expect("the result records the column");
        *result.data[column].last().expect("a sample")
    };
    // total(4) sums two ones, total(3) one.
    assert!(
        (last("even") - 6.0).abs() < 1e-12,
        "even = {}",
        last("even")
    );
    assert!((last("odd") - 4.0).abs() < 1e-12, "odd = {}", last("odd"));
}

// MLS §5.3. A local function owns both its formal dimensions and its body.
// Equal dimensions can hide the wrong choice from the shape checker.
#[test]
fn sibling_calls_keep_their_lexical_function_even_with_the_same_signature() {
    let source = r#"
model LocalCalls
  model First
    Real x;
  protected
    function position
      input Real u[2];
      output Real y;
    algorithm
      y := u[2];
    end position;
  equation
    x = position({time, 2*time});
  end First;
  model Second
    Real x;
  protected
    function position
      input Real u[2];
      output Real y;
    algorithm
      y := u[1];
    end position;
  equation
    x = position({4*time, 5*time});
  end Second;
  First a;
  Second b;
  Real observed = a.x + 10*b.x;
end LocalCalls;
"#;
    let wider = source
        .replacen("input Real u[2]", "input Real u[3]", 1)
        .replace("{time, 2*time}", "{time, 2*time, 3*time}");
    // An algorithm's call first reaches the main collection worklist
    // after the equation in Second has already seeded the short key.
    let algorithm = source.replacen("equation\n    x =", "algorithm\n    x :=", 1);
    for model in [source, wider.as_str(), algorithm.as_str()] {
        let result = simulate_to_one(model, "LocalCalls");
        let column = result.names.iter().position(|n| n == "observed").unwrap();
        assert_eq!(result.data[column].last(), Some(&42.0));
    }
}

const INDEXED_CALLS: &str = r#"
model StaticCalls
  function sliceSum
    input Real x[:];
    input Integer skip;
    output Real y;
  protected
    Real tail[size(x,1)-skip];
  algorithm
    tail := x[1+skip:size(x,1)];
    y := sum(tail);
  end sliceSum;
  function combine
    input Real x[:];
    output Real y;
  algorithm
    y := 0;
    for k in 3:-2:0 loop
      y := 2*y + sliceSum(x, k);
    end for;
  end combine;
  Real y = combine({time,2*time,3*time,4*time});
end StaticCalls;
"#;

#[test]
fn a_fixed_loop_selects_the_callees_exact_local_shape_in_iteration_order() {
    let result = simulate_to_one(INDEXED_CALLS, "StaticCalls");
    let y = result.names.iter().position(|name| name == "y").unwrap();
    // k=3 takes the last entry. k=1 doubles the first result and adds
    // the last three entries. Zero is outside this stepped range.
    assert_eq!(result.data[y].last(), Some(&17.0));
}

#[test]
fn a_loop_specialization_must_prove_every_reachable_local_shape() {
    let source = INDEXED_CALLS.replace("3:-2:0", "3:2:5");
    let error = Compiler::new()
        .model("StaticCalls")
        .compile_str(&source, "StaticCalls.mo")
        .err()
        .expect("the second call has a negative local extent");
    assert!(format!("{error:?}").contains("ED019"), "{error:?}");
}
