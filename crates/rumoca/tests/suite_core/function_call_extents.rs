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

#[test]
fn ordinary_runtime_tensor_arguments_keep_the_formal_axes_in_dae() {
    let source = r#"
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
    let compiled = Compiler::new()
        .model("RuntimeDescriptorArgument")
        .compile_str_dae(source, "RuntimeDescriptorArgument.mo")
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
fn a_local_extent_calls_a_function_of_the_inputs() {
    let compiled = Compiler::new()
        .model("Extents.M")
        .compile_str(MODELS, "Extents.mo")
        .expect("the model compiles");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .expect("the model simulates");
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
