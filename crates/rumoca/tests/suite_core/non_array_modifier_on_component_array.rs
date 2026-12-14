//! MLS §7.2.5: without `each`, a modifier on a component array must be an
//! array with the component's dimensions. A proven scalar (a literal, a scalar
//! parameter, arithmetic over scalars, a scalar-result call with scalar
//! arguments, also inside a nested record modifier) is refused (EI038) instead
//! of being broadcast as if `each` had been written (#1005). A scalar-result
//! function vectorized over an array argument is an array, and is distributed. OpenModelica
//! (a96aa1a) refuses the original scalar
//! forms with "Non-array modification ... possibly due to missing 'each'".

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"package E
  function twice
    input Real x;
    output Real y;
  algorithm
    y := 2*x;
  end twice;
  function weighted
    input Real weights[3];
    input Real scale;
    output Real y;
  algorithm
    y := sum(weights)*scale;
  end weighted;
  partial function base
    input Real scale;
    output Real y;
  end base;
  function inherited
    extends base;
    input Real weights[3] = {1, 2, 3};
  algorithm
    y := sum(weights)*scale;
  end inherited;
  type Number = Real;
  type Vec3 = Real[3];
  function asNumber
    input Real x;
    output Number y;
  algorithm
    y := 2*x;
  end asNumber;
  function spread
    input Real x;
    output Vec3 y;
  algorithm
    y := {x, 2*x, 3*x};
  end spread;
  function total
    input Vec3 v;
    output Real y;
  algorithm
    y := sum(v);
  end total;
  model Cell
    Real k;
    output Real y = k;
  end Cell;
  record Rec
    Real x = 0;
  end Rec;
  model Leaf
    parameter Real p = 1;
    parameter Rec r;
    Real z(start = 0);
    output Real y = p + r.x;
  equation
    der(z) = p;
  end Leaf;
  model Scalar
    Leaf a[3](p = 3);
  end Scalar;
  model Negative
    Leaf a[3](p = -3);
  end Negative;
  model Nested
    Leaf a[3](z(start = 2));
  end Nested;
  model Each
    Leaf a[3](each p = 3);
  end Each;
  model Vector
    Leaf a[3](p = {3, 4, 5});
  end Vector;
  model NestedEach
    Leaf a[3](z(each start = 2));
  end NestedEach;
  model Reference
    parameter Real k = 3;
    Leaf a[3](p = k);
  end Reference;
  model Arithmetic
    parameter Real k = 3;
    Leaf a[3](p = 2*k + 1);
  end Arithmetic;
  model Call
    parameter Real k = 3;
    Leaf a[3](p = twice(k));
  end Call;
  model NestedRecord
    parameter Real k = 3;
    Leaf a[3](r(x = k));
  end NestedRecord;
  model Vectorized
    parameter Real ks[3] = {1, 2, 3};
    Leaf a[3](p = twice(ks));
  end Vectorized;
  model RankEqual
    Real weights[3] = {time + 1, 2, 3};
    Real s = time + 1;
    Cell a[3](k = weighted(weights, s));
  end RankEqual;
  model VectorizedLiteral
    Leaf a[3](p = twice({1, 2, 3}));
  end VectorizedLiteral;
  model InheritedInput
    Real scales[3] = {time + 1, 2*time + 2, 3*time + 3};
    Cell a[3](k = inherited(scales));
  end InheritedInput;
  model MixedRank
    Real weights[3] = {time + 1, 2, 3};
    Real scales[3] = {time + 1, 2*time + 2, 3*time + 3};
    Cell a[3](k = weighted(weights, scales));
  end MixedRank;
  model AliasScalarOutput
    Real c = time + 1;
    Cell a[3](k = asNumber(c));
  end AliasScalarOutput;
  model AliasArrayOutput
    Real c = time + 1;
    Cell a[3](k = spread(c));
  end AliasArrayOutput;
  model AliasArrayInput
    Real vs[3] = {time + 1, 2*time + 2, 3*time + 3};
    Cell a[3](k = total(vs));
  end AliasArrayInput;
  model AliasDot
    Real c = time + 1;
    Cell a[3](k = spread(c) * spread(c));
  end AliasDot;
  model AliasEachDot
    Real c = time + 1;
    Cell a[3](each k = spread(c) * spread(c));
  end AliasEachDot;
  model AliasPairwise
    Real c = time + 1;
    Cell a[3](k = spread(c) .* spread(c));
  end AliasPairwise;
  model NestedDot
    Real c = time + 1;
    Cell a[3](k = (spread(c) .* spread(c)) * spread(c));
  end NestedDot;
  model NestedEach
    Real c = time + 1;
    Cell a[3](each k = (spread(c) .* spread(c)) * spread(c));
  end NestedEach;
  operator record Factor
    Real x;
    encapsulated operator function '*'
      import E.Factor;
      input Factor a[3];
      input Factor b[3];
      output Real y;
    algorithm
      y := a[1].x * b[1].x;
    end '*';
  end Factor;
  model ScalarOverload
    Factor a[3] = {Factor(time + 1), Factor(2), Factor(3)};
    Factor b[3] = {Factor(2), Factor(3), Factor(4)};
    Cell cells[3](k = a * b);
  end ScalarOverload;
  model MatrixFill
    parameter Real m[3,3] = [1,0,0;0,2,0;0,0,3];
    Cell a[3](k = m * fill(time + 1, 3));
  end MatrixFill;
  model MatrixComprehension
    parameter Real m[3,3] = [1,0,0;0,2,0;0,0,3];
    Cell a[3](k = m * {time + i for i in 1:3});
  end MatrixComprehension;
  model MatrixSlice
    parameter Real m[3,3] = [1,0,0;0,2,0;0,0,3];
    Real v[4] = {time + 1, time + 2, time + 3, time + 4};
    Cell a[3](k = m * v[1:3]);
  end MatrixSlice;
  model BraceDot
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = v * {time + i for i in 1:3});
  end BraceDot;
  model EachBraceDot
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](each k = v * {time + i for i in 1:3});
  end EachBraceDot;
  model ArrayDot
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = v * array(time + i for i in 1:3));
  end ArrayDot;
  model EachArrayDot
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](each k = v * array(time + i for i in 1:3));
  end EachArrayDot;
  model RowDot
    parameter Real m[3,3] = [1,0,0;0,2,0;0,0,3];
    Real v[4] = {time + 1, time + 2, time + 3, time + 4};
    Cell a[3](k = m[1,:] * v[1:3]);
  end RowDot;
  model VectorIndexDot
    Real v[4] = {time + 1, time + 2, time + 3, time + 4};
    Cell a[3](k = v[{1,3}] * v[2:2:4]);
  end VectorIndexDot;
  model MatrixIdentity
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = identity(3) * v);
  end MatrixIdentity;
  model MatrixLiteral
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = [1,0,0;0,2,0;0,0,3] * v);
  end MatrixLiteral;
  model RightMatrix
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = v * diagonal({1,2,3}));
  end RightMatrix;
  model MatrixTranspose
    Real v[3] = {time + 1, time + 2, time + 3};
    Cell a[3](k = transpose([1,0,0;0,2,0;0,0,3]) * v);
  end MatrixTranspose;
end E;
"#;

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(&format!("E.{model}"))
        .compile_str(SOURCE, "E.mo")
        .map_err(|error| format!("{error:?}"))
}

/// The values of `a[1].y`, `a[2].y` and `a[3].y` after a short run.
fn element_outputs(model: &str) -> Vec<f64> {
    let compiled = compile(model).unwrap_or_else(|error| panic!("{model} compiles: {error}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    (1..=3)
        .map(|k| {
            let name = format!("a[{k}].y");
            let column = result
                .names
                .iter()
                .position(|recorded| *recorded == name)
                .unwrap_or_else(|| panic!("{model} records {name}: {:?}", result.names));
            *result.data[column].last().expect("a sample")
        })
        .collect()
}

#[test]
fn a_scalar_literal_modifier_on_a_component_array_is_refused() {
    for (model, shown) in [
        ("Scalar", "p = 3"),
        ("Negative", "p = -3"),
        ("Nested", "z.start = 2"),
        ("Reference", "p = k"),
        ("Arithmetic", "p = 2*k + 1"),
        ("Call", "p = twice(k)"),
        ("NestedRecord", "r.x = k"),
        // weights matches its Real[3] formal and s its scalar one: no argument
        // is vectorized, so the call is scalar.
        ("RankEqual", "k = weighted(weights, s)"),
    ] {
        let error = compile(model)
            .err()
            .unwrap_or_else(|| panic!("{model} is refused"));
        assert!(error.contains("EI038"), "{model}: {error}");
        assert!(error.contains(shown), "{model} names `{shown}`: {error}");
    }
}

#[test]
fn each_and_one_value_per_element_are_accepted() {
    assert_eq!(element_outputs("Each"), vec![3.0, 3.0, 3.0]);
    assert_eq!(element_outputs("Vector"), vec![3.0, 4.0, 5.0]);
    assert!(compile("NestedEach").is_ok(), "z(each start = 2)");
}

#[test]
fn a_scalar_result_function_vectorized_over_an_array_is_distributed() {
    // MLS §12.4.6: twice(ks) is {2, 4, 6}, one value per element, and r.x is
    // 0, so y is the same (OpenModelica agrees).
    assert_eq!(element_outputs("Vectorized"), vec![2.0, 4.0, 6.0]);
    // An array literal's rank is proven by its braces: {1, 2, 3} has rank 1.
    assert_eq!(element_outputs("VectorizedLiteral"), vec![2.0, 4.0, 6.0]);
}

#[test]
fn a_vectorized_call_indexes_only_the_arguments_of_higher_rank_than_their_formal() {
    // weights matches its Real[3] formal, so every element's call takes all of
    // it; scales has rank 1 against a scalar formal, so element k takes
    // scales[k]. Both are time-varying, so nothing is folded beforehand.
    // At t = 0.01: sum(weights) = 6.01 (OpenModelica: 6.0701, 12.1402, 18.2103).
    let outputs = element_outputs("MixedRank");
    for (output, expected) in outputs.iter().zip([6.0701, 12.1402, 18.2103]) {
        assert!((output - expected).abs() < 1e-9, "{outputs:?}");
    }
}

#[test]
fn positional_arguments_bind_to_inherited_inputs_first() {
    // inherited extends base, whose scalar input `scale` comes before its own
    // weights[3] (MLS 3.7 §7.1), so scales binds to `scale` and is vectorized
    // while weights keeps its default: 6 * scales[k] (OpenModelica: 6.06,
    // 12.12, 18.18). Matching scales against weights would call it scalar
    // and refuse a valid modifier.
    let outputs = element_outputs("InheritedInput");
    for (output, expected) in outputs.iter().zip([6.06, 12.12, 18.18]) {
        assert!((output - expected).abs() < 1e-9, "{outputs:?}");
    }
}

#[test]
fn a_function_output_of_a_scalar_type_alias_is_proven_scalar() {
    // `type Number = Real` carries no dimensions, so asNumber(c) is a scalar
    // and a non-each modifier on a[3] is refused (MLS 3.7 §7.2.5).
    let error = compile("AliasScalarOutput").expect_err("AliasScalarOutput is refused");
    assert!(error.contains("EI038"), "{error}");
    assert!(error.contains("k = asNumber(c)"), "{error}");
}

#[test]
fn a_function_output_of_a_dimensioned_type_alias_is_distributed() {
    // `type Vec3 = Real[3]` gives spread(c) the array's dimensions, so element
    // k takes spread(c)[k]: c, 2c, 3c at c = 1.01 (OpenModelica agrees).
    let outputs = element_outputs("AliasArrayOutput");
    for (output, expected) in outputs.iter().zip([1.01, 2.02, 3.03]) {
        assert!((output - expected).abs() < 1e-9, "{outputs:?}");
    }
}

#[test]
fn an_array_alias_formal_consumes_the_whole_argument() {
    let error = compile("AliasArrayInput").expect_err("total(vs) is scalar and needs each");
    assert!(error.contains("EI038"), "{error}");
    assert!(error.contains("k = total(vs)"), "{error}");
}

#[test]
fn vector_products_contract_only_for_ordinary_multiplication() {
    let error = compile("AliasDot").expect_err("the dot product needs each");
    assert!(error.contains("EI038"), "{error}");
    let square = 1.01 * 1.01;
    for (model, factors) in [
        ("AliasEachDot", [14.0; 3]),
        ("AliasPairwise", [1.0, 4.0, 9.0]),
    ] {
        let outputs = element_outputs(model);
        for (output, factor) in outputs.iter().zip(factors) {
            assert!(
                (output - factor * square).abs() < 1e-9,
                "{model}: {outputs:?}"
            );
        }
    }
}

#[test]
fn pointwise_vector_rank_reaches_the_outer_dot_product() {
    let error = compile("NestedDot").expect_err("the outer contraction needs each");
    assert!(error.contains("EI038"), "{error}");
    let outputs = element_outputs("NestedEach");
    for value in &outputs {
        assert!(
            (value - 36.0 * 1.01_f64.powi(3)).abs() < 1e-9,
            "{outputs:?}"
        );
    }
}

#[test]
fn a_scalar_overload_on_vector_operands_needs_each() {
    let error = compile("ScalarOverload").expect_err("the declared output is scalar");
    assert!(error.contains("EI038"), "{error}");
}

#[test]
fn matrix_vector_modifiers_select_the_complete_product() {
    for (model, expected) in [
        ("MatrixIdentity", [1.01, 2.01, 3.01]),
        ("MatrixLiteral", [1.01, 4.02, 9.03]),
        ("RightMatrix", [1.01, 4.02, 9.03]),
        ("MatrixTranspose", [1.01, 4.02, 9.03]),
        ("MatrixFill", [1.01, 2.02, 3.03]),
        ("MatrixSlice", [1.01, 4.02, 9.03]),
        ("MatrixComprehension", [1.01, 4.02, 9.03]),
    ] {
        let outputs = element_outputs(model);
        for (actual, expected) in outputs.iter().zip(expected) {
            assert!((actual - expected).abs() < 1e-9, "{model}: {outputs:?}");
        }
    }
}

#[test]
fn row_and_vector_selections_contract_to_a_scalar() {
    for model in ["RowDot", "VectorIndexDot"] {
        let error = compile(model).expect_err("the selected vectors contract to a scalar");
        assert!(error.contains("EI038"), "{model}: {error}");
    }
}

#[test]
fn both_comprehension_spellings_contract_to_the_same_scalar() {
    for model in ["BraceDot", "ArrayDot"] {
        let error = compile(model).expect_err("a scalar contraction needs each");
        assert!(error.contains("EI038"), "{model}: {error}");
    }
    let expected = 1.01_f64.powi(2) + 2.01_f64.powi(2) + 3.01_f64.powi(2);
    for model in ["EachBraceDot", "EachArrayDot"] {
        for value in element_outputs(model) {
            assert!((value - expected).abs() < 1e-9, "{model}: {value}");
        }
    }
}
