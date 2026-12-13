//! MLS §7.2.5: without `each`, a modifier on a component array must be an
//! array with the component's dimensions. A scalar literal is refused (EI038)
//! instead of being broadcast as if `each` had been written (#1005). Every
//! verdict below is also OpenModelica's (a96aa1a): it refuses the scalar
//! forms with "Non-array modification ... possibly due to missing 'each'".

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"package E
  model Leaf
    parameter Real p = 1;
    Real z(start = 0);
    output Real y = p;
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
