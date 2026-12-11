//! MLS 3.7 §3.5: a unary minus over a constant expression is a constant
//! expression. A package constant whose array element negates a compound
//! operand (`-a/2`, which reads `-(a/2)`, or `-(a + b)`) resolves like one
//! that negates a plain reference, and a unary plus over a constant resolves
//! to its operand.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

fn final_x(element: &str) -> f64 {
    let source = format!(
        "package Q
  package L
    constant Real a = 2;
    constant Real b = 3;
    constant Real r[1, 2] = {{{{{element}, 1}}}};
  end L;
  model M
    Real x = L.r[1, 1];
  end M;
end Q;
"
    );
    let compiled = Compiler::new()
        .model("Q.M")
        .compile_str(&source, "Q.mo")
        .unwrap_or_else(|error| panic!("compile with element {element}: {error:#}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("simulate with element {element}: {error:#}"));
    let index = result
        .names
        .iter()
        .position(|column| column == "x")
        .unwrap_or_else(|| panic!("no column x in {:?}", result.names));
    *result.data[index].last().expect("a final sample")
}

#[test]
fn a_negated_compound_element_of_a_package_constant_resolves() {
    for (element, expected) in [
        ("-a/2", -1.0),
        ("-(a + b)", -5.0),
        ("-2*a", -4.0),
        ("-(-a)", 2.0),
        ("-a", -2.0),
        ("0 - a/2", -1.0),
    ] {
        let found = final_x(element);
        assert!(
            (found - expected).abs() < 1.0e-12,
            "{element}: x = {found}, expected {expected}"
        );
    }
}

/// Unary plus over a constant operand is the operand (MLS 3.7 §3.4), so a
/// package constant whose element carries one resolves too.
#[test]
fn a_unary_plus_element_of_a_package_constant_resolves() {
    for (element, expected) in [("+a", 2.0), ("+a/2", 1.0), ("+(a + 1)", 3.0), ("+2.5", 2.5)] {
        let found = final_x(element);
        assert!(
            (found - expected).abs() < 1.0e-12,
            "{element}: x = {found}, expected {expected}"
        );
    }
}
