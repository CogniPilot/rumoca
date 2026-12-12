//! A class redeclaration written one or more component levels up
//! (`o(c(redeclare model Load = Resistor(R = 5)))`) reaches the class it
//! redeclares, as a single level does (MLS §7.2, §7.3). It was silently
//! dropped: the child's class was selected from its own declaration only.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const SOURCE: &str = include_str!("nested_class_redeclare.mo");

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(&format!("Q.{model}"))
        .compile_str(SOURCE, "Q.mo")
        .map_err(|error| format!("{error:#}"))
}

/// The value of `name` at t = 1.
fn at_one(model: &str, name: &str) -> f64 {
    let compiled = compile(model).unwrap_or_else(|error| panic!("{model}: {error}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model}: {error:#}"));
    let column = result
        .names
        .iter()
        .position(|column| column == name)
        .unwrap_or_else(|| panic!("{model}: no column {name} in {:?}", result.names));
    *result.data[column].last().expect("a sample")
}

fn refused(model: &str, message: &str) {
    let error = compile(model).expect_err(model);
    assert!(error.contains(message), "{model}: {error}");
}

#[test]
fn a_nested_class_redeclaration_reaches_its_declaration() {
    // One level, the reference, and the same written one and two levels up.
    assert_eq!(at_one("Single", "c.load.v"), 5.0);
    assert_eq!(at_one("Nested", "o.c.load.v"), 5.0);
    assert_eq!(at_one("TwoLevels", "t.b.c.load.v"), 5.0);
}

/// MLS §7.2.4: the outer redeclaration replaces the inner one, class and
/// modifiers both (Resistor with R = 5, not Doubler with R = 3).
#[test]
fn the_outer_nested_redeclaration_replaces_the_inner_one() {
    assert_eq!(at_one("OuterWins", "w.c.load.v"), 5.0);
}

/// MLS §7.2.6: an inner final redeclaration refuses the outer one by name.
#[test]
fn an_inner_final_redeclaration_refuses_the_outer_one() {
    refused(
        "FinalRefused",
        "cannot redeclare `Load`: element is declared final",
    );
}

/// A nested class replacement without `redeclare` is refused as at one level,
/// not dropped.
#[test]
fn a_nested_class_replacement_without_redeclare_is_refused() {
    for model in ["UnmarkedSingle", "UnmarkedNested"] {
        refused(
            model,
            "changing a class or package requires the `redeclare` keyword",
        );
    }
}

/// A value modifier beside the nested redeclaration still applies.
#[test]
fn a_nested_value_modifier_beside_the_redeclaration_applies() {
    assert_eq!(at_one("WithValue", "o.c.y"), 7.0);
    assert_eq!(at_one("WithValue", "o.c.load.v"), 5.0);
}

/// The component modifier written beside the class redeclaration
/// (`load(R = 7)` next to `redeclare model Load = Resistor(R = 5)`) is the
/// outer one and wins, once: the class modifier is not applied a second time
/// through the modification environment.
#[test]
fn a_component_modifier_beside_a_nested_redeclaration_wins() {
    assert_eq!(at_one("ComponentOverClassSingle", "c.load.v"), 7.0);
    assert_eq!(at_one("ComponentOverClass", "o.c.load.v"), 7.0);
}
