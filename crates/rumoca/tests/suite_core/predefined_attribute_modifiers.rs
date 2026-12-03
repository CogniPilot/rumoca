//! A modifier of a predefined type that names no attribute of it is refused
//! by name where the component is typechecked (MLS 3.7 §4.9), the one place
//! that checks it; OpenModelica refuses the same models.

use rumoca::Compiler;

#[track_caller]
fn assert_unknown_modifier(source: &str, model: &str, name: &str) {
    let error = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .err()
        .map(|error| format!("{error:?}"))
        .unwrap_or_else(|| panic!("{model} must be refused"));
    assert!(
        error.contains(&format!("unknown modifier `{name}`")),
        "{model}: {error}"
    );
}

#[test]
fn a_modifier_naming_no_attribute_of_real_is_refused() {
    assert_unknown_modifier(
        "model A\n  Real x(foo = 1);\nequation\n  x = time;\nend A;\n",
        "A",
        "foo",
    );
    assert_unknown_modifier(
        "model C\n  Real x(start = 1, shape = 3);\nequation\n  x = time;\nend C;\n",
        "C",
        "shape",
    );
}
