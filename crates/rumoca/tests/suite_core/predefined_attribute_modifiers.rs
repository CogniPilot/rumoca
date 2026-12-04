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

#[test]
fn a_modification_of_an_attribute_of_real_is_refused_by_its_element() {
    let error = Compiler::new()
        .model("B")
        .compile_str(
            "model B\n  Real x(start(y = 1));\nequation\n  x = time;\nend B;\n",
            "B.mo",
        )
        .err()
        .map(|error| format!("{error:?}"))
        .expect("B must be refused");
    assert!(
        error.contains("Modified element start.y not found in class Real"),
        "{error}"
    );
    assert!(!error.contains("missing structured identity"), "{error}");
}

#[test]
fn a_modification_of_an_attribute_of_an_enumeration_is_refused_by_its_element() {
    let error = Compiler::new()
        .model("E")
        .compile_str(
            "model E\n  type Color = enumeration(red, green);\n  Color c(start(y = 1));\nequation\n  c = Color.red;\nend E;\n",
            "E.mo",
        )
        .err()
        .map(|error| format!("{error:?}"))
        .expect("E must be refused");
    assert!(
        error.contains("Modified element start.y not found in class Color"),
        "{error}"
    );
    assert!(!error.contains("missing structured identity"), "{error}");
}

#[test]
fn a_modifier_naming_no_attribute_of_an_enumeration_is_refused() {
    assert_unknown_modifier(
        "model C\n  type Color = enumeration(red, green);\n  Color c(foo = 1);\nequation\n  c = Color.red;\nend C;\n",
        "C",
        "foo",
    );
}
