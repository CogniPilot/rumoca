//! MLS 4.4.4: a package constant's binding is an expression of its declared
//! type. A package constant is not an instance component, so its binding is
//! type checked when the model reads it, in its own package's scope, and a
//! binding its type does not admit is refused at the binding.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

fn package(bindings: &str, model: &str) -> String {
    format!(
        "package Q
  package L
{bindings}
  end L;
  model M
{model}
  end M;
end Q;
"
    )
}

fn refusal(source: &str) -> String {
    let error = Compiler::new()
        .model("Q.M")
        .compile_str(source, "Q.mo")
        .expect_err("a binding its declared type does not admit is refused");
    format!("{error:?}")
}

/// The line (1-based) of `needle` in `source`, for checking that a refusal
/// points at the binding inside the package, not at the model's use.
fn line_of(source: &str, needle: &str) -> usize {
    source
        .lines()
        .position(|line| line.contains(needle))
        .map(|index| index + 1)
        .unwrap_or_else(|| panic!("`{needle}` not in source"))
}

fn assert_refused_at(source: &str, binding: &str, message: &str) {
    let rendered = refusal(source);
    assert!(rendered.contains("ET002"), "{rendered}");
    assert!(rendered.contains(message), "{rendered}");
    let line = line_of(source, binding);
    assert!(
        rendered.contains(&format!("Q.mo:{line}:")),
        "the refusal points at the binding on line {line}: {rendered}"
    );
}

#[test]
fn a_unary_plus_or_minus_over_a_boolean_package_constant_is_refused() {
    for binding in ["constant Boolean b = +t;", "constant Boolean b = -t;"] {
        let source = package(
            &format!("    constant Boolean t = true;\n    {binding}"),
            "    Boolean x = L.b;",
        );
        assert_refused_at(
            &source,
            binding,
            "expects Real or Integer operand(s), found `Boolean`",
        );
    }
}

#[test]
fn a_package_constant_binding_of_the_wrong_type_is_refused_at_the_binding() {
    let source = package("    constant Real r = true;", "    Real x = L.r;");
    assert_refused_at(&source, "constant Real r = true;", "type mismatch");
    let source = package(
        "    constant Boolean t = true;\n    constant Real s = t + 1;",
        "    Real x = L.s;",
    );
    assert_refused_at(&source, "constant Real s = t + 1;", "found `Boolean`");
}

/// The binding of a constant reached only through another constant's
/// binding is checked too.
#[test]
fn a_constant_reached_through_another_constant_is_checked() {
    let source = "package Q
  package A
    constant Boolean t = true;
    constant Boolean b = +t;
  end A;
  package L
    constant Boolean c = A.b;
  end L;
  model M
    Boolean x = L.c;
  end M;
end Q;
";
    assert_refused_at(source, "constant Boolean b = +t;", "found `Boolean`");
}

/// A package constant the model never reads is not checked on its behalf.
#[test]
fn an_unread_package_constant_is_not_checked() {
    let source = package(
        "    constant Boolean t = true;\n    constant Boolean b = +t;\n    constant Real a = 2;",
        "    Real x = L.a;",
    );
    Compiler::new()
        .model("Q.M")
        .compile_str(&source, "Q.mo")
        .unwrap_or_else(|error| panic!("an unread constant does not refuse the model: {error:#}"));
}

#[test]
fn well_typed_package_constants_still_resolve() {
    for (bindings, read, expected) in [
        ("    constant Real a = 2;", "L.a", 2.0),
        (
            "    constant Real a = 2;\n    constant Real b = a + 1;",
            "L.b",
            3.0,
        ),
        (
            "    constant Integer n = 3;\n    constant Real c = 2 * n;",
            "L.c",
            6.0,
        ),
        (
            "    constant Boolean t = true;\n    constant Real d = if t then 1 else 0;",
            "L.d",
            1.0,
        ),
    ] {
        let source = package(bindings, &format!("    Real x = {read};"));
        let compiled = Compiler::new()
            .model("Q.M")
            .compile_str(&source, "Q.mo")
            .unwrap_or_else(|error| panic!("{bindings}: {error:#}"));
        let result = simulate_dae(
            &compiled.dae,
            &SimOptions {
                t_end: 0.1,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{bindings}: {error:#}"));
        let column = result
            .names
            .iter()
            .position(|name| name == "x")
            .expect("column x");
        let found = *result.data[column].last().expect("a sample");
        assert!(
            (found - expected).abs() < 1.0e-12,
            "{bindings}: x = {found}"
        );
    }
}

fn final_x(source: &str) -> f64 {
    let compiled = Compiler::new()
        .model("Q.M")
        .compile_str(source, "Q.mo")
        .unwrap_or_else(|error| panic!("{source}\n{error:#}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{source}\n{error:#}"));
    let column = result
        .names
        .iter()
        .position(|name| name == "x")
        .expect("column x");
    *result.data[column].last().expect("a sample")
}

/// A constant is reachable through any class path, not only a package's.
#[test]
fn a_constant_read_through_a_model_block_or_record_is_checked() {
    for kind in ["model", "block", "record"] {
        let source = format!(
            "package Q
  {kind} C
    constant Real c = true;
  end C;
  model M
    Real x = C.c;
  end M;
end Q;
"
        );
        assert_refused_at(&source, "constant Real c = true;", "type mismatch");
        let source = source.replace("constant Real c = true;", "constant Real c = 4;");
        assert_eq!(final_x(&source), 4.0, "{kind}");
    }
}

/// `extends P(c = v)` replaces the binding; the replacement is checked in
/// the extending class's scope, and a well-typed one is the value read.
#[test]
fn a_modified_constant_checks_the_effective_binding() {
    let source = |value: &str| {
        format!(
            "package Q
  package P
    constant Real c = 1;
  end P;
  package E
    constant Boolean t = true;
    extends P(c = {value});
  end E;
  model M
    Real x = E.c;
  end M;
end Q;
"
        )
    };
    assert_refused_at(&source("t"), "extends P(c = t);", "type mismatch");
    assert_eq!(final_x(&source("2")), 2.0);
}

/// A constant read through a replaceable package that a model redeclares.
#[test]
fn a_constant_read_through_a_redeclared_package_resolves() {
    let source = "package Q
  package P
    constant Real c = 1;
  end P;
  package E
    extends P(c = 5);
  end E;
  model Base
    replaceable package Medium = P;
    Real x = Medium.c;
  end Base;
  model M
    extends Base(redeclare package Medium = E);
  end M;
end Q;
";
    assert_eq!(final_x(source), 5.0);
}

/// A constant declared without a binding (a partial package) is not an
/// error here; the binding an extending class supplies is the one checked.
#[test]
fn a_constant_without_a_binding_is_not_refused() {
    let source = |value: &str| {
        format!(
            "package Q
  partial package P
    constant Real c;
  end P;
  package E
    extends P(c = {value});
  end E;
  model M
    Real x = E.c;
  end M;
end Q;
"
        )
    };
    assert_eq!(final_x(&source("3")), 3.0);
    assert_refused_at(&source("true"), "extends P(c = true);", "type mismatch");
}

#[test]
fn array_and_record_constants_are_checked_against_their_declared_type() {
    let array = package("    constant Real v[2] = {1, 2};", "    Real x = L.v[2];");
    assert_eq!(final_x(&array), 2.0);
    let array = package(
        "    constant Real v[2] = {true, false};",
        "    Real x = L.v[2];",
    );
    assert_refused_at(
        &array,
        "constant Real v[2] = {true, false};",
        "type mismatch",
    );
    let record = "package Q
  record R
    Real a;
  end R;
  package L
    constant R r = R(a = 7);
  end L;
  model M
    Real x = L.r.a;
  end M;
end Q;
";
    assert_eq!(final_x(record), 7.0);
}

/// An ill-typed modification reached only through a redeclared package is
/// still refused, today by DAE construction at the read: the type check
/// follows the class path as written (`Medium` = `P`), not the redeclared
/// package.
#[test]
fn an_ill_typed_constant_through_a_redeclared_package_is_refused() {
    let source = "package Q
  package P
    constant Real c = 1;
  end P;
  package E
    extends P(c = true);
  end E;
  model Base
    replaceable package Medium = P;
    Real x = Medium.c;
  end Base;
  model M
    extends Base(redeclare package Medium = E);
  end M;
end Q;
";
    let rendered = refusal(source);
    assert!(
        rendered.contains("ED020") && rendered.contains("found Boolean"),
        "{rendered}"
    );
}

/// A field read (`L.r.a`) checks the record constant it reads through
/// (`L.r`), and so does a whole-record read.
#[test]
fn a_record_constant_read_by_field_or_whole_is_checked() {
    let source = |read: &str| {
        format!(
            "package Q
  record R
    Real a;
  end R;
  package L
    constant Boolean t = true;
    constant R r = R(a = t + 1);
  end L;
  model M
    {read}
  end M;
end Q;
"
        )
    };
    for read in ["Real x = L.r.a;", "R y = L.r;"] {
        assert_refused_at(
            &source(read),
            "constant R r = R(a = t + 1);",
            "found `Boolean`",
        );
    }
}

/// A constant read only from a function the model calls is checked: from an
/// input's default, a protected constant, or the algorithm.
#[test]
fn a_constant_read_from_a_called_function_is_checked() {
    for (declarations, body) in [
        ("    input Real u = L.c;\n    output Real y;", "y := u;"),
        (
            "    input Real u;\n    output Real y;\n  protected\n    constant Real k = L.c;",
            "y := u + k;",
        ),
        ("    input Real u;\n    output Real y;", "y := u + L.c;"),
    ] {
        let source = format!(
            "package Q
  package L
    constant Boolean t = true;
    constant Real c = t + 1;
  end L;
  function f
{declarations}
  algorithm
    {body}
  end f;
  model M
    Real x = f(1);
  end M;
end Q;
"
        );
        assert_refused_at(&source, "constant Real c = t + 1;", "found `Boolean`");
    }
}

/// A model nested in a package reads the package's constant unqualified.
#[test]
fn an_enclosing_package_constant_read_unqualified_is_checked() {
    let source = "package Q
  constant Boolean t = true;
  constant Real k = t + 1;
  model M
    Real x = k;
  end M;
end Q;
";
    assert_refused_at(source, "constant Real k = t + 1;", "found `Boolean`");
}

/// A record constant bound to another package's constant and read by field
/// from a constant binding (MoistAir's `MMX = {steam.MM, dryair.MM}`, with
/// `steam = SingleGasesData.H2O`) resolves its members, although no component
/// of the model has the record type: the member check knows the record.
#[test]
fn a_record_constant_read_by_field_in_a_binding_knows_its_members() {
    let source = "package Q
  record DataRecord
    String name;
    Real MM;
  end DataRecord;
  package SingleGasesData
    constant DataRecord H2O(name = \"H2O\", MM = 0.01801528);
    constant DataRecord Air(name = \"Air\", MM = 0.0289651159);
  end SingleGasesData;
  package Medium
    constant Integer Air = 2;
    constant DataRecord steam = SingleGasesData.H2O;
    constant DataRecord dryair = SingleGasesData.Air;
    constant Real MMX[2] = {steam.MM, dryair.MM};
  end Medium;
  model M
    Real x = Medium.MMX[Medium.Air];
  end M;
end Q;
";
    assert_eq!(final_x(source), 0.0289651159);
}
