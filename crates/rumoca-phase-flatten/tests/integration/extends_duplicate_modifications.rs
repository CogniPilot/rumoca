//! MLS 3.7 §7.2, §7.3: an extends clause or a short class definition that
//! redeclares an element and modifies it again in another argument is refused
//! at parse time; the redeclaration carries its own modifiers instead.
//! Arguments that modify different attributes of one element stay legal.

const PREAMBLE: &str = r#"
package E
  model One
    parameter Real k = 1;
  end One;
  model Two
    extends One(k = 2);
    parameter Real tag = 2;
  end Two;
  model Base
    replaceable One c;
    Real x(start = 0);
    parameter Real p = 1;
  end Base;
  model A
    extends Base;
  end A;
"#;

/// Parses `model` after the preamble; the error is the parser's message.
fn parse(model: &str) -> Result<(), String> {
    let source = format!("{PREAMBLE}  {model}\nend E;\n");
    rumoca_phase_parse::parse_to_ast(&source, "extends_duplicate_modifications.mo")
        .map(|_| ())
        .map_err(|error| format!("{error:#}"))
}

#[test]
fn an_element_redeclared_and_modified_again_in_one_clause_is_refused() {
    for model in [
        "model Inherited extends A(redeclare Two c, c(k = 9)); end Inherited;",
        "model Declared extends Base(redeclare Two c, c(k = 9)); end Declared;",
        "model Short = Base(redeclare Two c, c(k = 9));",
        "model Component A a(redeclare Two c, c(k = 9)); end Component;",
        "model Dotted extends A(c.k = 9, redeclare Two c); end Dotted;",
        "model Twice extends A(redeclare Two c, redeclare One c); end Twice;",
    ] {
        let error = parse(model).expect_err(model);
        assert!(
            error.contains("duplicate modification of element 'c'"),
            "{model}: {error}"
        );
    }
}

#[test]
fn modifiers_written_in_the_redeclaration_itself_are_one_modification() {
    parse("model Inside extends A(redeclare Two c(k = 9)); end Inside;")
        .expect("the redeclaration carries its own modifiers");
}

/// MLS 3.7 §7.2: each argument names a different attribute of `x` or `p`,
/// so none of them modifies an element twice.
#[test]
fn different_attributes_of_one_element_are_not_refused() {
    for model in [
        "model Attributes extends Base(x(start = 1), x(fixed = true)); end Attributes;",
        "model Dotted extends Base(x.start = 1, x.fixed = true); end Dotted;",
        "model ValueAndUnit extends Base(p = 2, p(unit = \"V\")); end ValueAndUnit;",
        "model Short = Base(x(start = 1), x(fixed = true));",
    ] {
        parse(model).unwrap_or_else(|error| panic!("{model}: {error}"));
    }
}
