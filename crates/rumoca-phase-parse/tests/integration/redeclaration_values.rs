//! A redeclaration is a whole component clause (MLS 3.7 §7.3), so the value it
//! writes, `redeclare R2 r = R2(a = 7)`, is the new declaration's value. The
//! parser keeps it apart from the modifier's arguments: every argument names
//! the element it modifies, the value names none.

use rumoca_ir_ast::Expression;

const SOURCE: &str = "model T\n  H h(redeclare R2 r = R2(a = 7), redeclare R2 s(a = 3));\nend T;\n";

fn redeclared(name: &str) -> Expression {
    let ast = rumoca_phase_parse::parse_to_ast(SOURCE, "T.mo").expect("the model parses");
    let component = ast.classes["T"].components["h"].clone();
    let Some(Expression::Modification { value, .. }) =
        component.source_modifications.into_iter().find(|argument| {
            argument
                .modification_target()
                .is_some_and(|t| t.to_string() == name)
        })
    else {
        panic!("h redeclares {name}");
    };
    (*value).clone()
}

#[test]
fn a_redeclaration_keeps_its_value_apart_from_its_arguments() {
    let Expression::ClassModification {
        target,
        modifications,
        binding,
        ..
    } = redeclared("r")
    else {
        panic!("the redeclaration names its new type");
    };
    assert_eq!(target.to_string(), "R2");
    assert!(modifications.is_empty(), "{modifications:?}");
    let value = binding.expect("the redeclaration's value");
    assert_eq!(value.to_string(), "R2(a = 7)");
}

#[test]
fn a_redeclaration_with_a_modifier_has_no_value() {
    let Expression::ClassModification {
        modifications,
        binding,
        ..
    } = redeclared("s")
    else {
        panic!("the redeclaration names its new type");
    };
    assert!(binding.is_none());
    assert!(
        modifications
            .iter()
            .all(|argument| argument.modification_target().is_some()),
        "{modifications:?}"
    );
}
