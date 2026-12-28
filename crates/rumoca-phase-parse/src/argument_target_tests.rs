//! Every modification argument names the element it modifies (MLS 3.7
//! section 7.2), and an argument list with one that names none is refused.

use crate::expressions::refuse_untargeted_arguments;
use crate::parse_to_ast;
use rumoca_ir_ast::Expression;

const SOURCE: &str = "model M\n  Real value = 2;\n  H h(a = 1);\nend M;\n";

/// The binding `2` (no target) and the argument `a = 1` (target `a`).
fn binding_and_argument() -> (Expression, Expression) {
    let ast = parse_to_ast(SOURCE, "M.mo").expect("the model parses");
    let model = &ast.classes["M"];
    let binding = model.components["value"]
        .binding
        .clone()
        .expect("value has a binding");
    let argument = model.components["h"].source_modifications[0].clone();
    (binding, argument)
}

#[test]
fn an_argument_that_names_no_element_is_refused() {
    let (binding, argument) = binding_and_argument();
    let error = refuse_untargeted_arguments(&[argument, binding])
        .expect_err("the literal names no element");
    assert!(
        error.to_string().contains("names no element it modifies"),
        "{error}"
    );
}

#[test]
fn named_arguments_and_the_empty_argument_are_kept() {
    let (binding, argument) = binding_and_argument();
    let empty = Expression::Empty {
        span: binding.span(),
    };
    refuse_untargeted_arguments(&[argument, empty]).expect("each names its element or is empty");
}
