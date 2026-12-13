//! MLS §7.2.5: without `each`, a modifier on a component array gives one value
//! per element, so its value is an array with the component's dimensions.
//! A scalar literal has none of them: `Leaf a[3](p = 3)` is refused (EI038),
//! where it used to be broadcast as if `each` had been written. `each p = 3`
//! and `p = {3, 4, 5}` are unaffected (#1005).
//!
//! Only a literal is decided here, because its shape is known from the text
//! alone; a scalar-valued expression or reference needs shape inference.

use rumoca_core::OpUnary;
use rumoca_ir_ast as ast;

use crate::errors::{InstantiateError, InstantiateResult};

/// Refuse a non-`each` modifier of `comp` (a component array named `name`)
/// whose value, or a nested value without its own `each`, is a scalar literal.
pub(super) fn refuse_non_array_literal_modifiers(
    name: &str,
    comp: &ast::Component,
) -> InstantiateResult<()> {
    for (target, value) in &comp.modifications {
        if comp.each_modifications.contains(target) {
            continue;
        }
        if let Some((target, literal)) = scalar_literal_value(target, value) {
            return Err(Box::new(InstantiateError::NonArrayModifierOnArray {
                component: name.to_string(),
                target,
                value: literal.to_string(),
                span: literal.span(),
            }));
        }
    }
    Ok(())
}

/// The first scalar literal `value` gives `target`, looking into a nested
/// class modification's arguments that are not marked `each`.
fn scalar_literal_value<'a>(
    target: &str,
    value: &'a ast::Expression,
) -> Option<(String, &'a ast::Expression)> {
    match value {
        ast::Expression::ClassModification {
            modifications,
            each_flags,
            ..
        } => modifications
            .iter()
            .enumerate()
            .filter(|(index, _)| !each_flags.get(*index).copied().unwrap_or(false))
            .find_map(|(_, argument)| match argument {
                ast::Expression::Modification {
                    target: inner,
                    value,
                    ..
                } => scalar_literal_value(&format!("{target}.{inner}"), value),
                nested @ ast::Expression::ClassModification { target: inner, .. } => {
                    scalar_literal_value(&format!("{target}.{inner}"), nested)
                }
                _ => None,
            }),
        _ if is_scalar_literal(value) => Some((target.to_string(), value)),
        _ => None,
    }
}

/// A number, string or Boolean literal, possibly signed.
fn is_scalar_literal(value: &ast::Expression) -> bool {
    match value {
        ast::Expression::Terminal { terminal_type, .. } => matches!(
            terminal_type,
            ast::TerminalType::UnsignedReal
                | ast::TerminalType::UnsignedInteger
                | ast::TerminalType::String
                | ast::TerminalType::Bool
        ),
        ast::Expression::Unary {
            op: OpUnary::Minus | OpUnary::Plus,
            rhs,
            ..
        } => is_scalar_literal(rhs),
        ast::Expression::Parenthesized { inner, .. } => is_scalar_literal(inner),
        _ => false,
    }
}
