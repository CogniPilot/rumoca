use super::*;

pub(super) fn extract_modification_target(expr: &ast::Expression) -> Option<String> {
    match expr {
        ast::Expression::Modification { target, .. }
        | ast::Expression::ClassModification { target, .. } => {
            target.parts.first().map(|p| p.ident.text.to_string())
        }
        // For named arguments like `x = value`, extract the name
        ast::Expression::NamedArgument { name, .. } => Some(name.text.to_string()),
        _ => None,
    }
}

pub(super) fn extract_extend_modification_target(
    extend: &ast::Extend,
    expr: &ast::Expression,
) -> Option<String> {
    if let ast::Expression::NamedArgument { name, .. } = expr {
        return Some(name.text.to_string());
    }
    extend_relative_component_target(extend, expr.modification_target()?)
}

pub(super) fn extend_relative_component_target(
    extend: &ast::Extend,
    target: &ast::ComponentReference,
) -> Option<String> {
    let target_parts = target
        .parts
        .iter()
        .map(|part| part.ident.text.as_ref())
        .collect::<Vec<_>>();
    let first = target_parts.first()?.to_string();
    let base_parts = extend
        .base_name
        .name
        .iter()
        .map(|token| token.text.to_string())
        .collect::<Vec<_>>();
    let base_part_refs = base_parts.iter().map(String::as_str).collect::<Vec<_>>();

    if let Some(next_idx) = target_parts
        .windows(base_part_refs.len())
        .position(|window| window == base_part_refs.as_slice())
        .map(|idx| idx + base_part_refs.len())
        && next_idx < target_parts.len()
    {
        return Some(target_parts[next_idx].to_string());
    }

    if let Some(base_leaf) = base_part_refs.last()
        && let Some(next_idx) = target_parts
            .iter()
            .position(|part| part == base_leaf)
            .map(|idx| idx + 1)
        && next_idx < target_parts.len()
    {
        return Some(target_parts[next_idx].to_string());
    }

    Some(first)
}

/// Extract the value from a modification expression.
///
/// MLS §7.2: Modifications can override component bindings.
/// Handles forms like:
/// - `extends Foo(n=2)` -> returns Literal(2)
/// - `extends Foo(final n=2)` -> returns Literal(2)
/// - `SomeType x(start=0)` -> returns Literal(0)
///
/// Returns None if no value can be extracted.
pub(super) fn extract_modification_value(expr: &ast::Expression) -> Option<ast::Expression> {
    let value = match expr {
        ast::Expression::Modification { value, .. } => Some(value),
        ast::Expression::NamedArgument { value, .. } => Some(value),
        // `x(...) = e`: the binding; the nested part merges separately.
        ast::Expression::Binary {
            op: rumoca_core::OpBinary::Assign,
            lhs,
            rhs,
            ..
        } if matches!(lhs.as_ref(), ast::Expression::ClassModification { .. }) => Some(rhs),
        _ => None,
    }?;

    // Don't return Empty values
    if matches!(value.as_ref(), ast::Expression::Empty { .. }) {
        None
    } else {
        Some(value.as_ref().clone())
    }
}

/// The value an extends modification gives the component it names, with the
/// component's name and whether the value makes it `final`: `x = e`,
/// `x(...) = e` (MLS §7.2), and a redeclaration's value, `redeclare R2 r =
/// R2(a = 7)` (§7.3). Nested class modifications are merged separately.
///
/// Both extends passes ask this: the merge of a base's own components and the
/// later pass over components inherited from further up.
pub(super) fn extends_modification_value(
    modification: &ast::ExtendModification,
    extend: &ast::Extend,
) -> Option<(String, ast::Expression, bool)> {
    let target_name = extract_extend_modification_target(extend, &modification.expr)?;
    let value = if modification.redeclare {
        redeclared_value(&modification.expr)?
    } else {
        extract_modification_value(&modification.expr)?
    };
    if matches!(value, ast::Expression::ClassModification { .. }) {
        return None;
    }
    // A redeclaration's `final` is the new declaration's, which the
    // redeclaration step gives it (§7.2.6); marking the value final here
    // would make the redeclaration meet a final element.
    let final_ = modification.final_ && !modification.redeclare;
    Some((target_name, value, final_))
}

/// The value a component redeclaration writes for its new declaration.
fn redeclared_value(expr: &ast::Expression) -> Option<ast::Expression> {
    let ast::Expression::Modification { value, .. } = expr else {
        return None;
    };
    let ast::Expression::ClassModification { binding, .. } = value.as_ref() else {
        return None;
    };
    binding.as_deref().cloned()
}

/// Extract the new type from a redeclaration modification.
///
/// Redeclarations can have forms like:
/// - `redeclare model M = NewM` -> returns "NewM"
/// - `redeclare Real x` -> returns "Real"
/// - `redeclare type T = Integer` -> returns "Integer"
/// - `redeclare TransientData.CellData cellData` -> returns "TransientData.CellData"
///
/// Returns None if the new type cannot be determined from the expression.
pub(super) fn extract_redeclare_type(expr: &ast::Expression) -> Option<String> {
    match expr {
        // Type assignment: `redeclare model M = NewM` or `redeclare type T = Integer`
        // Also handles: `redeclare TransientData.CellData cellData` where value is ClassModification
        ast::Expression::Modification { value, .. } => {
            // The value might be a component reference to the new type
            if let ast::Expression::ComponentReference(comp_ref) = value.as_ref() {
                return Some(comp_ref.to_string());
            }
            // Or it might be a class modification with the type as target
            // This handles: `Modification { target: cellData, value: ClassModification { target: TypeName, ... } }`
            if let ast::Expression::ClassModification { target, .. } = value.as_ref() {
                return Some(target.to_string());
            }
            None
        }
        // Class modification with type: might have type info in the modification
        ast::Expression::ClassModification { target, .. } => {
            // For class modifications like `redeclare Real x(...)`, the target itself is the type
            // This is a simplified extraction; full parsing would need access to component decl
            Some(target.to_string())
        }
        // Named argument: `redeclare type T = Integer` where value is the new type
        ast::Expression::NamedArgument { value, .. } => {
            if let ast::Expression::ComponentReference(comp_ref) = value.as_ref() {
                return Some(comp_ref.to_string());
            }
            None
        }
        _ => None,
    }
}
