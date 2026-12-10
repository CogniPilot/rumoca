//! MLS §4.6: a short class definition `class A = B(m)` introduces no lexical
//! scope for its modifiers `m`; a name in them is the one visible where `A`
//! is defined. A component `A a;` declared beside `A` therefore reads `m`
//! exactly as it would read `B a(m)`: in the enclosing instance, below the
//! component's own modifiers. Carrying `m` on the declaration gives it that
//! scope, the way the constraining clause's modifiers are carried (§7.3.2).

use super::{merge_constrained, refuse_constrained};
use crate::errors::{InstantiateError, InstantiateResult};
use rumoca_ir_ast as ast;

/// Apply the modifiers of the short class chain that is `comp`'s type to
/// `comp` itself, each level below the declaration and the levels above it.
pub(super) fn adopt_short_class_modifiers(
    tree: &ast::ClassTree,
    comp: &mut ast::Component,
) -> InstantiateResult<()> {
    let mut class = comp
        .type_def_id
        .and_then(|def_id| tree.get_class_by_def_id(def_id));
    while let Some(short) = class.filter(|class| reads_modifiers_where_defined(tree, class)) {
        let [base] = short.extends.as_slice() else {
            return Ok(());
        };
        adopt_level(tree, comp, short, base)?;
        class = base
            .base_def_id
            .and_then(|def_id| tree.get_class_by_def_id(def_id));
    }
    Ok(())
}

/// A short class (one base, no elements of its own) of a structured class
/// whose element values are written in its enclosing class. A replaceable
/// short class may be redeclared for an instance, which replaces its
/// modifiers too, so it keeps the class-level path; so does a type alias of
/// a predefined type, whose attributes stay on the type, and a short array
/// class, whose modifiers apply per element.
fn reads_modifiers_where_defined(tree: &ast::ClassTree, class: &ast::ClassDef) -> bool {
    class.reads_modifiers_in_enclosing_class()
        && !class.is_replaceable
        && class.extends.len() == 1
        && class.components.is_empty()
        && class.array_subscripts.is_empty()
        && !super::is_effectively_primitive_transitive(tree, class)
}

fn adopt_level(
    tree: &ast::ClassTree,
    comp: &mut ast::Component,
    short: &ast::ClassDef,
    base: &ast::Extend,
) -> InstantiateResult<()> {
    // The class's arguments, derived the way a declaration's are.
    let mut written = comp.clone();
    written.modifications.clear();
    written.each_modifications.clear();
    written.final_attributes.clear();
    for modification in base.modifications.iter().filter(|m| !m.redeclare) {
        written
            .derive_modification(
                &modification.expr,
                modification.each,
                modification.final_,
                false,
            )
            .map_err(|_| {
                Box::new(InstantiateError::redeclare_error(
                    comp.name.to_string(),
                    "a short class definition modifies the same element twice",
                    modification.expr.span(),
                ))
            })?;
    }
    // An array declaration takes the class's modifiers for every element. A
    // `final` stays with the class: its own merge already makes the element
    // final, so any other modifier of it is still refused (§7.2.6).
    let each = !comp.shape_expr.is_empty() || !comp.shape.is_empty();
    for (target, value) in written.modifications {
        if let Some(stated) = comp.modifications.get_mut(&target) {
            let refused = merge_constrained(tree, Some(short), &target, stated, &value);
            refuse_constrained(&comp.name.to_string(), refused, stated)?;
            continue;
        }
        comp.modifications.insert(target.clone(), value);
        if each || written.each_modifications.contains(&target) {
            comp.each_modifications.insert(target.clone());
        }
    }
    Ok(())
}

/// Whether `expr` is written inside the definition of `class` or of a short
/// class it is defined as. Carried onto a declaration of the class, such a
/// modifier is the class's own: it restates the finality the class gives
/// its element instead of overriding it (§7.2.6). No modifier from outside
/// the definition can lie within its text.
pub(crate) fn written_in_short_class(
    tree: &ast::ClassTree,
    class: Option<&ast::ClassDef>,
    expr: &ast::Expression,
) -> bool {
    let span = expr.span();
    let mut class = class;
    while let Some(short) = class.filter(|class| reads_modifiers_where_defined(tree, class)) {
        let location = &short.location;
        let inside = location.has_source()
            && !span.is_dummy()
            && span.source == location.source
            && u32::try_from(span.start.0).is_ok_and(|start| start >= location.start)
            && u32::try_from(span.end.0).is_ok_and(|end| end <= location.end);
        if inside {
            return true;
        }
        class = short
            .extends
            .first()
            .and_then(|base| base.base_def_id)
            .and_then(|def_id| tree.get_class_by_def_id(def_id));
    }
    false
}
