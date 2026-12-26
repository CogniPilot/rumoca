//! MLS §4.6: a short class definition `class A = B(m)` introduces no lexical
//! scope for its modifiers `m`; a name in them is the one visible where `A`
//! is defined. A component `A a;` declared beside `A` therefore reads `m`
//! exactly as it would read `B a(m)`: in the enclosing instance, below the
//! component's own modifiers. Carrying `m` on the declaration gives it that
//! scope, the way the constraining clause's modifiers are carried (§7.3.2).

use super::{check_modifier_merge, merge_element_modifier};
use crate::errors::{InstantiateError, InstantiateResult};
use rumoca_ir_ast as ast;

/// Apply the modifiers of the short class chain that is `comp`'s type to
/// `comp` itself, each level below the declaration and the levels above it.
///
/// A level is adopted only while the short class is a member of `instance`,
/// the class `comp` is instantiated in, or of a class it extends: only then
/// is the class enclosing the short class the instance `comp` sits in, so a
/// modifier read there names the right element. Any other level keeps the
/// class-level path, which reads its modifiers in the base; there a read of
/// an element of an enclosing model instance would bind to a different
/// element or to none, so it is refused at the modifier.
///
/// The refusal stays here, not with the override drop
/// (`drop_replaced_short_class_modifiers`): whether the short class is a
/// member of the instance is only known at adoption, before the override map
/// exists.
pub(super) fn adopt_short_class_modifiers(
    tree: &ast::ClassTree,
    instance: &ast::ClassDef,
    comp: &mut ast::Component,
) -> InstantiateResult<()> {
    let members_of = super::constraining::inheritance_chain(tree, instance);
    let mut adopting = true;
    let mut class = comp
        .type_def_id
        .and_then(|def_id| tree.get_class_by_def_id(def_id));
    while let Some(short) = class.filter(|class| is_short_class(class)) {
        let [base] = short.extends.as_slice() else {
            return Ok(());
        };
        let defined_here = defined_in(tree, short, &members_of);
        adopting &= defined_here && reads_modifiers_where_defined(tree, short);
        if adopting {
            adopt_level(tree, comp, short, base)?;
        } else if !defined_here || short.is_replaceable {
            // A type alias or short array class defined here keeps the
            // class-level path in the same instance scope, so it reads the
            // right elements; only a class defined elsewhere, or one a
            // redeclaration may replace, can read the wrong ones.
            refuse_enclosing_reads(tree, short, base)?;
        }
        class = base
            .base_def_id
            .and_then(|def_id| tree.get_class_by_def_id(def_id));
    }
    Ok(())
}

/// A short class definition `class A = B(m)`, read in its enclosing class:
/// one base and no elements of its own.
fn is_short_class(class: &ast::ClassDef) -> bool {
    class.reads_modifiers_in_enclosing_class()
        && class.extends.len() == 1
        && class.components.is_empty()
}

/// Whether `short` is declared in one of the classes named in `members_of`.
fn defined_in(
    tree: &ast::ClassTree,
    short: &ast::ClassDef,
    members_of: &indexmap::IndexSet<String>,
) -> bool {
    short
        .def_id
        .and_then(|def_id| tree.def_map.get(&def_id))
        .and_then(|name| crate::path_utils::class_scope_split(name))
        .is_some_and(|(owner, _)| members_of.contains(owner))
}

/// A class a redeclaration selects (`redeclare model P = Driven`) is read on
/// the class-level path, in the instance of the redeclared element, so a
/// short class along its chain that reads an element of the model it is
/// defined in would bind it to the wrong element. Refuse such a read at the
/// modifier, as for a short class used outside its model.
pub(crate) fn refuse_redeclared_short_class_reads(
    tree: &ast::ClassTree,
    replacement: &ast::ClassDef,
) -> InstantiateResult<()> {
    let mut class = Some(replacement);
    while let Some(short) = class.filter(|class| is_short_class(class)) {
        let [base] = short.extends.as_slice() else {
            return Ok(());
        };
        refuse_enclosing_reads(tree, short, base)?;
        class = base
            .base_def_id
            .and_then(|def_id| tree.get_class_by_def_id(def_id));
    }
    Ok(())
}
/// Refuse a modifier of a short class level kept on the class-level path
/// that reads an element of an enclosing model instance (MLS §4.6: the
/// modifier names the element where the short class is defined, which is
/// not the instance this component sits in). Package constants and classes
/// read the same anywhere, so they stay.
fn refuse_enclosing_reads(
    tree: &ast::ClassTree,
    short: &ast::ClassDef,
    base: &ast::Extend,
) -> InstantiateResult<()> {
    let Some(base_class) = base
        .base_def_id
        .and_then(|def_id| tree.get_class_by_def_id(def_id))
    else {
        return Ok(());
    };
    for modification in base.modifications.iter().filter(|m| !m.redeclare) {
        if let Some(read) =
            super::constraining::enclosing_instance_read(tree, base_class, &modification.expr)
        {
            return Err(Box::new(InstantiateError::redeclare_error(
                short.name.text.to_string(),
                format!(
                    "its modifier reads `{read}` of the model it is defined in, but this \
                     component is not declared in that model or a class extending it, so the \
                     value cannot be read where the short class says"
                ),
                modification.expr.span(),
            )));
        }
    }
    Ok(())
}

/// A short class (one base, no elements of its own) of a structured class
/// whose element values are written in its enclosing class. A type alias of a
/// predefined type keeps the class-level path, since its attributes stay on
/// the type, and so does a short array class, whose modifiers apply per
/// element.
///
/// A replaceable short class is adopted like any other: an instance that uses
/// it as declared reads its modifiers where it is written. A redeclaration
/// that replaces it for an instance replaces its modifiers too (MLS §7.3), so
/// the type override drops the adopted ones again (`written_in_short_class`).
fn reads_modifiers_where_defined(tree: &ast::ClassTree, class: &ast::ClassDef) -> bool {
    class.reads_modifiers_in_enclosing_class()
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
            let refused = merge_element_modifier(tree, Some(short), &target, stated, &value);
            check_modifier_merge(&comp.name.to_string(), refused, stated)?;
            continue;
        }
        comp.modifications.insert(target.clone(), value);
        if each || written.each_modifications.contains(&target) {
            comp.each_modifications.insert(target.clone());
        }
    }
    Ok(())
}

/// MLS §7.3: a redeclaration replaces the class and its modifiers. The
/// modifiers a short class carried onto this declaration while it was used
/// as declared (`adopt_short_class_modifiers`) are the replaced class's, not
/// the instance's, so a declaration that takes another class drops them.
/// `replaced` is the type the declaration had before the redeclaration.
pub(crate) fn drop_replaced_short_class_modifiers(
    tree: &ast::ClassTree,
    replaced: Option<rumoca_core::DefId>,
    comp: &mut ast::Component,
) {
    let replaced = replaced.and_then(|def_id| tree.get_class_by_def_id(def_id));
    let mut dropped = Vec::new();
    comp.modifications.retain(|target, value| {
        let adopted = written_in_short_class(tree, replaced, value);
        if adopted {
            dropped.push(target.clone());
        }
        !adopted
    });
    for target in &dropped {
        comp.each_modifications.shift_remove(target);
    }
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
