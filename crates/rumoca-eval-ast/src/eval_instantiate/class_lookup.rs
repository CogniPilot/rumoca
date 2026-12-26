//! Lookups that leave this scope and read a class declaration (MLS §5.3.2, §7.1).
//!
//! A parameter expression may name something the enclosing scope does not
//! declare: a constant belonging to a package, or a field belonging to the record
//! type of one of its components. Both are resolved here by following the
//! reference to the declaration that actually defines it.

use super::*;

/// Resolve a qualified reference like `P.pT_explicit` to the binding of a
/// class-level constant. Enclosing-scope constants are qualified to their
/// declaring class by the package-constant alias pass (MLS §5.3.2), so this
/// is the evaluation counterpart of that lexical lookup.
pub(super) fn resolve_class_constant_binding(
    comp_ref: &ast::ComponentReference,
    tree: &ast::ClassTree,
    resolvers: crate::eval_instantiate::Resolvers<'_>,
) -> Option<ast::Expression> {
    if comp_ref.parts.len() < 2
        || comp_ref
            .parts
            .iter()
            .any(|part| part.subs.as_ref().is_some_and(|subs| !subs.is_empty()))
    {
        return None;
    }
    let member = comp_ref.parts.last()?.ident.text.as_ref();
    let class_path = comp_ref.parts[..comp_ref.parts.len() - 1]
        .iter()
        .map(|part| part.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");
    let class = tree.get_class_by_qualified_name(&class_path)?;
    let effective_components = resolvers.class_components(tree, class);
    let component = effective_components.get(member)?;
    if !matches!(component.variability, rumoca_core::Variability::Constant(_)) {
        return None;
    }
    component.binding.clone()
}

/// Resolve `record.field` to the value the record declares for that field.
///
/// MLS §7.1: a record's elements include the ones it inherits, so the field is
/// looked up in the class's *effective* components. `IM_SquirrelCageData`
/// declares no `ratioCommonStatorLeakage` of its own — it extends
/// `InductionMachineData`, which does — and a lookup restricted to the class's
/// own declarations would report the field as absent.
pub(super) fn resolve_component_ref_from_record_defaults(
    comp_ref: &ast::ComponentReference,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: crate::eval_instantiate::Resolvers<'_>,
) -> Option<ast::Expression> {
    if comp_ref.parts.len() < 2 || comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return None;
    }
    let mut parts = comp_ref.parts.iter().map(|part| part.ident.text.as_ref());
    let first: &str = parts.next()?;
    let mut current = effective_components.get(first)?.clone();
    let mut expr = None;

    for field_name in parts {
        if let Some(mod_expr) = current.modifications.get(field_name) {
            expr = Some(mod_expr.clone());
            break;
        }

        let type_def_id = current.type_def_id?;
        let class = tree.get_class_by_def_id(type_def_id)?;
        let field_comp = resolvers
            .class_components(tree, class)
            .get(field_name)?
            .clone();
        expr = component_expr_for_structural_eval(&field_comp).cloned();
        current = field_comp;
    }

    expr
}

/// An instance binding must be evaluated in the scope writing it. A
/// qualified member default belongs to the selected class and cannot
/// read enclosing instance variables (MLS §§5.3.2, 7.2, 10.1).
pub(super) enum IntegerBinding<'a> {
    Local(Option<&'a ast::Expression>),
    Default(Option<i64>),
}

impl<'a> IntegerBinding<'a> {
    pub(super) fn evaluate(
        self,
        local: impl FnOnce(&'a ast::Expression) -> Option<i64>,
    ) -> Option<i64> {
        match self {
            Self::Local(expr) => expr.and_then(local),
            Self::Default(value) => value,
        }
    }
}

/// Shape and ordinary structural evaluation must select the same member
/// before looking for an enclosing declaration of the same name.
pub(super) fn integer_binding<'a>(
    reference: &ast::ComponentReference,
    env: IntegerEvalEnv<'a>,
) -> Option<IntegerBinding<'a>> {
    let dotted = component_ref_to_dotted_no_subscripts(reference)?;
    let local = |name: &str| {
        let path = ast::QualifiedName::from_dotted(name);
        if let Some(value) = env.mod_env.get(&path) {
            return Some(IntegerBinding::Local(Some(&value.value)));
        }
        let component = env.effective_components.get(name)?;
        Some(IntegerBinding::Local(component_expr_for_structural_eval(
            component,
        )))
    };
    local(&dotted)
        .or_else(|| integer_member(reference, env))
        .or_else(|| {
            enclosing_scope_candidates(&dotted)
                .iter()
                .find_map(|name| local(name))
        })
}

/// An instance-dependent default stays deferred until its scope exists.
fn integer_member<'a>(
    reference: &ast::ComponentReference,
    env: IntegerEvalEnv<'a>,
) -> Option<IntegerBinding<'a>> {
    use rumoca_core::{ClassType, Variability};
    let [owner, field] = reference.parts.as_slice() else {
        return None;
    };
    let component = env.effective_components.get(owner.ident.text.as_ref())?;
    let class = env.tree.get_class_by_def_id(component.type_def_id?)?;
    if !matches!(
        class.class_type,
        ClassType::Block | ClassType::Model | ClassType::Class | ClassType::Connector
    ) {
        return None;
    }
    let name = field.ident.text.as_ref();
    let members = env.resolvers.class_components(env.tree, class);
    let member = members.get(name)?;
    if !matches!(
        member.variability,
        Variability::Constant(_) | Variability::Parameter(_)
    ) {
        return None;
    }
    let owner_path = ast::QualifiedName::from_ident(owner.ident.text.as_ref());
    let applied = env
        .mod_env
        .get(&owner_path)
        .and_then(|value| extract_field_override_from_class_modification(&value.value, name));
    if let Some(expr) = applied.or_else(|| component.modifications.get(name)) {
        return Some(IntegerBinding::Local(Some(expr)));
    }
    let value = component_expr_for_structural_eval(member).and_then(|expr| {
        crate::eval::eval_integer_of_declared_constants(expr, &ast::DeclaredConstants::default())
    });
    Some(IntegerBinding::Default(value))
}
