use std::sync::Arc;

use rumoca_ir_ast as ast;

use crate::Context;

/// Whether the component's resolved type declaration is a record.
///
/// Derived predefined types are classes too, but their modifiers are scalar
/// attributes (for example `Frequency(start=50)`), not record field values.
/// The distinction is semantic and must follow the resolved declaration
/// identity rather than the rendered type name.
pub(crate) fn component_type_is_record(
    comp: &ast::Component,
    class_index: &ast::ClassDefIndex<'_>,
) -> bool {
    comp.type_def_id
        .and_then(|type_def_id| class_index.get(type_def_id))
        .is_some_and(|class_def| class_def.class_type == rumoca_core::ClassType::Record)
}

/// Whether `comp` may hold an enumeration value (MLS 3.7 §4.8.5): its
/// declared type is an enumeration class, directly or through a short type
/// definition, or is not resolved here (a type reached through a replaceable
/// package, which only a binding that evaluates to a literal settles). A
/// predefined or any other resolved class never holds one.
pub(crate) fn component_type_may_be_enumeration(
    comp: &ast::Component,
    class_index: &ast::ClassDefIndex<'_>,
) -> bool {
    let Some(mut class) = comp
        .type_def_id
        .and_then(|type_def_id| class_index.get(type_def_id))
    else {
        return comp.type_def_id.is_none();
    };
    // A short type definition `type T = E` extends exactly one class; the
    // chain is acyclic after Resolve, and the class count bounds it.
    for _ in 0..=class_index.def_ids().count() {
        if !class.enum_literals.is_empty() {
            return true;
        }
        let [extend] = class.extends.as_slice() else {
            return false;
        };
        let Some(base) = extend.base_def_id.and_then(|base| class_index.get(base)) else {
            return false;
        };
        class = base;
    }
    false
}

pub(crate) fn try_extract_record_array_constructor_constant(
    expr: &ast::Expression,
    ctx: &mut Context,
    scope: &str,
    full_name: &str,
) -> Option<rumoca_core::Expression> {
    let ast::Expression::Array { elements, kind, .. } = expr else {
        return None;
    };
    let mut evaluated = Vec::with_capacity(elements.len());
    for (idx, element) in elements.iter().enumerate() {
        let element_name = format!("{full_name}[{}]", idx + 1);
        let value = crate::try_extract_named_record_constructor_constant(
            element,
            ctx,
            scope,
            &element_name,
        )
        .or_else(|| {
            try_extract_record_array_constructor_constant(element, ctx, scope, &element_name)
        })?;
        evaluated.push(value);
    }
    Some(rumoca_core::Expression::Array {
        elements: evaluated,
        kind: *kind,
        span: expr.span(),
    })
}

pub(crate) fn synthesize_component_modification_binding(
    comp: &ast::Component,
    class_index: &ast::ClassDefIndex<'_>,
) -> Option<ast::Expression> {
    if comp.modifications.is_empty() || !component_type_is_record(comp, class_index) {
        return None;
    }
    if let Some(array_binding) = synthesize_each_array_component_modification_binding(comp) {
        return Some(array_binding);
    }
    synthesize_scalar_component_modification_binding(comp)
}

fn synthesize_each_array_component_modification_binding(
    comp: &ast::Component,
) -> Option<ast::Expression> {
    let [len] = comp.shape.as_slice() else {
        return None;
    };
    if *len == 0
        || comp
            .modifications
            .keys()
            .any(|field| !comp.each_modifications.contains(field))
    {
        return None;
    }
    let scalar = synthesize_scalar_component_modification_binding(comp)?;
    let span = scalar.span();
    Some(ast::Expression::Array {
        elements: vec![scalar; *len],
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    })
}

fn synthesize_scalar_component_modification_binding(
    comp: &ast::Component,
) -> Option<ast::Expression> {
    let span = first_modification_span(comp)?;
    let type_def_id = comp
        .type_def_id
        .expect("record modification synthesis requires an exactly resolved type declaration");
    let type_name = comp.type_name.to_string();
    let location = comp
        .type_name
        .name
        .first()
        .map(|token| token.location.clone())
        .unwrap_or_default();
    let target = ast::ComponentReference {
        local: false,
        parts: vec![ast::ComponentRefPart {
            ident: rumoca_core::Token {
                text: Arc::from(type_name.as_str()),
                location,
                ..Default::default()
            },
            subs: None,
            def_id: Some(type_def_id),
        }],
        span,
        qualified_display_name: Some(rumoca_core::VarName::new(type_name)),
    };
    let modifications: Vec<ast::Expression> = comp
        .modifications
        .iter()
        .filter_map(|(field, modifier)| {
            let value = modifier.component_modifier_binding_value()?;
            Some(ast::Expression::NamedArgument {
                name: rumoca_core::Token {
                    text: Arc::from(field.as_str()),
                    location: modifier.get_location().cloned().unwrap_or_default(),
                    ..Default::default()
                },
                value: Arc::new(value.clone()),
                span: value.span(),
            })
        })
        .collect();
    let modification_count = modifications.len();
    Some(ast::Expression::ClassModification {
        target,
        modifications,
        each_flags: vec![false; modification_count],
        final_flags: vec![false; modification_count],
        redeclare_flags: vec![false; modification_count],
        binding: None,
        span,
    })
}

fn first_modification_span(comp: &ast::Component) -> Option<rumoca_core::Span> {
    comp.modifications
        .values()
        .next()
        .map(ast::Expression::span)
        .filter(|span| !span.is_dummy())
}

/// Field paths materialized by evaluated record-array constructors.
/// Scalar records keep their existing scoped field lookup; arrays enumerate
/// their own elements so unrelated model constants are never scanned.
pub(crate) fn record_array_field_suffixes(value: &rumoca_core::Expression) -> Option<Vec<String>> {
    if !matches!(value, rumoca_core::Expression::Array { .. }) {
        return None;
    }

    let mut fields = Vec::new();
    collect_record_field_suffixes(value, "", &mut fields);
    Some(fields)
}

fn collect_record_field_suffixes(
    value: &rumoca_core::Expression,
    prefix: &str,
    fields: &mut Vec<String>,
) {
    use rumoca_core::Expression;
    match value {
        Expression::Array { elements, .. } => {
            for (index, element) in elements.iter().enumerate() {
                collect_record_field_suffixes(element, &format!("{prefix}[{}]", index + 1), fields);
            }
        }
        Expression::FunctionCall {
            args,
            is_constructor: true,
            ..
        } => {
            for arg in args {
                let Expression::FunctionCall { name, args, .. } = arg else {
                    continue;
                };
                let Some(field) = name
                    .as_str()
                    .strip_prefix(rumoca_core::NAMED_FUNCTION_ARG_PREFIX)
                else {
                    continue;
                };
                let [value] = args.as_slice() else {
                    continue;
                };
                let suffix = format!("{prefix}.{field}");
                collect_record_field_suffixes(value, &suffix, fields);
                fields.push(suffix);
            }
        }
        _ => {}
    }
}
