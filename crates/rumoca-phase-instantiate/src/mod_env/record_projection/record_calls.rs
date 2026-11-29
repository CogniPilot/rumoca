//! Record constructor calls in their one bound form (MLS 3.7 §12.6).
//!
//! Every call of a record class's constructor in a record binding is rewritten
//! to name its arguments, in the order of the record's constructor inputs
//! (`InstantiateContext::record_constructors`, issued from the record's
//! effective components), before the binding is split into its fields. No
//! later step binds an argument by its position.

use super::*;
use rumoca_ir_ast::ExpressionTransformer;

/// The record binding `expr` with every record constructor call it holds
/// given named arguments in input order; a call that cannot be bound is
/// refused.
pub(super) fn normalize_record_calls(
    tree: &ast::ClassTree,
    table: &ast::RecordConstructorTable,
    scope: Option<&ast::QualifiedName>,
    expr: &ast::Expression,
) -> InstantiateResult<ast::Expression> {
    let mut normalizer = RecordCallNormalizer {
        tree,
        table,
        scope,
        refusal: None,
    };
    let normalized = normalizer.transform_expression(expr.clone());
    match normalizer.refusal {
        Some(refusal) => Err(refusal),
        None => Ok(normalized),
    }
}

struct RecordCallNormalizer<'a> {
    tree: &'a ast::ClassTree,
    table: &'a ast::RecordConstructorTable,
    scope: Option<&'a ast::QualifiedName>,
    refusal: Option<Box<InstantiateError>>,
}

impl ExpressionTransformer for RecordCallNormalizer<'_> {
    fn transform_function_call(
        &mut self,
        comp: ast::ComponentReference,
        args: Vec<ast::Expression>,
        is_partial_application: bool,
        span: rumoca_core::Span,
    ) -> ast::Expression {
        let args = args
            .into_iter()
            .map(|arg| self.transform_expression(arg))
            .collect::<Vec<_>>();
        let inputs = constructor_class_for_call(self.tree, &comp, self.scope)
            .and_then(|record| record.def_id)
            .and_then(|record| self.table.get(&record));
        let args = match inputs {
            Some(inputs) if self.refusal.is_none() => {
                match bind_constructor_arguments(&comp, args.clone(), inputs, span) {
                    Ok(bound) => bound,
                    Err(refusal) => {
                        self.refusal = Some(refusal);
                        args
                    }
                }
            }
            _ => args,
        };
        ast::Expression::FunctionCall {
            comp: self.transform_component_ref_inner(comp),
            args,
            is_partial_application,
            span,
        }
    }
}

/// The arguments of a constructor call of a record with inputs `inputs`, each
/// named, positional ones bound in input order and keeping their own span.
fn bind_constructor_arguments(
    comp: &ast::ComponentReference,
    args: Vec<ast::Expression>,
    inputs: &[ast::RecordConstructorInput],
    span: rumoca_core::Span,
) -> InstantiateResult<Vec<ast::Expression>> {
    let is_named = |arg: &ast::Expression| matches!(arg, ast::Expression::NamedArgument { .. });
    let positional = args.iter().take_while(|arg| !is_named(arg)).count();
    refuse_binding_a_final_field(comp, &args, inputs, span)?;
    let refuse = |reason: String| {
        Box::new(InstantiateError::record_constructor_arguments(
            comp.to_string(),
            reason,
            span,
        ))
    };
    if args[positional..].iter().any(|arg| !is_named(arg)) {
        return Err(refuse(
            "a positional argument follows a named one".to_string(),
        ));
    }
    if positional > inputs.len() {
        return Err(refuse(format!(
            "{positional} positional arguments for {} inputs",
            inputs.len()
        )));
    }
    let token_type = comp.parts.last().map_or(0, |part| part.ident.token_type);
    let mut bound = Vec::with_capacity(args.len());
    let mut args = args.into_iter();
    for (input, value) in inputs.iter().zip(args.by_ref().take(positional)) {
        let value_span = value.span();
        let location = value
            .get_location()
            .or_else(|| comp.get_location())
            .or_else(|| comp.parts.last().map(|part| &part.ident.location))
            .cloned()
            .unwrap_or_default();
        bound.push(ast::Expression::NamedArgument {
            name: rumoca_core::Token {
                text: input.name.as_str().into(),
                location,
                token_number: 0,
                token_type,
            },
            value: Arc::new(value),
            span: value_span,
        });
    }
    bound.extend(args);
    Ok(bound)
}

/// MLS 3.7 §12.6: a record component that does not allow a modification (a
/// `final` one) is not an input of the record's constructor, but its fields
/// are still bound over every component here, so a positional argument or one
/// naming a `final` field would bind the wrong field. Such a call is refused
/// (EI036) rather than giving the record wrong values.
fn refuse_binding_a_final_field(
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    inputs: &[ast::RecordConstructorInput],
    span: rumoca_core::Span,
) -> InstantiateResult<()> {
    let Some(first_final) = inputs.iter().find(|input| input.final_) else {
        return Ok(());
    };
    let named_final = args.iter().find_map(|arg| match arg {
        ast::Expression::NamedArgument { name, .. }
            if inputs
                .iter()
                .any(|input| input.final_ && input.name == name.text.as_ref()) =>
        {
            Some(name.text.to_string())
        }
        _ => None,
    });
    let reason = match named_final {
        Some(field) => format!("its field `{field}` is final, so it is not a constructor input"),
        None if args
            .iter()
            .any(|arg| !matches!(arg, ast::Expression::NamedArgument { .. })) =>
        {
            format!(
                "positional arguments are not bound while its field `{}` is final",
                first_final.name
            )
        }
        None => return Ok(()),
    };
    Err(Box::new(InstantiateError::unbound_final_record_field(
        comp.to_string(),
        reason,
        span,
    )))
}
