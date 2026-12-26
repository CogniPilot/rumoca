//! Record constructor calls in their one bound form (MLS 3.7 §12.6).
//!
//! Every call of a record class's constructor in a record binding is rewritten
//! to name its arguments, in the order of the record's constructor inputs
//! (`InstantiateContext::record_constructors`, issued from the record's
//! effective components), before the binding is split into its fields. No
//! later step binds an argument by its position.

use super::*;
use rumoca_ir_ast::ExpressionTransformer;

/// A record binding's value and source, each with its record constructor
/// calls in their bound form.
pub(super) fn normalize_binding(
    tree: &ast::ClassTree,
    table: &ast::RecordConstructorTable,
    binding: &RecordBindingProjection<'_>,
    scope: Option<&ast::QualifiedName>,
) -> InstantiateResult<(ast::Expression, Option<ast::Expression>)> {
    let value = normalize_record_calls(tree, table, scope, binding.value)?;
    let source = binding
        .source
        .map(|source| normalize_record_calls(tree, table, scope, source))
        .transpose()?;
    Ok((value, source))
}

/// The record binding `expr` with every record constructor call it holds
/// given named arguments in input order; a call that cannot be bound is
/// refused.
fn normalize_record_calls(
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
    /// A shared child with no record constructor call under it comes back as
    /// the same `Arc`. Projection shares one `Arc` of a record binding's call
    /// among its fields, a nested record's binding included, and normalizing
    /// would otherwise give the nested record its own copy of the call.
    fn transform_arc(
        &mut self,
        mut arc: std::sync::Arc<ast::Expression>,
    ) -> std::sync::Arc<ast::Expression> {
        if self.refusal.is_some() || !self.holds_constructor_call(&arc) {
            return arc;
        }
        let Some(slot) = std::sync::Arc::get_mut(&mut arc) else {
            return std::sync::Arc::new(self.transform_expression((*arc).clone()));
        };
        let placeholder = ast::Expression::Empty { span: slot.span() };
        let taken = std::mem::replace(slot, placeholder);
        *slot = self.transform_expression(taken);
        arc
    }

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
        let bound = match self.constructor_inputs(&comp, span) {
            Ok(Some(inputs)) if self.refusal.is_none() => {
                bind_constructor_arguments(&comp, args.clone(), inputs, span)
            }
            Ok(_) => Ok(args.clone()),
            Err(refusal) => Err(refusal),
        };
        let args = match bound {
            Ok(bound) => bound,
            Err(refusal) => {
                self.refusal.get_or_insert(refusal);
                args
            }
        };
        ast::Expression::FunctionCall {
            comp: self.transform_component_ref_inner(comp),
            args,
            is_partial_application,
            span,
        }
    }
}

impl<'a> RecordCallNormalizer<'a> {
    /// Whether `expression` holds a call this normalizer would change or
    /// refuse: a record constructor call with a positional argument, or one
    /// whose arguments do not bind. A call already in its bound form, every
    /// argument named, comes back unchanged, so it is not one.
    fn holds_constructor_call(&self, expression: &ast::Expression) -> bool {
        let mut finder = ConstructorCallFinder {
            normalizer: self,
            found: false,
        };
        let _ = rumoca_ir_ast::Visitor::visit_expression(&mut finder, expression);
        finder.found
    }

    /// The constructor inputs of the record class `comp` calls, or `None` when
    /// the call is no record constructor call. A record with no issued
    /// signature is refused: no binding is derived anew here.
    ///
    /// A record that declares its own constructors has no signature in the
    /// table: its call is a call of one of them (MLS 3.7 §14.3), which
    /// `constructor_class_for_call` does not take for a record constructor.
    fn constructor_inputs(
        &self,
        comp: &ast::ComponentReference,
        span: rumoca_core::Span,
    ) -> InstantiateResult<Option<&'a [ast::RecordConstructorInput]>> {
        let Some(record) = constructor_class_for_call(self.tree, comp, self.scope) else {
            return Ok(None);
        };
        record
            .def_id
            .and_then(|def_id| self.table.get(&def_id))
            .map(|inputs| Some(inputs.as_slice()))
            .ok_or_else(|| {
                Box::new(InstantiateError::record_constructor_arguments(
                    comp.to_string(),
                    "no constructor signature was issued for this record".to_string(),
                    span,
                ))
            })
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
    refuse_unfilled_slots(&args[positional..], &inputs[..positional], inputs).map_err(refuse)?;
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

/// Why the named arguments `named` do not each fill an input of their own
/// (MLS 3.7 §12.4.1): one names no input, or an input `positional` or an
/// earlier named argument already fills.
fn refuse_unfilled_slots(
    named: &[ast::Expression],
    positional: &[ast::RecordConstructorInput],
    inputs: &[ast::RecordConstructorInput],
) -> Result<(), String> {
    let mut filled: Vec<&str> = positional.iter().map(|input| input.name.as_str()).collect();
    for argument in named {
        let ast::Expression::NamedArgument { name, .. } = argument else {
            continue;
        };
        let name = name.text.as_ref();
        if !inputs.iter().any(|input| input.name == name) {
            return Err(format!("it has no input `{name}`"));
        }
        if filled.contains(&name) {
            return Err(format!("its input `{name}` is given twice"));
        }
        filled.push(name);
    }
    Ok(())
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

struct ConstructorCallFinder<'n, 'a> {
    normalizer: &'n RecordCallNormalizer<'a>,
    found: bool,
}

impl rumoca_ir_ast::Visitor for ConstructorCallFinder<'_, '_> {
    fn visit_expr_function_call(
        &mut self,
        target: &ast::ComponentReference,
        args: &[ast::Expression],
    ) -> std::ops::ControlFlow<()> {
        let needs_binding = match self.normalizer.constructor_inputs(target, target.span) {
            Ok(None) => false,
            Ok(Some(inputs)) => {
                args.iter()
                    .any(|arg| !matches!(arg, ast::Expression::NamedArgument { .. }))
                    || bind_constructor_arguments(target, args.to_vec(), inputs, target.span)
                        .is_err()
            }
            Err(_) => true,
        };
        if needs_binding {
            self.found = true;
            return std::ops::ControlFlow::Break(());
        }

        self.visit_component_reference(target)?;
        self.visit_each(args, Self::visit_expression)
    }
}
