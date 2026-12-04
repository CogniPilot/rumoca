//! Each field of a record value, recorded under its own name in the inventory
//! of its declared type.

use super::*;
use rumoca_eval_flat::constant::DeclaredScalar;

/// The declared type of `field` of the record `constructor` builds.
pub(super) fn record_field_type(
    ctx: &Context,
    constructor: &rumoca_core::Reference,
    field: &str,
) -> DeclaredType {
    constructor
        .target_def_id()
        .and_then(|class| ctx.record_constructor_inputs.get(&class))
        .and_then(|inputs| inputs.iter().find(|input| input.name == field))
        .map_or(DeclaredType::Unknown, |input| input.declared)
}

/// Record each field of the named record constructor `record` under
/// `full_name`, nested records included (`W0.i.x`).
pub(super) fn register_record_value_fields(
    ctx: &mut Context,
    full_name: &str,
    record: &rumoca_core::Expression,
) {
    let rumoca_core::Expression::FunctionCall {
        name: constructor,
        args,
        ..
    } = record
    else {
        return;
    };
    for arg in args {
        if let rumoca_core::Expression::FunctionCall { name, args, .. } = arg
            && let Some(field) = name.as_str().strip_prefix(NAMED_CONSTRUCTOR_ARG_PREFIX)
            && let [value] = args.as_slice()
        {
            let field_full_name = format!("{full_name}.{field}");
            let declared = record_field_type(ctx, constructor, field);
            register_named_record_field_constant(
                ctx,
                (full_name, field, &field_full_name),
                declared,
                value,
            );
            register_record_value_fields(ctx, &field_full_name, value);
        }
    }
}

pub(super) fn register_named_record_field_constant(
    ctx: &mut Context,
    (record_prefix, field_name, field_full_name): (&str, &str, &str),
    declared: DeclaredType,
    value: &rumoca_core::Expression,
) {
    // MLS 3.7 §7.2.4: a field the instantiated model already gave a value keeps
    // it, in every store; the constructor here may carry only the
    // declaration's default.
    if ctx.flat_parameter_constant_keys.contains(field_full_name)
        && (ctx.parameter_values.contains_key(field_full_name)
            || ctx.real_parameter_values.contains_key(field_full_name)
            || ctx.boolean_parameter_values.contains_key(field_full_name)
            || ctx.enum_parameter_values.contains_key(field_full_name))
    {
        return;
    }
    insert_with_prefix(
        &mut ctx.constant_values,
        record_prefix,
        field_name,
        field_full_name,
        value.clone(),
    );
    match value {
        // A Real field given an Integer literal holds that Real (MLS §10.6.13).
        rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            ..
        } if declared == DeclaredType::Scalar(DeclaredScalar::Real) => {
            insert_with_prefix(
                &mut ctx.real_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v as f64,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            ..
        } => {
            insert_with_prefix(
                &mut ctx.parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Real(v),
            ..
        } if v.is_finite() => {
            insert_with_prefix(
                &mut ctx.real_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Boolean(v),
            ..
        } => {
            insert_with_prefix(
                &mut ctx.boolean_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty() => {
            insert_with_prefix(
                &mut ctx.enum_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                name.as_str().to_string(),
            );
        }
        _ => {}
    }
}
