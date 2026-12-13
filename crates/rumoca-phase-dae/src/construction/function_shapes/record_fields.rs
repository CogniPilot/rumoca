//! Field extent proofs for function record declarations.

use super::*;

/// MLS §12.2: a record value's declared fields are readable through the
/// joined reference identity Flat renders, so each field carries its own
/// proven shape in the same environment as the value that declares it.
///
/// MLS §12.4.4/§12.6: a record output or local the body never writes holds
/// its declaration value, a constructor call, for the whole call. A field's
/// extent may read a sibling field (`parameter Integer nc = 5; Real a[nc];`,
/// MSL R134a's Helmholtz coefficient records), so each scalar argument that
/// settles is bound by its bare name in the record's own scope, where the
/// siblings' extents are resolved, and by the joined path the body reads
/// (`res.ns1` as a loop bound).
pub(super) fn bind_record_fields(
    flat: &flat::Model,
    value: &rumoca_core::FunctionParam,
    declaration_value: bool,
    values: &mut ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let mut record_scopes: HashMap<VarName, ShapeEnvironment> = HashMap::new();
    let projections = record_field_projections(value, flat);
    let record = VarName::new(&value.name);
    let arguments = match &value.default {
        Some(Expression::FunctionCall {
            is_constructor: true,
            args,
            ..
        }) if declaration_value => {
            let fields = projections
                .iter()
                .filter(|(_, parent, _)| *parent == record)
                .count();
            (args.len() == fields).then_some(args.as_slice())
        }
        _ => None,
    };
    let mut field_ordinal = 0;
    for (path, parent, field) in projections {
        let mut shape = values.get(&parent).cloned().ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                format!("record field `{path}` has no proven parent shape"),
                field.span,
            )
        })?;
        let argument = if parent == record {
            field_ordinal += 1;
            arguments.and_then(|args| args.get(field_ordinal - 1))
        } else {
            None
        };
        // An unmodified constructor binding owns the field value. Size its
        // colon axes from the corresponding operand in the caller's scope,
        // then check every declared axis in the record's own scope.
        let actual = argument
            .filter(|_| {
                field
                    .shape_expr
                    .iter()
                    .any(|axis| matches!(axis, Subscript::Colon { .. }))
            })
            .and_then(|argument| binding_expression_shape(argument, values));
        let scope = record_scopes.get(&parent).unwrap_or(&*values);
        let field_shape = resolve_declared_shape(field, actual.as_ref(), None, scope)?;
        shape.extend(field_shape);
        let settled = argument
            .filter(|_| shape.is_empty())
            .and_then(|argument| values.fold_value(argument))
            .filter(is_scalar_value);
        match settled {
            Some(settled) => {
                record_scopes
                    .entry(parent)
                    .or_insert_with(|| values.clone())
                    .bind_scalar_value(VarName::new(&field.name), settled.clone());
                values.bind_scalar_value(path, settled);
            }
            None => values.insert(path, shape),
        }
    }
    Ok(())
}
