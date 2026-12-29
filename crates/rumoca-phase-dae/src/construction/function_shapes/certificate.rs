//! Bind the declared values of a function specialization before discovering its body.

use super::record_fields::{
    RecordFieldResolution, RecordFieldSources, bind_record_fields, has_colon,
};
use super::*;

pub(super) enum CertificateError {
    Invalid(ToDaeError),
    NeedResult(FunctionSpecializationKey, Span),
}

impl From<ToDaeError> for CertificateError {
    fn from(error: ToDaeError) -> Self {
        Self::Invalid(error)
    }
}

pub(super) fn resolve_certificate(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    key: FunctionSpecializationKey,
    call_span: Span,
    analysis: &FunctionShapeAnalysis,
) -> Result<FunctionShapeCertificate, CertificateError> {
    require_span(call_span, "function specialization call")?;
    if key.inputs.len() != function.inputs.len() {
        return Err(ToDaeError::unsupported_flat(
            "function shape proof",
            format!(
                "`{}` expects {} input shapes but receives {}",
                function.name,
                function.inputs.len(),
                key.inputs.len()
            ),
            call_span,
        )
        .into());
    }
    let mut values = analysis.model_values.clone().into_specialization();
    let mut runtime_formal_extents = Vec::new();
    let parameters = bind_parameters(
        flat,
        function,
        &key,
        &mut values,
        &mut runtime_formal_extents,
    )?;
    let assigned = assigned_function_targets(&function.body);
    let record_sources = RecordFieldSources {
        assigned: &assigned,
        body: &function.body,
        pending_locals: None,
    };
    let pending_locals = bind_entry_locals(flat, analysis, function, record_sources, &mut values)?;
    let output_sources = RecordFieldSources {
        pending_locals: Some(&pending_locals),
        ..record_sources
    };
    let mut results = Vec::with_capacity(function.outputs.len());
    let mut deferred_records = Vec::new();
    for result in &function.outputs {
        let inferred = result_shape(flat, analysis, function, result, &assigned, &values)?;
        let shape = match inferred {
            Some(FunctionValueShape::Runtime(axes)) => {
                values.bind_runtime_axes(VarName::new(&result.name), axes.clone());
                results.push(FunctionValueShape::Runtime(axes));
                continue;
            }
            Some(FunctionValueShape::Fixed(shape)) => shape,
            None => resolve_declared_shape(result, None, Some(&function.body), &values)?,
        };
        values.insert(VarName::new(&result.name), shape.clone());
        if let RecordFieldResolution::AfterLocals =
            bind_record_value(flat, analysis, result, output_sources, &mut values)?
        {
            deferred_records.push(result);
        }
        results.push(FunctionValueShape::Fixed(shape));
    }
    for local in &function.locals {
        if local.def_id.is_some_and(|id| !pending_locals.contains(&id)) {
            continue;
        }
        bind_local(flat, analysis, function, local, record_sources, &mut values)?;
    }
    for result in deferred_records {
        bind_record_value(flat, analysis, result, record_sources, &mut values)?;
    }
    infer_function_integer_bounds(&function.body, &mut values);
    Ok(FunctionShapeCertificate {
        key,
        parameters,
        runtime_formal_extents,
        results,
        values: Arc::new(values),
    })
}

/// MLS §12.4.4–5: the expression sizing a colon result may read a protected
/// declaration binding. Settle immutable bindings in declaration order, leaving
/// declarations that need a result or another pending local for the body pass.
fn bind_entry_locals(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    function: &rumoca_core::Function,
    sources: RecordFieldSources<'_>,
    values: &mut ShapeEnvironment,
) -> Result<HashSet<DefId>, CertificateError> {
    let mut pending: HashSet<_> = function
        .locals
        .iter()
        .filter_map(|local| local.def_id)
        .collect();
    if !function.outputs.iter().any(has_colon) {
        return Ok(pending);
    }
    pending.extend(function.outputs.iter().filter_map(|result| result.def_id));
    for local in &function.locals {
        if let Some(id) = local.def_id
            && local.default.is_some()
            && !sources.assigned.contains(&local.name)
            && !reads_pending_declaration(local, &pending)
        {
            bind_local(flat, analysis, function, local, sources, values)?;
            pending.remove(&id);
        } else if local.dimensions().iter().all(|&axis| axis > 0) {
            let shape = concrete_dimensions(local.dimensions(), local.span, "function local")?;
            bind_local_declaration(flat, local, sources.assigned, shape, values);
        }
    }
    for id in function.outputs.iter().filter_map(|result| result.def_id) {
        pending.remove(&id);
    }
    Ok(pending)
}

fn reads_pending_declaration(local: &rumoca_core::FunctionParam, pending: &HashSet<DefId>) -> bool {
    value_relevance::parameter_expressions(local).any(|expr| {
        expr.contains_subexpression(crate::construction::FUNCTION_BODY_CALLS, |part| {
            matches!(part, Expression::VarRef { name, .. }
                if name.root_def_id().is_some_and(|id| pending.contains(&id)))
        })
    })
}

fn result_shape(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    function: &rumoca_core::Function,
    output: &rumoca_core::FunctionParam,
    assigned: &HashSet<String>,
    values: &ShapeEnvironment,
) -> Result<Option<FunctionValueShape>, CertificateError> {
    if let Some(axes) = super::mat_read::reader_result_axes(flat, function, output, values)? {
        return Ok(Some(FunctionValueShape::Runtime(axes)));
    }
    let matched =
        runtime_record_fields::matching_fill_result_axes(flat, function, output, assigned, values)?;
    if let Some(axes) = matched {
        return Ok(Some(FunctionValueShape::Runtime(axes)));
    }
    whole_value_shape(flat, analysis, output, &function.body, values)
}

fn bind_parameters(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    key: &FunctionSpecializationKey,
    values: &mut ShapeEnvironment,
    runtime_formal_extents: &mut Vec<RuntimeFormalExtent>,
) -> Result<Vec<FunctionValueShape>, CertificateError> {
    let mut parameters = Vec::with_capacity(function.inputs.len());
    // Inputs are bound in declaration order because MLS §12.2 lets a later
    // formal's dimension read an earlier formal — both its shape and, for a
    // dimension-typed scalar, its proven value.
    for (ordinal, (parameter, actual)) in function.inputs.iter().zip(&key.inputs).enumerate() {
        let name = VarName::new(&parameter.name);
        let shape = match actual {
            FunctionValueShape::Fixed(actual) if function.external.is_none() => {
                declared_axis::resolve_declared_shape_with(
                    parameter,
                    Some(actual),
                    None,
                    values,
                    |axis, extent, scope| {
                        dependent_formals::parameter_axis(
                            parameter,
                            axis,
                            extent,
                            &function.inputs[..ordinal],
                            scope,
                            ordinal,
                            runtime_formal_extents,
                        )
                    },
                )?
            }
            FunctionValueShape::Fixed(actual) => {
                resolve_declared_shape(parameter, Some(actual), None, values)?
            }
            FunctionValueShape::Runtime(actual) => {
                let mut declared = if function.external.is_none() {
                    dependent_formals::parameter_axes(
                        parameter,
                        &function.inputs[..ordinal],
                        values,
                        ordinal,
                        runtime_formal_extents,
                    )?
                } else {
                    runtime_record_fields::field_axes(parameter, values)?
                };
                runtime_record_fields::check_field_axes(parameter, &declared, actual)?;
                for (axis, supplied) in declared
                    .iter_mut()
                    .zip(actual.iter())
                    .filter(|(axis, _)| **axis == ExtentConstraint::Flexible)
                {
                    *axis = *supplied;
                }
                values.bind_runtime_axes(name, declared.clone());
                parameters.push(FunctionValueShape::Runtime(declared));
                continue;
            }
        };
        match key.input_values.get(ordinal).copied().flatten() {
            Some(ProvenValue::IntegerRange(interval)) if shape.is_empty() => {
                values.bind_integer_interval(name, interval);
            }
            Some(value) if shape.is_empty() => {
                values.bind_scalar_value(name, value.into_settled());
            }
            _ => values.insert(name, shape.clone()),
        }
        bind_record_fields(flat, parameter, None, None, values, &mut |_, _| Ok(None))?;
        parameters.push(FunctionValueShape::Fixed(shape));
    }
    Ok(parameters)
}

fn bind_local(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    function: &rumoca_core::Function,
    local: &rumoca_core::FunctionParam,
    sources: RecordFieldSources<'_>,
    values: &mut ShapeEnvironment,
) -> Result<(), CertificateError> {
    let name = VarName::new(&local.name);
    let inferred = whole_value_shape(flat, analysis, local, sources.body, values)?;
    if let Some(FunctionValueShape::Runtime(axes)) = inferred {
        values.bind_runtime_axes(name, axes);
        return Ok(());
    }
    if let Some((axes, checks)) =
        tuple_extents::tuple_local_axes(flat, function, local, sources.assigned, values)
    {
        values.tuple_extents.insert(name.clone(), checks);
        values.bind_runtime_axes(name, axes);
        return Ok(());
    }
    let shape = match inferred {
        Some(FunctionValueShape::Fixed(shape)) => shape,
        _ => resolve_declared_shape(local, None, Some(sources.body), values)?,
    };
    bind_local_declaration(flat, local, sources.assigned, shape, values);
    bind_record_value(flat, analysis, local, sources, values)?;
    Ok(())
}

fn bind_local_declaration(
    flat: &flat::Model,
    local: &rumoca_core::FunctionParam,
    assigned: &HashSet<String>,
    shape: ValueShape,
    values: &mut ShapeEnvironment,
) {
    let name = VarName::new(&local.name);
    // MLS §12.2 admits a declared dimension "given by the input formal
    // parameters ... or by constant or parameter expressions", and MLS §12.4.4
    // makes a protected declaration equation the value that holds on function
    // entry. `Integer m = size(x, 1); Real phi[m];` is that rule read
    // literally, so a local's settled declaration value is bound before the
    // later locals whose extents read it — but only when the body never assigns
    // it, because a reassigned local has no single entry value to read.
    match local.default.as_ref() {
        Some(default) if shape.is_empty() && !assigned.contains(&local.name) => {
            // A declaration equation this scope cannot settle simply leaves
            // the local without a value. That is not an error here: the
            // local is still a well-shaped scalar, and any *extent* written
            // over it is rejected by name where it is read.
            let folded = if is_dimension_typed_scalar(flat, local) {
                // MLS §4.4.2 admits this local's value in a dimension, so it
                // is folded through the extent evaluator that also honours
                // `size(...)` and the checked constant-index bounds.
                evaluate_shape_integer(default, values)
                    .ok()
                    .map(EvalValue::Integer)
            } else {
                // A Real (or other scalar) local is not itself an extent,
                // but MLS §12.4.4 fixes its declaration value for the whole
                // call, so a later local's colon axis sized from a range or
                // comprehension over it (`Real d = 1/a; Real v[:] = 0+d:d:1`)
                // can read that value. Non-scalar and non-foldable values
                // simply leave the local without one.
                values.fold_value(default).filter(is_scalar_value)
            };
            match folded {
                Some(value) => values.bind_scalar_value(name, value),
                None => values.insert(name, shape),
            }
        }
        _ => values.insert(name, shape),
    }
}

fn bind_record_value(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    value: &rumoca_core::FunctionParam,
    sources: RecordFieldSources<'_>,
    values: &mut ShapeEnvironment,
) -> Result<RecordFieldResolution, CertificateError> {
    let returned_fields = if sources.assigned.contains(&value.name) {
        None
    } else {
        record_binding_result(flat, analysis, value, values)?
    };
    bind_record_fields(
        flat,
        value,
        Some(sources),
        returned_fields.as_ref(),
        values,
        &mut |argument, scope| ordinary_call_result_shape(flat, analysis, argument, scope),
    )
}

/// A whole-value call supplies its certified fixed result as readily as a
/// runtime descriptor (MLS §12.4.5). Check every axis against the receiving
/// declaration and require all fixed writes to agree.
fn whole_value_shape(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    value: &rumoca_core::FunctionParam,
    statements: &[rumoca_core::Statement],
    values: &ShapeEnvironment,
) -> Result<Option<FunctionValueShape>, CertificateError> {
    if !has_colon(value) {
        return Ok(None);
    }
    let sources = value
        .default
        .iter()
        .chain(expression_rules::whole_array_assignments(
            statements,
            &value.name,
            values,
        ));
    let mut proven = None;
    for source in sources {
        let inferred = if let Some(axes) = values.runtime_expression_axes(source)? {
            FunctionValueShape::Runtime(axes)
        } else if is_concatenation(source) {
            // MLS §10.4 and §12.4.5: the lengths being concatenated can
            // depend on the specialized shapes of nested calls.
            projected_expression_shape(flat, analysis, source, values)?
        } else if let Some(shape) = ordinary_call_result_shape(flat, analysis, source, values)? {
            shape
        } else {
            return Ok(None);
        };
        let shape =
            match inferred {
                FunctionValueShape::Runtime(actual) => {
                    let declared = runtime_record_fields::field_axes(value, values)?;
                    runtime_record_fields::check_field_axes(value, &declared, &actual)?;
                    FunctionValueShape::Runtime(declared)
                }
                FunctionValueShape::Fixed(actual) => FunctionValueShape::Fixed(
                    resolve_declared_shape(value, Some(&actual), None, values)?,
                ),
            };
        if proven.as_ref().is_some_and(|prior| prior != &shape) {
            return Err(shape_error(value, "whole-value sources disagree on result shape").into());
        }
        proven = Some(shape);
    }
    Ok(proven)
}

fn is_concatenation(source: &Expression) -> bool {
    match source {
        Expression::Array { kind, .. } => kind.concatenation_axis().is_some(),
        Expression::BuiltinCall { function, .. } => *function == BuiltinFunction::Cat,
        _ => false,
    }
}

fn ordinary_call_result_shape(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    expression: &Expression,
    values: &ShapeEnvironment,
) -> Result<Option<FunctionValueShape>, CertificateError> {
    let Expression::FunctionCall {
        name,
        args,
        is_constructor: false,
        span,
    } = expression
    else {
        return Ok(None);
    };
    let Some(callee) = flat.functions.get(name.var_name()) else {
        return Ok(None);
    };
    projected_result(flat, analysis, callee, name, args, values, *span).map(Some)
}

fn projected_result(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    callee: &rumoca_core::Function,
    name: &rumoca_core::Reference,
    args: &[Expression],
    values: &ShapeEnvironment,
    span: Span,
) -> Result<FunctionValueShape, CertificateError> {
    let (call, certificate) =
        certify_result_call(flat, analysis, callee, name, args, values, span)?;
    Ok(call_result_shape(
        certificate.results.first(),
        &call.prefix,
        name,
        span,
    )?)
}

/// The caller's shape is needed before its body can issue call occurrences.
/// Project each nested call using the ordinary expression rules, suspending
/// the caller on the first result that still needs a certificate.
fn projected_expression_shape(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    expression: &Expression,
    values: &ShapeEnvironment,
) -> Result<FunctionValueShape, CertificateError> {
    expression_value_shape(
        expression,
        values,
        &mut |name, args, constructor, scope, span| {
            if constructor {
                return Ok(FunctionValueShape::Fixed(
                    analysis.constructor_expression_shape(name, span)?,
                ));
            }
            if enumeration_conversion(flat, name, args, span)?.is_some() {
                return Ok(FunctionValueShape::Fixed(Vec::new()));
            }
            let callee = flat
                .functions
                .get(name.var_name())
                .ok_or_else(|| ToDaeError::unresolved_reference(name.as_str(), span))?;
            projected_result(flat, analysis, callee, name, args, scope, span)
        },
    )
}

fn certify_result_call<'analysis>(
    flat: &flat::Model,
    analysis: &'analysis FunctionShapeAnalysis,
    callee: &rumoca_core::Function,
    name: &rumoca_core::Reference,
    args: &[Expression],
    values: &ShapeEnvironment,
    span: Span,
) -> Result<
    (
        FunctionCallShapeCertificate,
        &'analysis FunctionShapeCertificate,
    ),
    CertificateError,
> {
    reject_function_partial_application(Some(callee.inputs.len()), name, args, span)?;
    let inputs = args
        .iter()
        .map(|argument| projected_expression_shape(flat, analysis, argument, values))
        .collect::<Result<Vec<_>, _>>()?;
    let input_values = analysis.proven_input_values(name.var_name(), args, values);
    let call = project_regular_call(name, callee, &inputs, &input_values, span)?;
    let Some(certificate) = analysis.certificate(&call.specialization) else {
        return Err(CertificateError::NeedResult(call.specialization, span));
    };
    Ok((call, certificate))
}

/// A default that calls an ordinary function can size colon fields only once
/// the callee's exact result certificate is available. Ask the scheduler for
/// that certificate without walking either call's body.
fn record_binding_result(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    value: &rumoca_core::FunctionParam,
    values: &ShapeEnvironment,
) -> Result<Option<HashMap<VarName, FunctionValueShape>>, CertificateError> {
    let Some(Expression::FunctionCall {
        name,
        args,
        is_constructor: false,
        span,
    }) = &value.default
    else {
        return Ok(None);
    };
    let fields = record_field_projections(value, flat);
    if !fields.iter().any(|(_, _, field)| has_colon(field)) {
        return Ok(None);
    }
    let callee = flat
        .functions
        .get(name.var_name())
        .ok_or_else(|| ToDaeError::unresolved_reference(name.as_str(), *span))?;
    let output = callee.outputs.first().ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "function result shape",
            format!("`{}` has no first result", name.as_str()),
            *span,
        )
    })?;
    if output.type_def_id != value.type_def_id {
        return Err(shape_error(value, "the call returns a different record type").into());
    }
    let (_, certificate) = certify_result_call(flat, analysis, callee, name, args, values, *span)?;
    let mut returned = HashMap::new();
    for (path, parent, field) in fields {
        if !has_colon(field) {
            continue;
        }
        let source_path = rebase_record_path(&path, &value.name, &output.name);
        let source_parent = rebase_record_path(&parent, &value.name, &output.name);
        if let Some(axes) = source_path
            .as_ref()
            .and_then(|source| certificate.values.runtime_axes(source))
        {
            returned.insert(path, FunctionValueShape::Runtime(axes.into()));
            continue;
        }
        let shape = source_path
            .as_ref()
            .and_then(|source| certificate.values.get(source))
            .zip(source_parent.and_then(|source| certificate.values.get(&source)))
            .and_then(|(field, parent)| field.get(parent.len()..))
            .ok_or_else(|| shape_error(field, "the call has no proven extent for this field"))?;
        returned.insert(path, FunctionValueShape::Fixed(shape.to_vec()));
    }
    Ok(Some(returned))
}

fn rebase_record_path(path: &VarName, source: &str, target: &str) -> Option<VarName> {
    let field = path.as_str().strip_prefix(source)?;
    Some(VarName::new(format!("{target}{field}")))
}
