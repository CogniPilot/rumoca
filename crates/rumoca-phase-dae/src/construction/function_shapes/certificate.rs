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
    let pending_locals = function
        .locals
        .iter()
        .filter_map(|local| local.def_id)
        .collect();
    let output_sources = RecordFieldSources {
        pending_locals: Some(&pending_locals),
        ..record_sources
    };
    let mut results = Vec::with_capacity(function.outputs.len());
    let mut deferred_records = Vec::new();
    for result in &function.outputs {
        if let Some(axes) =
            runtime_result_axes(flat, analysis, function, result, &assigned, &values)?
        {
            values.bind_runtime_axes(VarName::new(&result.name), axes.clone());
            results.push(FunctionValueShape::Runtime(axes));
            continue;
        }
        let shape = resolve_declared_shape(result, None, Some(&function.body), &values)?;
        values.insert(VarName::new(&result.name), shape.clone());
        if let RecordFieldResolution::AfterLocals =
            bind_record_value(flat, analysis, result, output_sources, &mut values)?
        {
            deferred_records.push(result);
        }
        results.push(FunctionValueShape::Fixed(shape));
    }
    for local in &function.locals {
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

fn runtime_result_axes(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    function: &rumoca_core::Function,
    output: &rumoca_core::FunctionParam,
    assigned: &HashSet<String>,
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, CertificateError> {
    if let Some(axes) = super::mat_read::reader_result_axes(flat, function, output, values)? {
        return Ok(Some(axes));
    }
    let matched =
        runtime_record_fields::matching_fill_result_axes(flat, function, output, assigned, values)?;
    if matched.is_some() {
        return Ok(matched);
    }
    runtime_value_axes(flat, analysis, output, &function.body, values)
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
            Some(ProvenValue::IntegerRange { lower, upper }) if shape.is_empty() => {
                values.bind_integer_bounds(name, lower, upper);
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
    if let Some(axes) = runtime_value_axes(flat, analysis, local, sources.body, values)? {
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
    let shape = resolve_declared_shape(local, None, Some(sources.body), values)?;
    // MLS §12.2 admits a declared dimension "given by the input formal
    // parameters ... or by constant or parameter expressions", and MLS §12.4.4
    // makes a protected declaration equation the value that holds on function
    // entry. `Integer m = size(x, 1); Real phi[m];` is that rule read
    // literally, so a local's settled declaration value is bound before the
    // later locals whose extents read it — but only when the body never assigns
    // it, because a reassigned local has no single entry value to read.
    match local.default.as_ref() {
        Some(default) if shape.is_empty() && !sources.assigned.contains(&local.name) => {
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
    bind_record_value(flat, analysis, local, sources, values)?;
    Ok(())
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

/// A colon-sized value uses a descriptor if each whole-value source supplies
/// one. Element writes preserve the declaration and do not size it.
fn runtime_value_axes(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    value: &rumoca_core::FunctionParam,
    statements: &[rumoca_core::Statement],
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, CertificateError> {
    if !has_colon(value) {
        return Ok(None);
    }
    let mut sources = value
        .default
        .iter()
        .chain(expression_rules::whole_array_assignments(
            statements,
            &value.name,
        ));
    let Some(first) = sources.next() else {
        return Ok(None);
    };
    let source_axes = |source| runtime_source_axes(flat, analysis, source, values);
    let Some(actual) = source_axes(first)? else {
        return Ok(None);
    };
    let declared = runtime_record_fields::field_axes(value, values)?;
    runtime_record_fields::check_field_axes(value, &declared, &actual)?;
    for source in sources {
        let Some(actual) = source_axes(source)? else {
            return Ok(None);
        };
        runtime_record_fields::check_field_axes(value, &declared, &actual)?;
    }
    Ok(Some(declared))
}

fn runtime_source_axes(
    flat: &flat::Model,
    analysis: &FunctionShapeAnalysis,
    source: &Expression,
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, CertificateError> {
    if let Some(axes) = values.runtime_expression_axes(source)? {
        return Ok(Some(axes));
    }
    Ok(
        match ordinary_call_result_shape(flat, analysis, source, values)? {
            Some(FunctionValueShape::Runtime(axes)) => Some(axes),
            _ => None,
        },
    )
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
    let (call, certificate) = certify_result_call(analysis, callee, name, args, values, *span)?;
    Ok(Some(call_result_shape(
        certificate.results.first(),
        &call.prefix,
        name,
        *span,
    )?))
}

fn certify_result_call<'analysis>(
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
        .map(|argument| analysis.value_shape(argument, values))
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
    let (_, certificate) = certify_result_call(analysis, callee, name, args, values, *span)?;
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
