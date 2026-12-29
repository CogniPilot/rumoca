//! The exact shape rule for each expression form a function scope may contain.
//!
//! Every rule reads one [`ShapeEnvironment`] and either proves an exact shape
//! or reports the operand it could not prove. Nothing here approximates: MLS
//! §12.2 makes a constructed function's extents part of its identity, so a
//! widened or defaulted shape would be a wrong DAE function rather than a
//! deferred question.

use super::*;

impl FunctionShapeAnalysis {
    pub(super) fn value_shape(
        &self,
        expression: &Expression,
        values: &ShapeEnvironment,
    ) -> Result<FunctionValueShape, ToDaeError> {
        let mut resolve = |name: &rumoca_core::Reference,
                           arguments: &[Expression],
                           is_constructor: bool,
                           values: &ShapeEnvironment,
                           span: Span| {
            if is_constructor {
                return self
                    .constructor_expression_shape(name, span)
                    .map(FunctionValueShape::Fixed);
            }
            reject_function_partial_application(
                self.declared_input_counts.get(name.var_name()).copied(),
                name,
                arguments,
                span,
            )?;
            let call = self.call_certificate(name, arguments, values, span)?;
            call_result_shape(
                self.certificate(&call.specialization)
                    .and_then(|certificate| certificate.results.first()),
                &call.prefix,
                name,
                span,
            )
        };
        expression_value_shape(expression, values, &mut resolve)
    }
}

/// The shape this scope proves for `expression` without minting anything.
///
/// `None` means "not proven here", which is a valid answer rather than an
/// error: the caller is checking a statement MLS §11.5 does not execute, so it
/// owns no specialization for a callee and no proof of an extent only the
/// unexecuted path settles. Every function call is therefore refused a result
/// shape ([`reject_shape_call`]) instead of being specialized.
pub(in crate::construction) fn call_free_expression_shape(
    expression: &Expression,
    values: &ShapeEnvironment,
) -> Option<ValueShape> {
    expression_shape(expression, values, &mut reject_shape_call).ok()
}

pub(super) fn whole_array_assignment<'body>(
    statement: &'body rumoca_core::Statement,
    name: &str,
) -> Option<&'body Expression> {
    let rumoca_core::Statement::Assignment { comp, value, .. } = statement else {
        return None;
    };
    let [part] = comp.parts() else {
        return None;
    };
    (part.ident == name && part.subs.is_empty()).then_some(value)
}

/// MLS §11.5 and §12.4.5. A conditional introduces no new binders. Check
/// every possible source of the array in the same specialization that
/// discovers its calls. The separate definedness proof owns missing writes.
pub(super) fn whole_array_assignments<'body>(
    statements: &'body [rumoca_core::Statement],
    name: &str,
    scope: &ShapeEnvironment,
) -> Vec<&'body Expression> {
    let mut sources = Vec::new();
    let mut pending = vec![statements.iter()];
    while let Some(items) = pending.last_mut() {
        let Some(statement) = items.next() else {
            pending.pop();
            continue;
        };
        if let Some(value) = whole_array_assignment(statement, name) {
            sources.push(value);
        } else if let rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } = statement
        {
            let fallback = else_block.as_deref().unwrap_or_default();
            match proven_conditional_branch(cond_blocks, scope) {
                Some(Some(index)) => pending.push(cond_blocks[index].stmts.iter()),
                Some(None) => pending.push(fallback.iter()),
                None => {
                    pending.push(fallback.iter());
                    pending.extend(cond_blocks.iter().rev().map(|block| block.stmts.iter()));
                }
            }
        }
    }
    sources
}

/// The shape this scope proves for one assignment target, after its subscripts.
///
/// MLS §11.2.1 writes the left-hand side as a component reference with
/// subscripts, so the target's shape is the declared shape with those
/// subscripts applied. Each surviving declaration axis keeps its position
/// in that declaration. An index array introduces its own axes instead.
pub(in crate::construction) fn call_free_target_shape<T>(
    component: &rumoca_core::ComponentReference,
    values: &ShapeEnvironment,
    project: impl Fn(u32, Option<usize>) -> T,
) -> Option<Vec<T>> {
    let [target] = component.parts() else {
        return None;
    };
    let declared = values.get(&VarName::new(&target.ident))?.clone();
    project_subscripts(
        declared,
        &target.subs,
        values,
        &mut reject_shape_call,
        project,
    )
    .ok()
}

/// The result shape of one call, with its arguments shaped in `scope`: the
/// environment of the call site, which inside an MLS §10.4.1 comprehension
/// binds the comprehension indices.
/// Construction can suspend a proof until a callee's result is available.
/// Consumers of completed proofs have only the normal diagnostic channel.
pub(super) type FunctionResultShape<'scope, E> = dyn FnMut(
        &rumoca_core::Reference,
        &[Expression],
        bool,
        &ShapeEnvironment,
        Span,
    ) -> Result<FunctionValueShape, E>
    + 'scope;

pub(super) fn expression_value_shape<E: From<ToDaeError>>(
    expression: &Expression,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
) -> Result<FunctionValueShape, E> {
    if let Some(axes) = values.runtime_operand_axes(expression) {
        return Ok(FunctionValueShape::Runtime(axes.into()));
    }
    if let Expression::FunctionCall {
        name,
        args,
        is_constructor,
        ..
    } = expression
        && !(*is_constructor && name.as_str().starts_with("__rumoca_named_arg__."))
    {
        return function_result(
            name,
            args,
            *is_constructor,
            values,
            expression_span(expression)?,
        );
    }
    expression_shape(expression, values, function_result).map(FunctionValueShape::Fixed)
}

fn reference_shape<E: From<ToDaeError>>(
    name: &rumoca_core::Reference,
    subscripts: &[Subscript],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    if let Some(axes) = values.runtime_axes(name.var_name()) {
        return runtime_selection_shape(axes, subscripts, values, function_result, span);
    }
    let unresolved = || ToDaeError::unresolved_reference(name.as_str(), span);
    let shape = if values.is_source_comprehension_binder(name) {
        Vec::new()
    } else if values.is_enumeration_literal_name(name.var_name()) {
        values
            .is_enumeration_literal(name)
            .then(Vec::new)
            .ok_or_else(unresolved)?
    } else {
        values
            .get(name.var_name())
            .cloned()
            .ok_or_else(unresolved)?
    };
    apply_subscripts(shape, subscripts, values, function_result)
}

pub(super) fn expression_shape<E: From<ToDaeError>>(
    expression: &Expression,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
) -> Result<ValueShape, E> {
    let span = expression_span(expression)?;
    match expression {
        Expression::Literal { .. } => Ok(Vec::new()),
        Expression::VarRef {
            name, subscripts, ..
        } => reference_shape(name, subscripts, values, function_result, span),
        Expression::Index {
            base, subscripts, ..
        } => {
            if let Some(axes) = values.runtime_expression_axes(base)? {
                return runtime_selection_shape(&axes, subscripts, values, function_result, span);
            }
            let shape = expression_shape(base, values, function_result)?;
            apply_subscripts(shape, subscripts, values, function_result)
        }
        Expression::Unary { rhs, .. } => expression_shape(rhs, values, function_result),
        Expression::Binary { op, lhs, rhs, .. } => {
            let lhs = expression_shape(lhs, values, function_result)?;
            let rhs = expression_shape(rhs, values, function_result)?;
            binary_shape(op.clone(), lhs, rhs, span).map_err(E::from)
        }
        Expression::BuiltinCall { function, args, .. } => {
            builtin_shape(*function, args, values, function_result, span)
        }
        Expression::StringConversion { value, format, .. } => {
            string_conversion_shape(value, format, values, function_result, span)
        }
        Expression::FunctionCall {
            name,
            args,
            is_constructor,
            ..
        } if *is_constructor && name.as_str().starts_with("__rumoca_named_arg__.") => {
            let [value] = args.as_slice() else {
                return Err(invalid_shape(
                    "named argument wrapper must contain one value",
                    span,
                ));
            };
            expression_shape(value, values, function_result)
        }
        Expression::FunctionCall {
            name,
            args,
            is_constructor,
            ..
        } => function_result(name, args, *is_constructor, values, span)?
            .into_fixed(span)
            .map_err(E::from),
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let expected = expression_shape(else_branch, values, function_result)?;
            for (_, value) in branches {
                let found = expression_shape(value, values, function_result)?;
                require_same_shape(&expected, &found, span)?;
            }
            Ok(expected)
        }
        Expression::Array { elements, kind, .. } => {
            if let Some(axis) = kind.concatenation_axis() {
                promoted_concatenation_shape(axis, elements, values, function_result, span)
            } else {
                array_expression_shape(elements, values, function_result, span)
            }
        }
        Expression::Range {
            start, step, end, ..
        } => {
            if let Some(plan) = super::super::affine_slices::plan(expression, values) {
                return Ok(vec![plan.extent]);
            }
            range_expression_shape(start, step.as_deref(), end, values, span).map_err(E::from)
        }
        Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => comprehension_expression_shape(
            expr,
            indices,
            filter.as_deref(),
            values,
            function_result,
            span,
        ),
        Expression::FieldAccess { .. } => {
            field_access_shape(expression, values, function_result, span)
        }
        Expression::Tuple { .. } | Expression::Empty { .. } | Expression::CallResult { .. } => {
            Err(unshaped_expression_form(expression, span).into())
        }
    }
}

/// Exact shape of a structural record field access.
///
/// A symbolically indexed record-array projection consumes the occurrence plan
/// selected by scope, declaration chain, `DefId`, and `InstanceId`. Every other
/// structural access combines the recursively proven base shape with the exact
/// trailing dimensions retained for its field `DefId`. Neither route recovers
/// a field from spelling or from scalarized variable rows.
fn field_access_shape<E: From<ToDaeError>>(
    expression: &Expression,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let plans = values
        .record_array_fields()
        .ok_or_else(|| unshaped_expression_form(expression, span))?;
    if let Some(plan) = plans.get(expression) {
        return match plan {
            RecordArrayFieldPlan::MaterializedCoordinate { shape, .. } => {
                concrete_dimensions(shape, span, "record field coordinate").map_err(E::from)
            }
            RecordArrayFieldPlan::Projection {
                extents,
                shape,
                subscripts,
                ..
            } => {
                let mut projected = extents.dimensions().to_vec();
                projected.extend(concrete_dimensions(
                    shape,
                    span,
                    "record field projection element",
                )?);
                apply_subscripts(projected, subscripts, values, function_result)
            }
        };
    }

    let Expression::FieldAccess {
        base, field_def_id, ..
    } = expression
    else {
        unreachable!("field access shape is called only for field access")
    };
    let mut shape = expression_shape(base, values, function_result)?;
    let field_shape =
        plans
            .field_shape(*field_def_id)
            .ok_or_else(|| ToDaeError::MissingSemanticIdentity {
                identity: format!(
                    "MLS §12.2 record-field projection requires retained shape metadata for record field declaration {}",
                    field_def_id.index()
                ),
            })?;
    shape.extend(concrete_dimensions(
        field_shape,
        span,
        "record field declaration",
    )?);
    Ok(shape)
}

/// Name the construct behind an expression form that owns no checked shape.
///
/// A rejection that does not say *which* construct it refuses cannot be read as
/// a contract (SPEC_0008 acceptance-contract-before-rejection), so each form
/// reports itself rather than sharing one message.
///
/// `Tuple` and `Empty` are defensive: flatten lowers an
/// MLS §11.2.1.1 receiving list into `Statement::FunctionCall::outputs` and an
/// absent expression into no expression at all, so neither reaches a shape
/// query in the MSL cohort. They are still named rather than shared, because a
/// future producer that does emit one must read what was refused.
fn unshaped_expression_form(expression: &Expression, span: Span) -> ToDaeError {
    let detail = match expression {
        Expression::Tuple { .. } => {
            "an MLS §11.2.1.1 result tuple has no shape of its own; only its individual results do"
        }
        Expression::FieldAccess { .. } => {
            "MLS §12.2 record-field projection has no typed occurrence plan"
        }
        Expression::Empty { .. } => "an absent expression has no shape",
        Expression::CallResult { .. } => {
            "a shared record call has no shape of its own; only its fields do (MLS §12.2)"
        }
        _ => unreachable!("only the unshaped expression forms reach this rule"),
    };
    ToDaeError::unsupported_flat("function shape proof", detail, span)
}

fn string_conversion_shape<E: From<ToDaeError>>(
    value: &Expression,
    format: &rumoca_core::StringConversionFormat,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    if !expression_shape(value, values, function_result)?.is_empty() {
        return shape_mismatch(span);
    }
    for operand in format.operands() {
        if !expression_shape(operand, values, function_result)?.is_empty() {
            return shape_mismatch(span);
        }
    }
    Ok(Vec::new())
}

fn array_expression_shape<E: From<ToDaeError>>(
    elements: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let Some(first) = elements.first() else {
        return Ok(vec![0]);
    };
    let child = expression_shape(first, values, function_result)?;
    for element in &elements[1..] {
        let found = expression_shape(element, values, function_result)?;
        require_same_shape(&child, &found, span)?;
    }
    let count = u32::try_from(elements.len()).map_err(|_| {
        ToDaeError::unsupported_flat(
            "function shape proof",
            "array element count exceeds the DAE shape domain",
            span,
        )
    })?;
    Ok(std::iter::once(count).chain(child).collect())
}

fn promoted_concatenation_shape<E: From<ToDaeError>>(
    axis: usize,
    operands: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let shapes = operands
        .iter()
        .map(|operand| expression_shape(operand, values, function_result))
        .collect::<Result<Vec<_>, _>>()?;
    let rank = shapes.iter().map(Vec::len).max().unwrap_or(0).max(2);
    let promoted = shapes
        .into_iter()
        .map(|mut shape| {
            shape.resize(rank, 1);
            shape
        })
        .collect::<Vec<_>>();
    concatenate_proven_shapes(axis, &promoted, span).map_err(E::from)
}

fn concatenate_proven_shapes(
    axis: usize,
    shapes: &[ValueShape],
    span: Span,
) -> Result<ValueShape, ToDaeError> {
    let Some((first, rest)) = shapes.split_first() else {
        return Err(invalid_shape(
            "MLS §10.4.2.1 leaves an empty concatenation undefined",
            span,
        ));
    };
    let mut result = first.clone();
    for shape in rest {
        if shape.len() != result.len()
            || shape
                .iter()
                .zip(&result)
                .enumerate()
                .any(|(dimension, (found, expected))| dimension != axis && found != expected)
        {
            return shape_mismatch(span);
        }
        result[axis] = result[axis].checked_add(shape[axis]).ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "concatenation extent exceeds the DAE shape domain",
                span,
            )
        })?;
    }
    Ok(result)
}

/// The shape MLS §10.4.1 gives an array constructor with iterators.
///
/// The result has one dimension per iterator — the number of values that
/// iterator's range denotes, which [`specialized_comprehension_plan`] is the
/// single owner of — followed by the dimensions of the element expression. The
/// element is shaped in the scope MLS §10.4.1 opens, where each index is a
/// fresh scalar that shadows any enclosing coordinate of the same flat name,
/// and its shape is the same on every iteration because that scope binds the
/// indices as scalars rather than as any particular value.
fn comprehension_expression_shape<E: From<ToDaeError>>(
    body: &Expression,
    indices: &[rumoca_core::ComprehensionIndex],
    filter: Option<&Expression>,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let plan = specialized_comprehension_plan(indices, filter, values, span)?;
    let extents = plan.domain.extents().map_err(|error| {
        ToDaeError::unsupported_flat(
            "function shape proof",
            format!("array comprehension has an invalid compact domain: {error}"),
            span,
        )
    })?;
    let mut shape = Vec::with_capacity(extents.len());
    for extent in extents {
        shape.push(u32::try_from(extent).map_err(|_| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "array comprehension extent exceeds the DAE shape domain",
                span,
            )
        })?);
    }
    let mut scoped = values.clone();
    for index in indices.iter().rev() {
        scoped.bind_comprehension_index(index);
    }
    shape.extend(expression_shape(body, &scoped, function_result)?);
    Ok(shape)
}

fn range_expression_shape(
    start: &Expression,
    step: Option<&Expression>,
    end: &Expression,
    values: &ShapeEnvironment,
    span: Span,
) -> Result<ValueShape, ToDaeError> {
    let step = step
        .map(|step| evaluate_shape_integer(step, values))
        .transpose()?
        .unwrap_or(1);
    let bounds = evaluate_shape_integer(start, values)
        .and_then(|start| Ok((start, evaluate_shape_integer(end, values)?)));
    match bounds {
        Ok((start, end)) => Ok(vec![range_cardinality(start, step, end, span)?]),
        // MLS §10.4.1: the element count depends only on `end - start` and the
        // step, so bounds sharing an unproven term still have an exact extent.
        Err(error) => super::integer_bounds::exact_range_distance(start, end, values)
            .map(|distance| Ok(vec![range_cardinality(0, step, distance, span)?]))
            .unwrap_or(Err(error)),
    }
}

pub(super) fn reject_shape_call(
    name: &rumoca_core::Reference,
    _arguments: &[Expression],
    _is_constructor: bool,
    _scope: &ShapeEnvironment,
    span: Span,
) -> Result<FunctionValueShape, ToDaeError> {
    Err(invalid_shape(
        format!(
            "dependent extents cannot call runtime function `{}`",
            name.as_str()
        ),
        span,
    ))
}

fn builtin_shape<E: From<ToDaeError>>(
    function: BuiltinFunction,
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    if let Some(shape) = basic_builtin_shape(function, arguments, values, function_result, span) {
        return shape;
    }
    match function {
        BuiltinFunction::Initial if arguments.is_empty() => Ok(Vec::new()),
        BuiltinFunction::Edge | BuiltinFunction::Change if arguments.len() == 1 => {
            // The history-operator certificate independently proves the
            // selected reference, role and primitive type (MLS §3.7.5).
            let shape = expression_shape(&arguments[0], values, function_result)?;
            if shape.is_empty() {
                Ok(shape)
            } else {
                Err(invalid_shape(
                    format!("{} requires a scalar argument", function.name()),
                    span,
                ))
            }
        }
        BuiltinFunction::Vector => vector_shape(arguments, values, function_result, span),
        BuiltinFunction::Transpose => transpose_shape(arguments, values, function_result, span),
        BuiltinFunction::Diagonal => diagonal_shape(arguments, values, function_result, span),
        BuiltinFunction::OuterProduct => {
            outer_product_shape(arguments, values, function_result, span)
        }
        BuiltinFunction::Identity => identity_shape(arguments, values, function_result, span),
        BuiltinFunction::Fill => fill_shape(arguments, values, function_result, span),
        BuiltinFunction::Cross => cross_shape(arguments, values, function_result, span),
        BuiltinFunction::Cat => cat_shape(arguments, values, function_result, span),
        BuiltinFunction::Skew => skew_shape(arguments, values, function_result, span),
        BuiltinFunction::Smooth => arguments
            .get(1)
            .ok_or_else(|| {
                ToDaeError::unsupported_flat(
                    "function shape proof",
                    "smooth requires two arguments",
                    span,
                )
            })
            .map_err(E::from)
            .and_then(|value| expression_shape(value, values, function_result)),
        BuiltinFunction::Integer => scalar_integer_shape(arguments, values, function_result, span),
        BuiltinFunction::Min | BuiltinFunction::Max if arguments.len() == 1 => Ok(Vec::new()),
        BuiltinFunction::Der
        | BuiltinFunction::Pre
        | BuiltinFunction::Sample
        | BuiltinFunction::Clock
        | BuiltinFunction::Hold
        | BuiltinFunction::Previous
        | BuiltinFunction::SubSample
        | BuiltinFunction::SuperSample
        | BuiltinFunction::ShiftSample
        | BuiltinFunction::BackSample
        | BuiltinFunction::NoClock
        | BuiltinFunction::Abs
        | BuiltinFunction::Sign
        | BuiltinFunction::Sqrt
        | BuiltinFunction::Floor
        | BuiltinFunction::Ceil
        | BuiltinFunction::Sin
        | BuiltinFunction::Cos
        | BuiltinFunction::Tan
        | BuiltinFunction::Asin
        | BuiltinFunction::Acos
        | BuiltinFunction::Atan
        | BuiltinFunction::Sinh
        | BuiltinFunction::Cosh
        | BuiltinFunction::Tanh
        | BuiltinFunction::Exp
        | BuiltinFunction::Log
        | BuiltinFunction::Log10
        | BuiltinFunction::NoEvent => arguments
            .first()
            .ok_or_else(|| {
                ToDaeError::unsupported_flat(
                    "function shape proof",
                    format!("{} requires an argument", function.name()),
                    span,
                )
            })
            .map_err(E::from)
            .and_then(|value| expression_shape(value, values, function_result)),
        BuiltinFunction::Interval | BuiltinFunction::FirstTick => {
            scalar_interval_shape(arguments, span).map_err(E::from)
        }
        // MLS §3.7.4.5 `semiLinear` returns `if x >= 0 then positiveSlope*x else
        // negativeSlope*x`, so its shape is the common shape of its operands.
        BuiltinFunction::Atan2
        | BuiltinFunction::Div
        | BuiltinFunction::Mod
        | BuiltinFunction::Rem
        | BuiltinFunction::Min
        | BuiltinFunction::Max
        | BuiltinFunction::SemiLinear => {
            shared_operand_shape(function, arguments, values, function_result, span)
        }
        _ => Err(invalid_shape(
            format!("{} has no exact checked shape rule", function.name()),
            span,
        )),
    }
}

fn fill_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [value, extents @ ..] = arguments else {
        return Err(invalid_shape(
            "fill requires a value and at least one extent",
            span,
        ));
    };
    if extents.is_empty() {
        return Err(invalid_shape(
            "fill requires a value and at least one extent",
            span,
        ));
    }
    // MLS §10.3.3: the new axes come first and the value keeps its own.
    let value = expression_shape(value, values, function_result)?;
    let mut shape = extents
        .iter()
        .map(|extent| checked_builtin_extent(BuiltinFunction::Fill, extent, values, span))
        .collect::<Result<ValueShape, _>>()?;
    shape.extend(value);
    Ok(shape)
}

fn basic_builtin_shape<E: From<ToDaeError>>(
    function: BuiltinFunction,
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Option<Result<ValueShape, E>> {
    let result = match function {
        BuiltinFunction::Size if arguments.len() == 1 => {
            let rank = operand_rank(&arguments[0], values, function_result);
            rank.and_then(|rank| {
                u32::try_from(rank).map(|rank| vec![rank]).map_err(|_| {
                    E::from(ToDaeError::unsupported_flat(
                        "function shape proof",
                        "rank exceeds the DAE shape domain",
                        span,
                    ))
                })
            })
        }
        BuiltinFunction::Size if arguments.len() == 2 => {
            operand_rank(&arguments[0], values, function_result)
                .and_then(|_| expression_shape(&arguments[1], values, function_result))
                .map(|_| Vec::new())
        }
        BuiltinFunction::Sum if arguments.len() == 1 => {
            reduction_operand_shape(&arguments[0], values, function_result, span)
                .map(|_| Vec::new())
        }
        BuiltinFunction::Product if arguments.len() == 1 => {
            reduction_operand_shape(&arguments[0], values, function_result, span)
                .and_then(|shape| shape.into_fixed(span).map_err(E::from))
                .map(|_| Vec::new())
        }
        BuiltinFunction::Size | BuiltinFunction::Sum | BuiltinFunction::Product => {
            Err(invalid_shape(
                format!(
                    "{function:?} has invalid argument count {}",
                    arguments.len()
                ),
                span,
            ))
        }
        BuiltinFunction::Zeros | BuiltinFunction::Ones => arguments
            .iter()
            .map(|argument| checked_builtin_extent(function, argument, values, span))
            .collect::<Result<_, _>>()
            .map_err(E::from),
        _ => return None,
    };
    Some(result)
}

fn operand_rank<E: From<ToDaeError>>(
    operand: &Expression,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
) -> Result<usize, E> {
    expression_value_shape(operand, values, function_result).map(|shape| shape.rank())
}

/// A scalar reduction does not expose its operand's leading comprehension
/// extent. Validate the iterator expressions and body in lexical scope without
/// demanding a translation-time length here; function-loop normalization must
/// still prove and construct one fixed compact domain before DAE insertion.
fn reduction_operand_shape<E: From<ToDaeError>>(
    argument: &Expression,
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<FunctionValueShape, E> {
    let Expression::ArrayComprehension {
        expr,
        indices,
        filter,
        ..
    } = argument
    else {
        return expression_value_shape(argument, values, function_result);
    };
    let mut scoped = values.clone();
    for index in indices.iter().rev() {
        let Expression::Range {
            start, step, end, ..
        } = &index.range
        else {
            return Err(unshaped_expression_form(&index.range, span).into());
        };
        expression_shape(start, &scoped, function_result)?;
        if let Some(step) = step {
            expression_shape(step, &scoped, function_result)?;
        }
        expression_shape(end, &scoped, function_result)?;
        match index.binder {
            rumoca_core::IndexBinderProvenance::Source(_) => scoped.bind_comprehension_index(index),
            rumoca_core::IndexBinderProvenance::Generated => {
                scoped.bind_range_binder(VarName::new(&index.name), &index.range)
            }
        }
    }
    if let Some(filter) = filter {
        expression_shape(filter, &scoped, function_result)?;
    }
    expression_shape(expr, &scoped, function_result).map(FunctionValueShape::Fixed)
}

fn checked_builtin_extent(
    function: BuiltinFunction,
    argument: &Expression,
    values: &ShapeEnvironment,
    span: Span,
) -> Result<u32, ToDaeError> {
    let extent = evaluate_shape_integer(argument, values)?;
    u32::try_from(extent).map_err(|_| {
        ToDaeError::unsupported_flat(
            "function shape proof",
            format!("{} extent `{extent}` is invalid", function.name()),
            span,
        )
    })
}

/// MLS §10.4.4: `cat(dim, A, B, …)` concatenates the operands along `dim`,
/// summing their extent there while every other extent must match. The checked
/// rule here settles dimensions 1 and 2: the result extent along the selected
/// axis is the sum of the operand extents, and every other extent is shared.
fn cat_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [dimension, operands @ ..] = arguments else {
        return Err(invalid_shape(
            "cat requires a dimension and at least one operand",
            span,
        ));
    };
    let dimension = evaluate_shape_integer(dimension, values)?;
    if !(1..=2).contains(&dimension) || operands.is_empty() {
        return Err(invalid_shape(
            "cat has an exact checked shape only along dimensions 1 and 2",
            span,
        ));
    }
    let axis = usize::try_from(dimension - 1).expect("dimensions 1 and 2 fit usize");
    let mut result: Option<ValueShape> = None;
    let mut extent: u32 = 0;
    for operand in operands {
        let shape = expression_shape(operand, values, function_result)?;
        let Some(selected_extent) = shape.get(axis).copied() else {
            return shape_mismatch(span);
        };
        extent = extent.checked_add(selected_extent).ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "cat extent exceeds the DAE shape domain",
                span,
            )
        })?;
        match &result {
            None => result = Some(shape.clone()),
            Some(existing)
                if existing.len() == shape.len()
                    && existing
                        .iter()
                        .zip(&shape)
                        .enumerate()
                        .all(|(index, (left, right))| index == axis || left == right) => {}
            Some(_) => return shape_mismatch(span),
        }
    }
    let mut result = result.expect("cat proved at least one operand");
    result[axis] = extent;
    Ok(result)
}

/// MLS §10.3.2: one scalar or array with at most one non-unit dimension
/// reshapes to a vector whose extent is the checked product of all dimensions.
fn vector_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [argument] = arguments else {
        return Err(invalid_shape(
            format!("vector requires one argument, found {}", arguments.len()),
            span,
        ));
    };
    let dimensions = expression_shape(argument, values, function_result)?;
    if dimensions.iter().filter(|&&extent| extent > 1).count() > 1 {
        return shape_mismatch(span);
    }
    let extent = dimensions.iter().try_fold(1_u32, |product, extent| {
        product.checked_mul(*extent).ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "vector extent exceeds the DAE shape domain",
                span,
            )
        })
    })?;
    Ok(vec![extent])
}

/// MLS §10.3.5 / ARR-038: transpose requires rank two or greater and exchanges
/// only the first two extents of the compact operand shape.
fn transpose_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [argument] = arguments else {
        return Err(invalid_shape(
            format!("transpose requires one argument, found {}", arguments.len()),
            span,
        ));
    };
    let mut dimensions = expression_shape(argument, values, function_result)?;
    if dimensions.len() < 2 {
        return shape_mismatch(span);
    }
    dimensions.swap(0, 1);
    Ok(dimensions)
}

/// MLS §10.3.5 / ARR-041: a vector's one compact extent owns both axes of
/// the square diagonal matrix. The constructor retains the domain; it never
/// materializes the off-diagonal zeros as scalar expressions.
fn diagonal_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [argument] = arguments else {
        return Err(invalid_shape(
            format!(
                "diagonal requires one vector, found {} arguments",
                arguments.len()
            ),
            span,
        ));
    };
    let dimensions = expression_shape(argument, values, function_result)?;
    let [extent] = dimensions.as_slice() else {
        return shape_mismatch(span);
    };
    Ok(vec![*extent, *extent])
}

/// MLS §10.3.5 / ARR-042: the two vector domains become the two matrix axes
/// in source order. Unequal vector lengths are valid and remain compact.
fn outer_product_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [lhs, rhs] = arguments else {
        return Err(invalid_shape(
            format!(
                "outerProduct requires two vectors, found {} arguments",
                arguments.len()
            ),
            span,
        ));
    };
    let lhs_dimensions = expression_shape(lhs, values, function_result)?;
    let [lhs_extent] = lhs_dimensions.as_slice() else {
        return shape_mismatch(span);
    };
    let rhs_dimensions = expression_shape(rhs, values, function_result)?;
    let [rhs_extent] = rhs_dimensions.as_slice() else {
        return shape_mismatch(span);
    };
    Ok(vec![*lhs_extent, *rhs_extent])
}

/// MLS §10.3.3: one proven scalar Integer `n` owns an exact `n x n` result.
fn identity_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [extent] = arguments else {
        return Err(invalid_shape(
            "identity requires one scalar Integer extent",
            span,
        ));
    };
    if !expression_shape(extent, values, function_result)?.is_empty() {
        return shape_mismatch(span);
    }
    let extent = evaluate_shape_integer(extent, values)?;
    let extent = u32::try_from(extent).map_err(|_| {
        ToDaeError::unsupported_flat(
            "function shape proof",
            format!("identity extent `{extent}` is invalid"),
            span,
        )
    })?;
    Ok(vec![extent, extent])
}

/// MLS §10.3.5: `cross` is closed over two common numeric 3-vectors.
///
/// Scalar type compatibility is owned by typecheck and rechecked by the DAE
/// constructor. This scope proves only the exact rank/extents used to mint a
/// function specialization.
fn cross_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [lhs, rhs] = arguments else {
        return Err(invalid_shape("cross requires two 3-vector arguments", span));
    };
    let lhs = expression_shape(lhs, values, function_result)?;
    let rhs = expression_shape(rhs, values, function_result)?;
    if lhs == [3] && rhs == lhs {
        Ok(lhs)
    } else {
        shape_mismatch(span)
    }
}

/// MLS §10.3.5: `skew` maps exactly one Real 3-vector to a 3x3 matrix.
///
/// Scalar type is owned by typecheck and rechecked by the DAE constructor.
/// This scope proves the exact rank/extents used for function specialization.
fn skew_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [argument] = arguments else {
        return Err(invalid_shape("skew requires one 3-vector argument", span));
    };
    if expression_shape(argument, values, function_result)? == [3] {
        Ok(vec![3, 3])
    } else {
        shape_mismatch(span)
    }
}

/// The one shape every operand of an elementwise builtin must agree on.
fn shared_operand_shape<E: From<ToDaeError>>(
    function: BuiltinFunction,
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let Some((first, rest)) = arguments.split_first() else {
        return Err(invalid_shape(
            format!("{} requires arguments", function.name()),
            span,
        ));
    };
    let expected = expression_shape(first, values, function_result)?;
    for argument in rest {
        let found = expression_shape(argument, values, function_result)?;
        require_same_shape(&expected, &found, span)?;
    }
    Ok(expected)
}

fn scalar_interval_shape(arguments: &[Expression], span: Span) -> Result<ValueShape, ToDaeError> {
    if arguments.len() > 1 {
        return Err(invalid_shape(
            "interval accepts at most one inference operand",
            span,
        ));
    }
    Ok(Vec::new())
}

fn scalar_integer_shape<E: From<ToDaeError>>(
    arguments: &[Expression],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let [value] = arguments else {
        return Err(invalid_integer_shape(span).into());
    };
    let shape = expression_shape(value, values, function_result)?;
    if shape.is_empty() {
        Ok(shape)
    } else {
        Err(invalid_integer_shape(span).into())
    }
}

fn invalid_integer_shape(span: Span) -> ToDaeError {
    ToDaeError::unsupported_flat(
        "function shape proof",
        "integer requires one scalar argument",
        span,
    )
}

fn binary_shape(
    operator: OpBinary,
    lhs: ValueShape,
    rhs: ValueShape,
    span: Span,
) -> Result<ValueShape, ToDaeError> {
    match operator {
        OpBinary::Mul => rumoca_core::multiplication_dimensions(&lhs, &rhs)
            .map_or_else(|| shape_mismatch(span), Ok),
        OpBinary::Div => {
            if rhs.is_empty() {
                Ok(lhs)
            } else {
                shape_mismatch(span)
            }
        }
        OpBinary::MulElem | OpBinary::DivElem | OpBinary::ExpElem => {
            if lhs.is_empty() {
                Ok(rhs)
            } else if rhs.is_empty() || lhs == rhs {
                Ok(lhs)
            } else {
                shape_mismatch(span)
            }
        }
        OpBinary::Exp => {
            if rhs.is_empty() {
                Ok(lhs)
            } else {
                shape_mismatch(span)
            }
        }
        _ => {
            require_same_shape(&lhs, &rhs, span)?;
            Ok(lhs)
        }
    }
}

fn runtime_selection_shape<E: From<ToDaeError>>(
    axes: &[ExtentConstraint],
    subscripts: &[Subscript],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    span: Span,
) -> Result<ValueShape, E> {
    let unsupported = || {
        ToDaeError::unsupported_flat(
            "function shape proof",
            "runtime tensor selection requires scalar subscripts or whole fixed axes",
            span,
        )
    };
    if subscripts.len() != axes.len() {
        return Err(unsupported().into());
    }
    let mut dimensions = Vec::new();
    for (subscript, axis) in subscripts.iter().zip(axes) {
        match (subscript, axis) {
            (Subscript::Index { .. }, _) => {}
            (Subscript::Expr { expr, .. }, _)
                if expression_shape(expr, values, function_result)?.is_empty() => {}
            (Subscript::Colon { .. }, ExtentConstraint::Fixed(extent)) => dimensions.push(*extent),
            _ => return Err(unsupported().into()),
        }
    }
    Ok(dimensions)
}

/// MLS §10.5. A scalar subscript removes an axis at any value. A vector
/// subscript contributes its own extent. In either case the caller's shape
/// resolver proves the result type without executing the subscript.
fn apply_subscripts<E: From<ToDaeError>>(
    shape: ValueShape,
    subscripts: &[Subscript],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
) -> Result<ValueShape, E> {
    project_subscripts(shape, subscripts, values, function_result, |extent, _| {
        extent
    })
}

fn project_subscripts<T, E: From<ToDaeError>>(
    shape: ValueShape,
    subscripts: &[Subscript],
    values: &ShapeEnvironment,
    function_result: &mut FunctionResultShape<'_, E>,
    project: impl Fn(u32, Option<usize>) -> T,
) -> Result<Vec<T>, E> {
    let mut remaining = shape.into_iter().enumerate();
    let mut result = Vec::new();
    for subscript in subscripts {
        let (axis, source_extent) = remaining.next().ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "subscript count exceeds expression rank",
                subscript.span(),
            )
        })?;
        match subscript {
            Subscript::Index { value, span } => {
                if *value < 1
                    || u32::try_from(*value)
                        .ok()
                        .is_none_or(|value| value > source_extent)
                {
                    return Err(invalid_shape(
                        format!("literal index `{value}` is outside extent {source_extent}"),
                        *span,
                    ));
                }
            }
            Subscript::Colon { .. } => result.push(project(source_extent, Some(axis))),
            Subscript::Expr { expr, .. } => {
                let index_shape = expression_shape(expr, values, function_result)?;
                result.extend(index_shape.into_iter().map(|extent| project(extent, None)));
            }
        }
    }
    result.extend(remaining.map(|(axis, extent)| project(extent, Some(axis))));
    Ok(result)
}

fn require_same_shape(expected: &[u32], found: &[u32], span: Span) -> Result<(), ToDaeError> {
    if expected == found {
        Ok(())
    } else {
        shape_mismatch(span)
    }
}

fn invalid_shape<E: From<ToDaeError>>(detail: impl Into<String>, span: Span) -> E {
    ToDaeError::unsupported_flat("function shape proof", detail, span).into()
}

fn shape_mismatch<T, E: From<ToDaeError>>(span: Span) -> Result<T, E> {
    Err(invalid_shape("expression shapes are inconsistent", span))
}

fn range_cardinality(start: i64, step: i64, end: i64, span: Span) -> Result<u32, ToDaeError> {
    if step == 0 {
        return Err(invalid_shape("range step cannot be zero", span));
    }
    let distance = if step > 0 {
        end.checked_sub(start)
    } else {
        start.checked_sub(end)
    };
    let Some(distance) = distance else {
        return Err(invalid_shape("range cardinality overflowed", span));
    };
    if distance < 0 {
        return Ok(0);
    }
    let count = distance
        .checked_div(step.abs())
        .and_then(|count| count.checked_add(1))
        .and_then(|count| u32::try_from(count).ok())
        .ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "range cardinality exceeds the DAE shape domain",
                span,
            )
        })?;
    Ok(count)
}
