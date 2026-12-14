//! Runtime extents of primitive tensors in function specializations.

use super::*;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(in crate::construction) enum FunctionValueShape {
    Fixed(ValueShape),
    Runtime(Box<[ExtentConstraint]>),
}

impl FunctionValueShape {
    pub(in crate::construction) fn fixed(&self) -> Option<&ValueShape> {
        match self {
            Self::Fixed(shape) => Some(shape),
            Self::Runtime(_) => None,
        }
    }

    pub(super) fn into_fixed(self, span: Span) -> Result<ValueShape, ToDaeError> {
        match self {
            Self::Fixed(shape) => Ok(shape),
            Self::Runtime(_) => Err(ToDaeError::unsupported_flat(
                "function result shape",
                "this expression requires fixed extents but the call returns a runtime tensor",
                span,
            )),
        }
    }

    pub(super) fn rank(&self) -> usize {
        match self {
            Self::Fixed(shape) => shape.len(),
            Self::Runtime(axes) => axes.len(),
        }
    }
}

pub(super) fn call_result_shape(
    result: Option<&FunctionValueShape>,
    prefix: &[u32],
    name: &rumoca_core::Reference,
    span: Span,
) -> Result<FunctionValueShape, ToDaeError> {
    match result {
        Some(FunctionValueShape::Fixed(shape)) => Ok(FunctionValueShape::Fixed(
            prefix.iter().chain(shape).copied().collect(),
        )),
        Some(FunctionValueShape::Runtime(axes)) if prefix.is_empty() => {
            Ok(FunctionValueShape::Runtime(axes.clone()))
        }
        Some(FunctionValueShape::Runtime(_)) => Err(ToDaeError::unsupported_flat(
            "function result shape",
            format!(
                "`{}` has a runtime tensor result in a vectorized call",
                name.as_str()
            ),
            span,
        )),
        None => Err(ToDaeError::unsupported_flat(
            "function result shape",
            format!("`{}` has no first result", name.as_str()),
            span,
        )),
    }
}

impl ShapeEnvironment {
    pub(in crate::construction) fn runtime_expression_axes(
        &self,
        expression: &Expression,
    ) -> Result<Option<Box<[ExtentConstraint]>>, ToDaeError> {
        if !self.is_specialization() {
            return Ok(None);
        }
        if let Some(axes) = self.runtime_operand_axes(expression) {
            return Ok(Some(axes.into()));
        }
        Ok(fill_axes(expression, self)?.filter(|axes| axes.contains(&ExtentConstraint::Flexible)))
    }

    pub(super) fn runtime_operand_axes(
        &self,
        expression: &Expression,
    ) -> Option<&[ExtentConstraint]> {
        self.runtime_axes(whole_value_reference(expression)?.var_name())
    }

    pub(in crate::construction) fn runtime_axes(
        &self,
        name: &VarName,
    ) -> Option<&[ExtentConstraint]> {
        match self.shapes.get(name)? {
            FunctionValueShape::Runtime(axes) => Some(axes),
            FunctionValueShape::Fixed(_) => None,
        }
    }

    pub(super) fn bind_runtime_axes(&mut self, name: VarName, axes: Box<[ExtentConstraint]>) {
        self.slice_binders.remove(&name);
        self.slice_constants.remove(&name);
        self.values.remove_parameter(name.as_str());
        self.integer_bounds.remove(&name);
        self.dimension_extents.remove(&name);
        self.shapes.insert(name, FunctionValueShape::Runtime(axes));
    }
}

pub(super) fn whole_value_reference(expression: &Expression) -> Option<&rumoca_core::Reference> {
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return None;
    };
    (subscripts.is_empty() && name.parts().iter().all(|part| part.subs.is_empty())).then_some(name)
}

pub(super) fn field_axes(
    field: &rumoca_core::FunctionParam,
    values: &ShapeEnvironment,
) -> Result<Box<[ExtentConstraint]>, ToDaeError> {
    field
        .dimensions()
        .iter()
        .copied()
        .enumerate()
        .map(|(axis, extent)| declared_axis(field, axis, extent, values))
        .collect()
}

/// A declared axis that reads an Integer input is sized by construction when
/// every full write uses that same input as the corresponding `fill` length.
/// The checked `fill` retains the runtime extent in its result descriptor.
pub(super) fn matching_fill_result_axes(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    result: &rumoca_core::FunctionParam,
    assigned: &HashSet<String>,
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, ToDaeError> {
    if !result
        .shape_expr
        .iter()
        .any(|axis| matches!(axis, Subscript::Expr { .. }))
    {
        return Ok(None);
    }
    let Some(sources) = direct_result_sources(function, result) else {
        return Ok(None);
    };
    let mut declared = Vec::with_capacity(result.dimensions().len());
    let mut matches_runtime_formal = false;
    for (axis, extent) in result.dimensions().iter().copied().enumerate() {
        let constraint = match declared_axis(result, axis, extent, values) {
            Ok(constraint) => constraint,
            Err(_)
                if matches_all_fill_lengths(flat, function, result, assigned, &sources, axis) =>
            {
                matches_runtime_formal = true;
                ExtentConstraint::Flexible
            }
            Err(_) => return Ok(None),
        };
        declared.push(constraint);
    }
    if !matches_runtime_formal {
        return Ok(None);
    }
    for source in sources {
        let Some(actual) = values.runtime_expression_axes(source)? else {
            return Ok(None);
        };
        check_field_axes(result, &declared, &actual)?;
    }
    Ok(Some(declared.into_boxed_slice()))
}

fn direct_result_sources<'function>(
    function: &'function rumoca_core::Function,
    result: &'function rumoca_core::FunctionParam,
) -> Option<Vec<&'function Expression>> {
    let mut sources = result.default.iter().collect::<Vec<_>>();
    for statement in &function.body {
        if !assigned_function_targets(std::slice::from_ref(statement)).contains(&result.name) {
            continue;
        }
        let source = expression_rules::whole_array_assignments(
            std::slice::from_ref(statement),
            &result.name,
        )
        .next()?;
        sources.push(source);
    }
    (!sources.is_empty()).then_some(sources)
}

fn matches_all_fill_lengths(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    result: &rumoca_core::FunctionParam,
    assigned: &HashSet<String>,
    sources: &[&Expression],
    axis: usize,
) -> bool {
    let Some(Subscript::Expr { expr, .. }) = result.shape_expr.get(axis) else {
        return false;
    };
    let Some(def_id) = whole_value_reference(expr).and_then(rumoca_core::Reference::target_def_id)
    else {
        return false;
    };
    let immutable_integer_input = function.inputs.iter().any(|input| {
        input.def_id == Some(def_id)
            && input.dimensions().is_empty()
            && !assigned.contains(&input.name)
            && effective_function_scalar_type(flat, input) == Some(dae::ScalarType::Integer)
    });
    immutable_integer_input
        && sources.iter().all(|source| {
            let Expression::BuiltinCall {
                function: BuiltinFunction::Fill,
                args,
                ..
            } = source
            else {
                return false;
            };
            args.get(axis + 1)
                .and_then(whole_value_reference)
                .and_then(rumoca_core::Reference::target_def_id)
                == Some(def_id)
        })
}

pub(super) fn fixed_size(
    axes: &[ExtentConstraint],
    axis: usize,
    span: Span,
) -> Result<i64, ToDaeError> {
    match axes.get(axis) {
        Some(ExtentConstraint::Fixed(extent)) => Ok(i64::from(*extent)),
        Some(ExtentConstraint::Flexible) => Err(ToDaeError::unsupported_flat(
            "function shape proof",
            format!("size reads runtime extent on axis {}", axis + 1),
            span,
        )),
        None => Err(ToDaeError::unsupported_flat(
            "function shape proof",
            format!("size axis {} exceeds rank {}", axis + 1, axes.len()),
            span,
        )),
    }
}

/// Keep the declared constraints for one direct scalar-element `fill` value.
/// A settled length gives an exact axis. All other lengths retain their
/// evaluation in the function, where the tensor operation checks them.
pub(super) fn fill_axes(
    operand: &Expression,
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, ToDaeError> {
    let Expression::BuiltinCall {
        function: BuiltinFunction::Fill,
        args,
        ..
    } = operand
    else {
        return Ok(None);
    };
    let [element, extents @ ..] = args.as_slice() else {
        return Ok(None);
    };
    if extents.is_empty() || binding_expression_shape(element, values).as_deref() != Some(&[]) {
        return Ok(None);
    }
    extents
        .iter()
        .map(|extent| fill_axis(extent, values))
        .collect::<Result<Box<[_]>, _>>()
        .map(Some)
}

fn fill_axis(
    expression: &Expression,
    values: &ShapeEnvironment,
) -> Result<ExtentConstraint, ToDaeError> {
    let span = expression_span(expression)?;
    let Ok(extent) = evaluate_shape_integer(expression, values) else {
        return Ok(ExtentConstraint::Flexible);
    };
    u32::try_from(extent)
        .map(ExtentConstraint::Fixed)
        .map_err(|_| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                format!("fill extent `{extent}` is invalid"),
                span,
            )
        })
}

pub(super) fn check_field_axes(
    field: &rumoca_core::FunctionParam,
    declared: &[ExtentConstraint],
    actual: &[ExtentConstraint],
) -> Result<(), ToDaeError> {
    if declared.len() != actual.len() {
        return Err(shape_error(
            field,
            format!(
                "declared rank {} does not match value rank {}",
                declared.len(),
                actual.len()
            ),
        ));
    }
    for (axis, (&declared, &actual)) in declared.iter().zip(actual).enumerate() {
        if let (ExtentConstraint::Fixed(expected), ExtentConstraint::Fixed(actual)) =
            (declared, actual)
            && expected != actual
        {
            return Err(shape_error(
                field,
                format!(
                    "axis {} requires extent {expected} but the value proves {actual}",
                    axis + 1
                ),
            ));
        }
    }
    Ok(())
}
