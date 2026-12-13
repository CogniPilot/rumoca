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

/// A colon-sized value whose whole-value sources all use the runtime
/// descriptor representation. Element writes preserve this declaration.
pub(super) fn runtime_value_axes(
    value: &rumoca_core::FunctionParam,
    statements: &[rumoca_core::Statement],
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, ToDaeError> {
    if !super::record_fields::has_colon(value) {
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
    let Some(actual) = values.runtime_expression_axes(first)? else {
        return Ok(None);
    };
    let declared = field_axes(value, values)?;
    check_field_axes(value, &declared, &actual)?;
    for source in sources {
        let Some(actual) = values.runtime_expression_axes(source)? else {
            return Ok(None);
        };
        check_field_axes(value, &declared, &actual)?;
    }
    Ok(Some(declared))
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
