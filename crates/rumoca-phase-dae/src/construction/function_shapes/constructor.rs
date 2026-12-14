//! Checked field shapes of record constructor calls.

use super::*;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct ConstructorShapeKey {
    function: VarName,
    inputs: Vec<FunctionValueShape>,
    input_values: Vec<Option<ProvenValue>>,
}

impl FunctionShapeAnalysis {
    pub(in crate::construction) fn constructor_field_shapes(
        &self,
        name: &rumoca_core::Reference,
        arguments: &[Expression],
        values: &ShapeEnvironment,
    ) -> Option<&[FunctionValueShape]> {
        let inputs = arguments
            .iter()
            .map(|argument| match values.runtime_expression_axes(argument)? {
                Some(axes) => Ok(FunctionValueShape::Runtime(axes)),
                None => self.value_shape(argument, values),
            })
            .collect::<Result<Vec<_>, _>>()
            .ok()?;
        let function = name.var_name().clone();
        let input_values = self.proven_input_values(&function, arguments, values);
        self.constructor_fields_by_key
            .get(&ConstructorShapeKey {
                function,
                inputs,
                input_values,
            })
            .map(Vec::as_slice)
    }
}

impl ShapeAnalyzer<'_> {
    pub(super) fn discover_constructor(
        &mut self,
        name: &rumoca_core::Reference,
        arguments: &[Expression],
        span: Span,
        values: &ShapeEnvironment,
    ) -> Result<ValueShape, ToDaeError> {
        let constructor = exact_constructor(self.flat, name, arguments.len(), span)?;
        let mut inputs = Vec::with_capacity(arguments.len());
        let mut fields = Vec::with_capacity(arguments.len());
        // MLS §12.6 makes the fields the constructor's inputs, and MLS §12.2
        // lets a later input's extent read an earlier one (`Integer nc;
        // Real a[nc];`), so each settled scalar argument is bound by its
        // field's name for the fields after it.
        let mut scope: Option<ShapeEnvironment> = None;
        for (parameter, argument) in constructor.inputs.iter().zip(arguments) {
            let actual = if let Some(axes) = values.runtime_expression_axes(argument)? {
                self.discover_runtime_constructor_operand(argument, values)?;
                FunctionValueShape::Runtime(axes)
            } else {
                self.discover_value_shape(argument, values)?
            };
            inputs.push(actual.clone());
            let actual = match actual {
                FunctionValueShape::Fixed(shape) => shape,
                FunctionValueShape::Runtime(actual) => {
                    let declared = runtime_record_fields::field_axes(
                        parameter,
                        scope.as_ref().unwrap_or(values),
                    )?;
                    runtime_record_fields::check_field_axes(parameter, &declared, &actual)?;
                    fields.push(FunctionValueShape::Runtime(declared));
                    continue;
                }
            };
            fields.push(FunctionValueShape::Fixed(resolve_declared_shape(
                parameter,
                Some(&actual),
                None,
                scope.as_ref().unwrap_or(values),
            )?));
            if let Some(value) = actual
                .is_empty()
                .then(|| values.fold_value(argument))
                .flatten()
                .filter(is_scalar_value)
            {
                scope
                    .get_or_insert_with(|| values.clone())
                    .bind_scalar_value(VarName::new(&parameter.name), value);
            }
        }
        let function = name.var_name().clone();
        let input_values = self.keyed_input_values(&function, arguments, values, span);
        let key = ConstructorShapeKey {
            function,
            inputs,
            input_values,
        };
        if let Some(previous) = self
            .analysis
            .constructor_fields_by_key
            .insert(key, fields.clone())
            && previous != fields
        {
            return Err(ToDaeError::unsupported_flat(
                "record constructor",
                "one constructor specialization resolved to inconsistent field shapes",
                span,
            ));
        }
        Ok(Vec::new())
    }

    fn discover_runtime_constructor_operand(
        &mut self,
        argument: &Expression,
        values: &ShapeEnvironment,
    ) -> Result<(), ToDaeError> {
        let Expression::BuiltinCall { args, .. } = argument else {
            return Ok(());
        };
        for operand in args {
            self.discover_expression(operand, values)?;
        }
        Ok(())
    }
}

fn exact_constructor<'flat>(
    flat: &'flat flat::Model,
    name: &rumoca_core::Reference,
    arity: usize,
    span: Span,
) -> Result<&'flat rumoca_core::Function, ToDaeError> {
    let constructor = flat
        .functions
        .get(name.var_name())
        .ok_or_else(|| ToDaeError::unresolved_reference(name.as_str(), span))?;
    if !constructor.is_constructor {
        return Err(ToDaeError::unsupported_flat(
            "record constructor",
            format!("`{}` is not constructor metadata", name.as_str()),
            span,
        ));
    }
    let expected = constructor.instance_id.ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "record constructor",
            format!(
                "`{}` constructor table entry has no exact function instance metadata",
                name.as_str()
            ),
            span,
        )
    })?;
    let resolved = name.resolved_function().ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "record constructor",
            format!(
                "`{}` is marked as a constructor without exact resolved function metadata",
                name.as_str()
            ),
            span,
        )
    })?;
    if resolved.instance_id != expected {
        return Err(ToDaeError::unsupported_flat(
            "record constructor",
            format!(
                "`{}` resolves to function instance {}, which is not constructor metadata",
                name.as_str(),
                resolved.instance_id.index()
            ),
            span,
        ));
    }
    if constructor.inputs.len() != arity {
        return Err(ToDaeError::unsupported_flat(
            "record constructor",
            format!(
                "`{}` expects {} fields but receives {}",
                name.as_str(),
                constructor.inputs.len(),
                arity
            ),
            span,
        ));
    }
    Ok(constructor)
}
