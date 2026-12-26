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

impl ShapeEnvironment {
    /// A settled field shared by every record a bounded, immutable index
    /// can select. Only literal constructors enter the proof: forming the
    /// table cannot fault or require observing another call (MLS §12.6).
    pub(in crate::construction) fn uniform_record_field(
        &self,
        expression: &Expression,
        flat: &flat::Model,
        loop_binders: &HashSet<VarName>,
    ) -> Option<ProvenValue> {
        let Expression::FieldAccess {
            base, field_def_id, ..
        } = expression
        else {
            return None;
        };
        let Expression::Index {
            base, subscripts, ..
        } = base.as_ref()
        else {
            return None;
        };
        let [Subscript::Expr { expr, .. }] = subscripts.as_slice() else {
            return None;
        };
        let binder = runtime_record_fields::whole_value_reference(expr)?;
        if !loop_binders.contains(binder.var_name()) {
            return None;
        }
        let Expression::Array {
            elements,
            kind: rumoca_core::ArrayConstructor::Array,
            ..
        } = base.as_ref()
        else {
            return None;
        };
        let (lo, hi) = self.proven_integer_bounds(expr)?;
        let start = usize::try_from(lo.checked_sub(1)?).ok()?;
        let end = usize::try_from(hi).ok()?;
        let selected = elements.get(start..end)?;
        let value = self.proven_value(literal_field(flat, selected.first()?, *field_def_id)?)?;
        for (index, element) in elements.iter().enumerate() {
            let field = literal_field(flat, element, *field_def_id)?;
            if (start..end).contains(&index) && self.proven_value(field) != Some(value) {
                return None;
            }
        }
        Some(value)
    }
}

fn literal_field<'a>(
    flat: &flat::Model,
    record: &'a Expression,
    field: DefId,
) -> Option<&'a Expression> {
    let Expression::FunctionCall {
        name,
        args,
        span,
        is_constructor: true,
    } = record
    else {
        return None;
    };
    if !args
        .iter()
        .all(|arg| matches!(arg, Expression::Literal { .. }))
    {
        return None;
    }
    let constructor = exact_constructor(flat, name, args.len(), *span).ok()?;
    let ordinal = constructor
        .inputs
        .iter()
        .position(|input| input.def_id == Some(field))?;
    args.get(ordinal)
}
