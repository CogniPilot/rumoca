//! Expand the GALEC function interface once. Output bindings also own the names
//! that must be excluded from the function's local declarations.

use super::{
    dimensions, parameter_name, record_parameter_field_name, record_value_field_name, value_name,
};
use crate::lower::{GalecTargetError, Span, dae, gast, scalar_type};

pub(super) struct FunctionDeclarations {
    pub(super) parameters: Vec<gast::Parameter>,
    pub(super) locals: Vec<gast::VariableDeclaration>,
}

pub(super) fn function_declarations<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionView<'dae>,
) -> Result<FunctionDeclarations, GalecTargetError> {
    let mut parameters = Vec::new();
    for parameter in function.parameters() {
        append_parameter_declarations(view, parameter, &mut parameters)?;
    }
    let outputs_start = parameters.len();
    for value in function
        .values()
        .filter(|value| value.role() == dae::FunctionValueRole::Output)
    {
        append_output_declarations(view, value, &mut parameters)?;
    }
    let locals = function_locals(view, function, &parameters[outputs_start..])?;
    Ok(FunctionDeclarations { parameters, locals })
}

fn append_parameter_declarations<'dae>(
    view: dae::DaeView<'dae>,
    parameter: dae::FunctionParameterView<'dae>,
    declarations: &mut Vec<gast::Parameter>,
) -> Result<(), GalecTargetError> {
    let ty = view
        .value_type(parameter.value_type())
        .expect("checked function parameter type resolves");
    if !ty.is_record() {
        declarations.push(gast::Parameter {
            direction: gast::Direction::Input,
            decl: primitive_declaration(
                ty,
                parameter.name(),
                parameter_name(parameter)?,
                parameter.declaration().span(),
            )?,
        });
        return Ok(());
    }
    for ordinal in 0..ty.record_field_count() {
        let (field_name, field_type) = view
            .record_field(parameter.value_type(), ordinal)
            .expect("checked record parameter field resolves");
        let field_type = view
            .value_type(field_type)
            .expect("checked record parameter field type resolves");
        declarations.push(gast::Parameter {
            direction: gast::Direction::Input,
            decl: primitive_declaration(
                field_type,
                field_name,
                record_parameter_field_name(parameter, field_name)?,
                parameter.declaration().span(),
            )?,
        });
    }
    Ok(())
}

fn append_output_declarations<'dae>(
    view: dae::DaeView<'dae>,
    value: dae::FunctionValueView<'dae>,
    declarations: &mut Vec<gast::Parameter>,
) -> Result<(), GalecTargetError> {
    let ty = view
        .value_type(value.value_type())
        .expect("checked function output type resolves");
    if !ty.is_record() {
        declarations.push(gast::Parameter {
            direction: gast::Direction::Output,
            decl: primitive_declaration(
                ty,
                value.name(),
                value_name(value)?,
                value.declaration().span(),
            )?,
        });
        return Ok(());
    }
    for ordinal in 0..ty.record_field_count() {
        let (field_name, field_type) = view
            .record_field(value.value_type(), ordinal)
            .expect("checked record output field resolves");
        let field_type = view
            .value_type(field_type)
            .expect("checked record output field type resolves");
        declarations.push(gast::Parameter {
            direction: gast::Direction::Output,
            decl: primitive_declaration(
                field_type,
                field_name,
                record_value_field_name(value, field_name)?,
                value.declaration().span(),
            )?,
        });
    }
    Ok(())
}

fn function_locals<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionView<'dae>,
    outputs: &[gast::Parameter],
) -> Result<Vec<gast::VariableDeclaration>, GalecTargetError> {
    let is_output = |name: &gast::Name| outputs.iter().any(|output| &output.decl.name == name);
    let mut locals = Vec::new();
    for value in function
        .values()
        .filter(|value| value.role() == dae::FunctionValueRole::Local)
    {
        let ty = view
            .value_type(value.value_type())
            .expect("checked function value type resolves");
        if !ty.is_record() {
            let declaration = primitive_declaration(
                ty,
                value.name(),
                value_name(value)?,
                value.declaration().span(),
            )?;
            if !is_output(&declaration.name) {
                locals.push(declaration);
            }
            continue;
        }
        for ordinal in 0..ty.record_field_count() {
            let (field_name, field_type) = view
                .record_field(value.value_type(), ordinal)
                .expect("checked record field type resolves");
            let field_type = view
                .value_type(field_type)
                .expect("checked record field value type resolves");
            let declaration = gast::VariableDeclaration {
                ty: gast::TypeRef::Primitive(scalar_type(
                    field_type.scalar_type(),
                    field_name.as_str(),
                    value.declaration().span(),
                )?),
                name: record_value_field_name(value, field_name)?,
                dimensions: dimensions(field_type.dimensions()),
                range: gast::RangeAttributes::default(),
                span: value.declaration().span(),
            };
            if !is_output(&declaration.name) {
                locals.push(declaration);
            }
        }
    }
    Ok(locals)
}

fn primitive_declaration(
    ty: &dae::ValueType,
    source_name: &rumoca_core::VarName,
    name: gast::Name,
    span: Span,
) -> Result<gast::VariableDeclaration, GalecTargetError> {
    Ok(gast::VariableDeclaration {
        ty: gast::TypeRef::Primitive(scalar_type(ty.scalar_type(), source_name.as_str(), span)?),
        name,
        dimensions: dimensions(ty.dimensions()),
        range: gast::RangeAttributes::default(),
        span,
    })
}
