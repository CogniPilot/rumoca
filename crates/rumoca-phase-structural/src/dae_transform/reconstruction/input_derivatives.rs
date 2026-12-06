//! One checked reconstruction declaring derivative inputs.

use rumoca_ir_dae as dae;

use super::RebuildRequest;
use super::inert_states::rebuild_redeclared;
use crate::StructuralError;

pub(in super::super) fn rebuild_input_derivatives(
    model: &dae::Dae,
    inputs: &[u32],
) -> Result<dae::Dae, StructuralError> {
    rebuild_redeclared(
        model,
        RebuildRequest {
            input_derivatives: inputs,
            source_functions_only: true,
            ..Default::default()
        },
    )
}

/// `der(u)` for the input `u`: an input of the same type. Its default is
/// zero: unless the environment supplies it, `u` is taken as constant.
pub(super) fn declare_derivative_input<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    types: &[dae::ValueTypeId<'target>],
    input: u32,
) -> Result<(), dae::DaeConstructionError> {
    let variable = source
        .variable(source.variable_id(input as usize).expect("input exists"))
        .expect("input declaration resolves");
    let at = dae::DaeProvenance::generated(
        dae::DaeGeneration::IndexReduction,
        variable.declaration().span(),
    )?;
    let value_type = types[variable.value_type_id().index() as usize];
    let name = super::super::input_derivatives::derivative_name(variable.name());
    let dimensions = variable.value_type().dimensions().to_vec();
    let zero = target.expressions(|expressions| zeros(expressions, at, &dimensions))?;
    target.variables(|variables| {
        variables.input(
            name,
            value_type,
            dae::InputVariability::Continuous,
            at,
            dae::VariableAttributes {
                binding: Some(zero),
                causality: dae::VariableCausality::Input,
                declared_causality: dae::DeclaredCausality::Input,
                origin: dae::VariableOrigin::Generated,
                ..Default::default()
            },
        )
    })?;
    Ok(())
}

/// The zero of an array with `dimensions` (a scalar for none).
fn zeros<'target>(
    expressions: &mut dae::Expressions<'_, 'target>,
    at: dae::DaeProvenance,
    dimensions: &[u32],
) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
    let Some((&extent, inner)) = dimensions.split_first() else {
        return expressions.at(at).literal(dae::DaeLiteral::Real(0.0));
    };
    let elements = (0..extent)
        .map(|_| zeros(expressions, at, inner))
        .collect::<Result<Vec<_>, _>>()?;
    expressions.at(at).array(elements)
}
