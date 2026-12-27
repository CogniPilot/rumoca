//! First derivatives of the native 1D interpolation operator.

use std::collections::HashMap;

use rumoca_core::{DefId, Expression, FunctionDerivativeInput};
use rumoca_ir_dae::{self as dae, NativeTableOperator};
use rumoca_ir_flat as flat;

use super::{TableFamily, native_table_family};
use crate::construction::{
    ExternalArgumentPlan, ExternalFunctionPlan, FunctionPlan, FunctionShapeAnalysis,
    FunctionShapeCertificate, FunctionSpecializationKey, effective_function_scalar_type,
};

/// Different wrappers can denote the same native operation. The descriptor
/// selects the interpolation at each evaluation, including a zero slope on
/// constant segments. Reuse a reachable, checked slope entry for that handle
/// type without evaluating a tunable smoothness parameter at translation.
pub(in crate::construction) fn link_lookup_derivatives<'dae>(
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
    plans: &HashMap<FunctionSpecializationKey, FunctionPlan>,
    ids: &HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>,
    construction: &mut dae::DaeConstruction<'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let certificates = shapes.certificates();
    let mut slopes = HashMap::new();
    for link in shapes.derivatives() {
        if link.previous.is_some() {
            continue;
        }
        let target = &certificates[link.target];
        if let Some((NativeTableOperator::Slope, handle)) =
            direct_operator(flat, target, &plans[&target.key])
        {
            slopes.entry(handle).or_insert(ids[&target.key]);
        }
    }
    if slopes.is_empty() {
        return Ok(());
    }
    for source in certificates {
        let function = &flat.functions[&source.key.function];
        if !function.derivatives.is_empty() {
            continue;
        }
        let Some((NativeTableOperator::Lookup, handle)) =
            direct_operator(flat, source, &plans[&source.key])
        else {
            continue;
        };
        if let Some(&target) = slopes.get(&handle) {
            let at = dae::DaeProvenance::source(function.span)?;
            construction.functions(|functions| {
                functions.first_derivative(
                    ids[&source.key],
                    target,
                    [FunctionDerivativeInput::Differentiate; 3],
                    0,
                    at,
                )
            })?;
        }
    }
    Ok(())
}

fn direct_operator(
    flat: &flat::Model,
    shape: &FunctionShapeCertificate,
    plan: &FunctionPlan,
) -> Option<(NativeTableOperator, DefId)> {
    let FunctionPlan::External(external) = plan else {
        return None;
    };
    let operator = NativeTableOperator::from_table_1d_symbol(external.symbol.as_str())?;
    let arity = match operator {
        NativeTableOperator::Lookup => 3,
        NativeTableOperator::Slope => 4,
        _ => return None,
    };
    let function = &flat.functions[&shape.key.function];
    let [result] = function.outputs.as_slice() else {
        return None;
    };
    if external.language != dae::ExternalLanguage::C
        || !external.purity.is_pure()
        || external.result.as_ref()?.as_str() != result.name
        || function.inputs.len() != arity
        || !shape
            .parameters
            .iter()
            .chain(&shape.results)
            .all(|dim| dim.fixed().is_some_and(Vec::is_empty))
        || !direct_inputs(function, external)
    {
        return None;
    }
    let [table, column, args @ ..] = function.inputs.as_slice() else {
        return None;
    };
    let handle = table.type_def_id?;
    if native_table_family(flat, handle)? != TableFamily::CombiTable1D
        || effective_function_scalar_type(flat, column)? != dae::ScalarType::Integer
        || !args
            .iter()
            .chain([result])
            .all(|p| effective_function_scalar_type(flat, p) == Some(dae::ScalarType::Real))
    {
        return None;
    }
    Some((operator, handle))
}

fn direct_inputs(function: &rumoca_core::Function, external: &ExternalFunctionPlan) -> bool {
    let Some(declaration) = &function.external else {
        return false;
    };
    external.arguments.len() == function.inputs.len()
        && external
            .arguments
            .iter()
            .zip(&function.inputs)
            .all(|(argument, parameter)| {
                let ExternalArgumentPlan::Input(index) = argument else {
                    return false;
                };
                matches!(declaration.args.get(*index),
                Some(Expression::VarRef { name, subscripts, .. })
                    if subscripts.is_empty() && name.var_name().as_str() == parameter.name)
            })
}
