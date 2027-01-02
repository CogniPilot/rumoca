// SPDX-License-Identifier: Apache-2.0
//! Reachable helper projection, once per DAE function specialization.
use super::*;
use crate::ProductPlan;
use rumoca_ir_galec::package::StaticCallSource;
use std::collections::BTreeSet;

#[cfg(test)]
pub(in crate::lower) fn lower_reachable<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definitions: &rumoca_phase_structural::CausalDefinitions<'dae>,
    roots: HashSet<u32>,
    emission: EmissionFacts<'a>,
) -> Result<Vec<gast::UserFunction>, GalecTargetError> {
    lower_with_products(view, definitions, roots, emission, None).map(|result| result.functions)
}

pub(in crate::lower) struct Projection {
    pub(in crate::lower) functions: Vec<gast::UserFunction>,
    pub(in crate::lower) sources: Vec<StaticCallSource>,
}

pub(in crate::lower) fn lower_with_products<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definitions: &rumoca_phase_structural::CausalDefinitions<'dae>,
    roots: HashSet<u32>,
    emission: EmissionFacts<'a>,
    mut products: Option<&mut ProductPlan<'_>>,
) -> Result<Projection, GalecTargetError> {
    // Product choices use this walk's order. Visit the lowest pending DAE
    // specialization first, independently of root and nested call hash order.
    let mut pending = roots.into_iter().collect::<BTreeSet<_>>();
    let mut lowered = HashMap::new();
    while let Some(raw) = pending.pop_first() {
        if lowered.contains_key(&raw) {
            continue;
        }
        let id =
            view.function_id(raw as usize)
                .ok_or_else(|| GalecTargetError::LoweringInternal {
                    detail: format!("reachable function identity {raw} does not resolve"),
                })?;
        let (function, calls) =
            lower_function(view, definitions, id, emission, products.as_deref_mut())?;
        lowered.insert(raw, function);
        for call in calls {
            if !lowered.contains_key(&call) {
                pending.insert(call);
            }
        }
    }
    let mut functions = lowered.into_iter().collect::<Vec<_>>();
    functions.sort_by_key(|(id, _)| *id);
    let sources = if products.is_none()
        && emission.policy.inline == InlinePolicy::All
        && emission.policy.keeps_tensors()
        && !emission.policy.tile_contractions
    {
        projection_sources(view, &functions).unwrap_or_default()
    } else {
        Vec::new()
    };
    Ok(Projection {
        functions: functions
            .into_iter()
            .map(|(_, function)| function)
            .collect(),
        sources,
    })
}

/// Re-resolve the original declarations by specialization, not by spelling
/// or call-table order. No evidence is issued for absent arguments or records
/// flattened into a different calling convention.
fn projection_sources(
    view: dae::DaeView<'_>,
    functions: &[(u32, gast::UserFunction)],
) -> Option<Vec<StaticCallSource>> {
    functions
        .iter()
        .enumerate()
        .map(|(ordinal, &(raw, _))| {
            let function = view.function(view.function_id(raw as usize)?)?;
            if function.is_external()
                || !function.absent_parameters().is_empty()
                || function.result_types().len() != 1
                || !function
                    .parameter_types()
                    .iter()
                    .chain(function.result_types().iter())
                    .all(|id| view.value_type(id).is_some_and(|ty| !ty.is_record()))
            {
                return None;
            }
            Some(StaticCallSource {
                ordinal,
                specialization: function.id().index(),
                name: function_name(view, function).ok()?,
                span: function.declaration().span(),
                inline: function.inline(),
            })
        })
        .collect()
}

fn lower_function<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definitions: &rumoca_phase_structural::CausalDefinitions<'dae>,
    id: dae::FunctionId<'dae>,
    emission: EmissionFacts<'a>,
    products: Option<&mut ProductPlan<'_>>,
) -> Result<(gast::UserFunction, HashSet<u32>), GalecTargetError> {
    if !is_directly_lowerable(view, id) {
        return Err(unsupported(
            "galec-user-function",
            "reachable Modelica function is external, has no result, or uses a nested record value type that the GALEC profile cannot represent"
                .to_owned(),
            view.function(id)
                .expect("checked function identity resolves")
                .declaration()
                .span(),
        ));
    }
    let function = view
        .function(id)
        .expect("checked function identity resolves");
    let variables = HashMap::new();
    let previous = HashMap::new();
    let mut lowerer =
        ExpressionLowerer::with_do_step_effects(view, definitions, &variables, &previous)
            .with_emission(emission);
    lowerer.function_scope = Some(id);
    let FunctionDeclarations {
        parameters,
        mut locals,
    } = function_declarations(view, function)?;
    let mut statements = Vec::new();
    if let Some(plan) = products
        && let Some(body) = tiled_product::mixed::lower(function, &mut lowerer, plan)?
    {
        statements = body;
    } else {
        for statement in function.statements() {
            lower_function_statement(view, statement, &mut lowerer, &mut statements)?;
        }
    }
    let statements = coalesce_correlated_guards(statements);
    locals.extend(lowerer.take_temporary_locals());
    let calls = lowerer.take_called_user_functions();
    Ok((
        gast::UserFunction {
            kind: gast::FunctionKind::Stateless,
            name: function_name(view, function)?,
            signals: Vec::new(),
            parameters,
            locals,
            statements,
            span: function.declaration().span(),
        },
        calls,
    ))
}
