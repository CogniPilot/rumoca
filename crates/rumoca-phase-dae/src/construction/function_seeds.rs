//! Lower compiler-generated function seeds whose values are proven dead.

use super::*;

pub(super) fn lower_function_sequence_seeds<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: FunctionSymbols<'_, 'dae>,
    mut body: dae::FunctionBody<'dae>,
    plans: &[FunctionStatementPlan],
    span: Span,
) -> Result<dae::FunctionBody<'dae>, dae::DaeConstructionError> {
    let mut seeds = Vec::new();
    collect_function_sequence_seeds(plans, &mut seeds);
    let provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::FunctionAggregateLowering, span)?;
    for (target, seed) in seeds {
        let value = lower_function_value_seed(construction, seed, span)?;
        let target = function_value_coordinate(symbols.coordinates, target);
        construction
            .functions(|functions| functions.assign(&mut body, target, value, provenance))?;
    }
    Ok(body)
}

pub(super) fn lower_named_function_seeds<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: FunctionSymbols<'_, 'dae>,
    mut body: dae::FunctionBody<'dae>,
    seeds: &[(VarName, FunctionValueSeed)],
    span: Span,
) -> Result<dae::FunctionBody<'dae>, dae::DaeConstructionError> {
    let provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::FunctionAggregateLowering, span)?;
    for (target, seed) in seeds {
        let value = lower_function_value_seed(construction, seed, span)?;
        let target = function_value_coordinate(symbols.coordinates, target);
        construction
            .functions(|functions| functions.assign(&mut body, target, value, provenance))?;
    }
    Ok(body)
}

pub(super) fn collect_function_sequence_seeds<'plan>(
    plans: &'plan [FunctionStatementPlan],
    seeds: &mut Vec<(&'plan VarName, &'plan FunctionValueSeed)>,
) {
    for plan in plans {
        match plan {
            FunctionStatementPlan::Assignment(assignment) => {
                if let Some(seed) = assignment.seed() {
                    seeds.push((assignment.target(), seed));
                }
            }
            FunctionStatementPlan::MultiOutputCall { outputs, .. } => {
                seeds.extend(
                    outputs
                        .iter()
                        .flatten()
                        .filter_map(|output| output.seed().map(|seed| (output.target(), seed))),
                );
            }
            FunctionStatementPlan::RecordAssembly(assembly) => {
                if let Some(seed) = &assembly.seed {
                    seeds.push((&assembly.target, seed));
                }
            }
            FunctionStatementPlan::ArrayAssembly(assembly) => {
                if let Some(seed) = &assembly.seed {
                    seeds.push((&assembly.target, seed));
                }
            }
            FunctionStatementPlan::If {
                branches, fallback, ..
            } => {
                for branch in branches {
                    collect_function_sequence_seeds(branch, seeds);
                }
                if let Some(fallback) = fallback {
                    collect_function_sequence_seeds(fallback, seeds);
                }
            }
            FunctionStatementPlan::ProvenBranch { statements, .. } => {
                collect_function_sequence_seeds(statements, seeds);
            }
            FunctionStatementPlan::For {
                statements,
                lowering,
                ..
            } => {
                let mut nested = Vec::new();
                collect_function_sequence_seeds(statements, &mut nested);
                seeds.extend(nested.into_iter().filter(|(target, _)| {
                    !matches!(lowering, FunctionLoopLowering::Fold { iteration_locals, .. }
                        if iteration_locals.contains(target))
                }));
            }
            _ => {}
        }
    }
}

/// The seeds that values local to one iteration need at the start of the loop
/// body. A seed that only opens a carried slot is not among them when a branch
/// makes the write: the value is not carried, no path reads it without that
/// write, and a value on the other path would make every arm hand it out.
fn collect_iteration_local_seeds<'plan>(
    plans: &'plan [FunctionStatementPlan],
    in_branch: bool,
    seeds: &mut Vec<(&'plan VarName, &'plan FunctionValueSeed)>,
) {
    for plan in plans {
        match plan {
            FunctionStatementPlan::If {
                branches, fallback, ..
            } => {
                for branch in branches.iter().chain(fallback) {
                    collect_iteration_local_seeds(branch, true, seeds);
                }
            }
            FunctionStatementPlan::ProvenBranch { statements, .. } => {
                collect_iteration_local_seeds(statements, in_branch, seeds);
            }
            FunctionStatementPlan::Assignment(assignment)
                if in_branch && assignment.opens_carry() => {}
            FunctionStatementPlan::MultiOutputCall { outputs, .. } if in_branch => seeds.extend(
                outputs
                    .iter()
                    .flatten()
                    .filter(|output| !output.opens_carry())
                    .filter_map(|output| Some((output.target(), output.seed()?))),
            ),
            _ => collect_function_sequence_seeds(std::slice::from_ref(plan), seeds),
        }
    }
}

pub(super) fn lower_function_iteration_local_seeds<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: FunctionSymbols<'_, 'dae>,
    body: &mut dae::FunctionLoop<'dae>,
    plans: &[FunctionStatementPlan],
    iteration_locals: &[VarName],
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let mut seeds = Vec::new();
    collect_iteration_local_seeds(plans, false, &mut seeds);
    let provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::FunctionAggregateLowering, span)?;
    for (target, seed) in seeds {
        if iteration_locals.contains(target) {
            let value = lower_function_value_seed(construction, seed, span)?;
            let target = function_value_coordinate(symbols.coordinates, target);
            construction
                .functions(|functions| functions.assign_loop(body, target, value, provenance))?;
        }
    }
    Ok(())
}
