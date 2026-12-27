//! Straight-line continuous algorithms with tuple calls (MLS §11.1.2, §12.4.3).
//!
//! A statement can stand as its own equation when every local read already
//! sees the final definition of that coordinate. An earlier record call then
//! owns just the fields the subsequent statements leave in place.

use super::super::multi_output_equations::{LoneTupleCall, checked_tuple_call};
use super::*;
use rumoca_core::Statement;

struct Section {
    algorithm: flat::Algorithm,
    overwritten: HashSet<VarName>,
}

pub(in crate::construction::analysis) fn analyze_continuous_calls(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    shapes: &FunctionShapeAnalysis,
    analyze_scalar: &mut impl FnMut(&flat::Algorithm) -> Result<ModelAlgorithmPlan, ToDaeError>,
) -> Result<Option<ModelAlgorithmPlan>, ToDaeError> {
    let Some(proof) = sections(flat, algorithm, roles) else {
        return Ok(None);
    };
    require_span(algorithm.span, "model algorithm")?;
    let mut sections = Vec::with_capacity(proof.len());
    for Section {
        algorithm,
        overwritten,
    } in proof
    {
        let plan = if let Some(call) = LoneTupleCall::from_section(&algorithm) {
            let (receivers, mut plan) = checked_tuple_call(flat, roles, states, shapes, call)?;
            if !retain_final_projections(&mut plan, &overwritten) {
                return Ok(None);
            }
            ModelAlgorithmPlan::DeclarativeFunctionCall { receivers, plan }
        } else {
            analyze_scalar(&algorithm)?
        };
        sections.push((algorithm, plan));
    }
    Ok(Some(ModelAlgorithmPlan::Sections { sections }))
}

/// Check the complete receiver before dropping earlier projections. Every
/// replaced coordinate must belong to that one record and a live projection
/// must keep the source call (including its assertions) in the equation set.
fn retain_final_projections(
    plan: &mut MultiOutputEquationPlan,
    overwritten: &HashSet<VarName>,
) -> bool {
    if overwritten.is_empty() {
        return true;
    }
    let [record] = plan.records.as_mut_slice() else {
        return false;
    };
    let fields = &mut record.plan.fields;
    let original = fields.len();
    fields.retain(|field| !overwritten.contains(&field.target));
    !fields.is_empty() && fields.len() + overwritten.len() == original
}

fn sections(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<Vec<Section>> {
    if algorithm.statements.len() < 2
        || !algorithm
            .statements
            .iter()
            .any(|s| matches!(s, Statement::FunctionCall { .. }))
    {
        return None;
    }
    // Walking backwards, pending includes the current statement's outputs.
    // An overlap therefore catches both a self-read and a later overwrite.
    let mut pending = HashSet::new();
    let mut sections = Vec::with_capacity(algorithm.statements.len());
    for statement in algorithm.statements.iter().rev() {
        let (statement, record) = as_whole_write(flat, statement)?;
        let mut reads = Vec::new();
        collect_statement_reads(flat, &statement, &mut reads);
        let section =
            flat::Algorithm::new(vec![statement], algorithm.span, algorithm.origin.clone());
        let targets = model_algorithm_targets(flat, &section);
        if targets.iter().any(|target| {
            !matches!(
                roles.get(target),
                Some(PlannedRole::Algebraic | PlannedRole::Output)
            )
        }) {
            return None;
        }
        let overwritten: HashSet<_> = targets
            .iter()
            .filter(|target| !pending.insert((*target).clone()))
            .cloned()
            .collect();
        if !record && !overwritten.is_empty() {
            return None;
        }
        if targets.len() == overwritten.len()
            || reads
                .iter()
                .any(|read| pending.iter().any(|target| names_overlap(read, target)))
        {
            return None;
        }
        sections.push(Section {
            algorithm: section,
            overwritten,
        });
    }
    sections.reverse();
    Some(sections)
}

/// A whole record assignment from a function receives its first result.
/// Its leaf projections are certified by the same owner as a tuple receiver.
fn as_whole_write(flat: &flat::Model, statement: &Statement) -> Option<(Statement, bool)> {
    let whole = |target: &rumoca_core::ComponentReference| {
        !target.parts().is_empty() && target.parts().iter().all(|part| part.subs.is_empty())
    };
    match statement {
        Statement::Assignment { comp, value, .. } if whole(comp) => {
            let target = assignment_target(comp);
            if flat.variables.contains_key(&target) {
                return Some((statement.clone(), false));
            }
            flat.record_instances.get(&target)?;
            let Expression::FunctionCall {
                name,
                args,
                is_constructor: false,
                span,
            } = value
            else {
                return None;
            };
            Some((
                Statement::FunctionCall {
                    comp: name.clone(),
                    args: args.clone(),
                    outputs: vec![Some(comp.clone())],
                    span: *span,
                },
                true,
            ))
        }
        Statement::FunctionCall { outputs, .. } if outputs.iter().flatten().all(whole) => {
            Some((statement.clone(), false))
        }
        _ => None,
    }
}
