//! Shape checks of a refresh plan, its exact-assignment stages and rows.

use super::*;

pub(super) fn validate_refresh_plan(
    label: &str,
    plan: &RefreshPlan,
) -> Result<(), ContinuousRefreshConstructionError> {
    if plan.simultaneous_plan.blocks.len() != plan.simultaneous_block_indices.len() {
        return refresh_error(format!(
            "{label} refresh owner has {} BLT blocks but {} canonical block identities",
            plan.simultaneous_plan.blocks.len(),
            plan.simultaneous_block_indices.len()
        ));
    }
    let rows = plan
        .rows
        .iter()
        .map(|row| (row.owner_id, row))
        .collect::<BTreeMap<_, _>>();
    if rows.len() != plan.rows.len() {
        return refresh_error(format!(
            "{label} refresh owner repeats a canonical row identity"
        ));
    }
    for row in &plan.rows {
        validate_refresh_row(label, row)?;
    }
    validate_refresh_row_selection(label, "causal", &plan.causal_seed_rows, &plan.rows)?;
    validate_refresh_row_selection(label, "static", &plan.static_causal_seed_rows, &plan.rows)?;
    validate_refresh_row_selection(label, "dynamic", &plan.dynamic_causal_seed_rows, &plan.rows)?;
    for stage in &plan.value_stages {
        match stage {
            RefreshStage::CausalSeedSweep {
                static_rows,
                dynamic_rows,
                ..
            } => {
                validate_refresh_row_selection(label, "stage static", static_rows, &plan.rows)?;
                validate_refresh_row_selection(label, "stage dynamic", dynamic_rows, &plan.rows)?;
            }
            RefreshStage::ExactAssignments {
                static_rows,
                dynamic_rows,
                ..
            } => {
                validate_exact_assignment_stage(label, plan, static_rows, dynamic_rows)?;
            }
            RefreshStage::ProjectionBlock {
                block_index,
                plan: stage_plan,
                seed_rows,
                ..
            } => {
                let Some(local) = plan
                    .simultaneous_block_indices
                    .iter()
                    .position(|candidate| candidate == block_index)
                else {
                    return refresh_error(format!(
                        "{label} refresh stage refers to unowned BLT block {block_index}"
                    ));
                };
                let Some(block) = plan.simultaneous_plan.blocks.scalar_block_at(local) else {
                    return refresh_error(format!(
                        "{label} scalar projection stage has no canonical scalar block"
                    ));
                };
                if stage_plan.blocks.stages()
                    != std::slice::from_ref(&crate::ProjectionStage::Explicit(block.into_owned()))
                {
                    return refresh_error(format!(
                        "{label} refresh stage does not replay canonical BLT block {block_index}"
                    ));
                }
                validate_refresh_row_selection(label, "projection seed", seed_rows, &plan.rows)?;
            }
        }
    }
    Ok(())
}

fn validate_exact_assignment_stage(
    label: &str,
    plan: &RefreshPlan,
    static_rows: &RefreshRowSelection,
    dynamic_rows: &RefreshRowSelection,
) -> Result<(), ContinuousRefreshConstructionError> {
    validate_refresh_row_selection(label, "stage static", static_rows, &plan.rows)?;
    validate_refresh_row_selection(label, "stage dynamic", dynamic_rows, &plan.rows)?;
    let all_exact = plan
        .selected_rows(static_rows)
        .iter()
        .chain(plan.selected_rows(dynamic_rows).iter())
        .all(|row| row.exact_assignment_certified);
    if !all_exact {
        return refresh_error(format!(
            "{label} exact-assignment stage selects a non-exact row"
        ));
    }
    Ok(())
}

fn validate_refresh_row(
    label: &str,
    row: &AlgebraicRefreshRow,
) -> Result<(), ContinuousRefreshConstructionError> {
    if row
        .assignment_shape
        .as_ref()
        .is_some_and(|shape| shape.target_y_index() != row.target_index)
    {
        return refresh_error(format!(
            "{label} refresh row has an assignment certificate for another target"
        ));
    }
    Ok(())
}

fn validate_refresh_row_selection(
    label: &str,
    selection: &str,
    selected: &RefreshRowSelection,
    rows: &[AlgebraicRefreshRow],
) -> Result<(), ContinuousRefreshConstructionError> {
    let mut seen = vec![false; rows.len()];
    for &index in selected.indices() {
        let Ok(index) = usize::try_from(index) else {
            return refresh_error(format!(
                "{label} {selection} row refers to an unowned canonical identity"
            ));
        };
        let Some(seen) = seen.get_mut(index) else {
            return refresh_error(format!(
                "{label} {selection} row refers to an unowned canonical identity"
            ));
        };
        if std::mem::replace(seen, true) {
            return refresh_error(format!(
                "{label} {selection} row repeats its canonical identity"
            ));
        }
    }
    Ok(())
}
