//! Bound native expansion of anonymous conditionals while keeping branch evaluation lazy.

use super::*;

/// A subtree with no captures, folds or cached owners can run with only the
/// row inputs. Visit children first so the caller sees the cost after cuts.
fn plan_nested<'a>(region: &'a [LinearOp], cuts: &mut Vec<&'a LinearOp>) -> Option<usize> {
    let mut cost = Some(region.len());
    for op in region {
        match op {
            LinearOp::FunctionConditional { program, .. } if program.owner.is_none() => {
                let work = plan_program(program, cuts);
                if work.is_some_and(|n| n > RESIDUAL_CHUNK_OPS) {
                    cuts.push(op);
                } else {
                    cost = cost.zip(work).map(|(a, b)| a.saturating_add(b));
                }
            }
            LinearOp::FunctionConditional { .. }
            | LinearOp::FunctionFold { .. }
            | LinearOp::GuardedFunctionFold { .. }
            | LinearOp::StoreOutputFunctionFold { .. }
            | LinearOp::LoadFoldCarried { .. }
            | LinearOp::LoadFoldIndex { .. }
            | LinearOp::LoadFoldCapture { .. }
            | LinearOp::LoadIndexedFoldCarried { .. }
            | LinearOp::LoadIndexedFoldCapture { .. } => cost = None,
            _ => {}
        }
    }
    cost
}

fn plan_program<'a>(
    program: &'a rumoca_ir_solve::FunctionConditionalProgram,
    cuts: &mut Vec<&'a LinearOp>,
) -> Option<usize> {
    let mut cost = (program.capture_count == 0).then_some(0usize);
    for region in program
        .arms
        .iter()
        .flat_map(|arm| [&arm.condition, &arm.result])
        .chain([&program.fallback])
    {
        let work = plan_nested(region, cuts);
        cost = cost.zip(work).map(|(a, b)| a.saturating_add(b));
    }
    cost
}

/// A nested inline conditional can read a parent capture frame or result cache.
fn conditional_regions_are_closed(program: &rumoca_ir_solve::FunctionConditionalProgram) -> bool {
    fn closed(ops: &[LinearOp]) -> bool {
        ops.iter().all(|op| match op {
            LinearOp::FunctionConditional { .. } => false,
            LinearOp::FunctionFold { program, .. }
            | LinearOp::GuardedFunctionFold { program, .. }
            | LinearOp::StoreOutputFunctionFold { program, .. } => program.regions().all(closed),
            _ => true,
        })
    }

    program
        .arms
        .iter()
        .all(|arm| closed(&arm.condition) && closed(&arm.result))
        && closed(&program.fallback)
}

impl CraneliftEmitter {
    pub(super) fn prepare_row_conditionals<'a>(
        &mut self,
        rows: impl Iterator<Item = &'a [LinearOp]> + Clone,
        kind: RowKind,
    ) -> Result<bool, CompileError> {
        // Outlined operation addresses are only valid for this borrowed row group.
        self.conditional_functions.outlined.clear();
        let mut cuts = Vec::new();
        for row in rows.clone() {
            self.ensure_fold_programs(row, kind)?;
            self.ensure_conditional_programs(row, kind)?;
            if row
                .iter()
                .any(|op| matches!(op, LinearOp::FunctionConditional { .. }))
                && residual_program_cost(row) > RESIDUAL_CHUNK_THRESHOLD
            {
                plan_nested(row, &mut cuts);
            }
        }

        // Closed sibling bodies can also expand far beyond their source size.
        const MAX_INLINE_CLOSED_CONDITIONALS: usize = 7;
        let eligible = rows.flatten().filter(|op| {
            matches!(op, LinearOp::FunctionConditional { program, .. }
                if program.owner.is_none() && conditional_regions_are_closed(program))
        });
        if eligible
            .clone()
            .nth(MAX_INLINE_CLOSED_CONDITIONALS)
            .is_some()
        {
            cuts.extend(eligible);
        }
        for op in cuts {
            let LinearOp::FunctionConditional { program, .. } = op else {
                unreachable!()
            };
            let key = (std::ptr::from_ref(op) as usize, kind.has_seed());
            if self.conditional_functions.outlined.contains_key(&key) {
                continue;
            }
            let id = NEXT_OUTLINED_CONDITIONAL_ID.fetch_add(1, Ordering::Relaxed);
            let role = if kind.has_seed() {
                "directional"
            } else {
                "residual"
            };
            let name = format!("rumoca_{role}_conditional_{id}");
            let function = self.compile_conditional_helper(program, kind, &name)?;
            self.conditional_functions.outlined.insert(key, function);
        }
        Ok(!self.conditional_functions.outlined.is_empty())
    }
}
