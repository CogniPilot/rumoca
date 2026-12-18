//! Compact result publication for a periodic parameter update.

use rumoca_ir_solve::{FunctionConditionalProgram, GuardedAssignmentProgram, LinearOp, ScalarSlot};
use serde::Serialize;

#[derive(Serialize)]
pub struct ParameterResultRange {
    start: usize,
    output_start: usize,
    count: usize,
}

pub enum PeriodicUpdateBody<'a> {
    Unconditional(&'a [LinearOp]),
    Conditional(&'a FunctionConditionalProgram),
}

pub struct PeriodicParameterUpdate<'a> {
    pub body: PeriodicUpdateBody<'a>,
    pub targets: Vec<ParameterResultRange>,
    pub output_count: usize,
}

/// Borrow the issued body and its simultaneous destination ranges. The
/// target evaluates the complete selected tuple before publishing the ranges.
pub fn prepare_parameter_update(
    update: &GuardedAssignmentProgram,
) -> Option<PeriodicParameterUpdate<'_>> {
    if !update.is_clock_owned() || update.output_count() == 0 {
        return None;
    }
    let mut output_start = 0;
    let targets = update
        .target_ranges()
        .iter()
        .map(|range| {
            let ScalarSlot::P { index, .. } = range.base() else {
                return None;
            };
            let target = ParameterResultRange {
                start: index,
                output_start,
                count: range.count(),
            };
            output_start += range.count();
            Some(target)
        })
        .collect::<Option<Vec<_>>>()?;
    let body = match update.program() {
        [
            LinearOp::FunctionConditional {
                dst_start, program, ..
            },
            stores @ ..,
        ] => {
            let mut next = *dst_start;
            for store in stores {
                let LinearOp::StoreOutputRange {
                    start,
                    count,
                    stride: 1,
                } = *store
                else {
                    return None;
                };
                if start != next {
                    return None;
                }
                next = next.checked_add(count.try_into().ok()?)?;
            }
            if program.capture_count != 0
                || program.arms.is_empty()
                || program.result_count != update.output_count()
            {
                return None;
            }
            PeriodicUpdateBody::Conditional(program)
        }
        program => PeriodicUpdateBody::Unconditional(program),
    };
    Some(PeriodicParameterUpdate {
        body,
        targets,
        output_count: update.output_count(),
    })
}
