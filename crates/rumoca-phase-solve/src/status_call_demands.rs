//! Select the scalar value outputs whose callers still read their versions.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{
    LinearOp, RegisterVersionProgram, SolvePureCallOutputKind, SolvePureCallTable,
};

/// Owners for which source-positioned checks and forwarded calls cover the
/// complete assertion inventory. A renderer with a status and observer ABI
/// can deliver those effects independently of the scalar value outputs.
pub fn callback_owned_assertion_values(table: &SolvePureCallTable) -> BTreeSet<u32> {
    table
        .owners()
        .iter()
        .filter(|owner| {
            owner.assertion_flow().is_some()
                && owner
                    .outputs()
                    .iter()
                    .any(|output| output.assertion_level().is_some())
        })
        .map(|owner| owner.id().index())
        .collect()
}

/// Extra demand choices for ordinary value calls on the checked status ABI.
/// Observation and directional calls retain their own result inventories.
/// Callers still need the exact owner's callback proof to use these choices.
pub fn value_reads(ops: &[LinearOp]) -> BTreeMap<usize, Vec<bool>> {
    let calls = ops.iter().enumerate().filter_map(|(ordinal, op)| {
        let LinearOp::PureCall {
            dst_start, site, ..
        } = op
        else {
            return None;
        };
        site.outputs()
            .iter()
            .any(|output| output.assertion_level().is_some())
            .then_some((ordinal, *dst_start as usize, site.outputs()))
    });
    let mut calls = calls.peekable();
    if calls.peek().is_none() {
        return BTreeMap::new();
    }
    let Some(versions) = RegisterVersionProgram::derive(ops) else {
        return BTreeMap::new();
    };
    calls
        .filter_map(|(ordinal, first, outputs)| {
            let reads = versions.call_output_reads(ordinal, first, outputs);
            reads
                .iter()
                .zip(outputs)
                .any(|(&read, output)| !read && output.kind() != SolvePureCallOutputKind::Result)
                .then_some((ordinal, reads))
        })
        .collect()
}
