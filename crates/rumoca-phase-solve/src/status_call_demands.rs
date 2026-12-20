//! Select the scalar value outputs whose callers still read their versions.

use std::collections::BTreeMap;

use crate::packed_substitution::PackedCallPaths;
use rumoca_ir_solve::{
    LinearOp, ScalarCallDemand, SolvePureCallOutput, SolvePureCallOutputKind, SolvePureCallOwner,
};

/// Final per-site demand for scalar calls through the checked C status ABI.
/// Observation and directional calls retain their diagnostic inventories.
pub fn scalar_demands(ops: &[LinearOp]) -> BTreeMap<usize, ScalarCallDemand> {
    ScalarCallDemand::with_assertion_outputs(
        ops,
        |op| !matches!(op, LinearOp::PureCall { site, .. } if site.has_source_assertion_flow()),
    )
}

/// Live results and the supplied prefix of result addresses for a typed call.
pub struct TypedValueDemand {
    pub reads: Vec<bool>,
    pub pointer_count: Option<usize>,
}

/// Preserve diagnostic outputs unless the status ABI owns their delivery.
/// Packed leaf interfaces always receive the full address list.
pub fn typed_value_demand(
    outputs: &[SolvePureCallOutput],
    read: impl Fn(usize) -> bool,
    status_owner: Option<&SolvePureCallOwner>,
    packed: &PackedCallPaths,
    owner: usize,
    packed_context: Option<usize>,
) -> TypedValueDemand {
    let checks_at_source = status_owner.is_some_and(|owner| owner.assertion_flow().is_some());
    let reads: Vec<_> = outputs
        .iter()
        .enumerate()
        .map(|(index, output)| {
            (!checks_at_source && output.kind() != SolvePureCallOutputKind::Result) || read(index)
        })
        .collect();
    let pointer_count = if checks_at_source
        && packed.owner_leaf(owner).is_none()
        && packed_context
            .and_then(|context| packed.context(context))
            .is_none_or(|context| context.leaf.is_none())
    {
        supplied_value_pointers(outputs, &reads)
    } else {
        None
    };
    TypedValueDemand {
        reads,
        pointer_count,
    }
}

/// The checked value interface can end at its last read output. A missing
/// earlier result still has its original ordinal in the pointer array.
pub fn supplied_value_pointers(outputs: &[SolvePureCallOutput], reads: &[bool]) -> Option<usize> {
    outputs
        .iter()
        .zip(reads)
        .any(|(output, &read)| !read && output.kind() != SolvePureCallOutputKind::Result)
        .then(|| {
            reads
                .iter()
                .rposition(|&read| read)
                .map_or(0, |last| last + 1)
        })
}

/// Relative scalar ranges published by a value entry with the checked `reads`
/// mask. The offsets remain in the original tuple, including omitted leaves.
pub fn value_result_ranges(
    outputs: &[SolvePureCallOutput],
    reads: &[bool],
) -> Option<Vec<[usize; 2]>> {
    if outputs.len() != reads.len() {
        return None;
    }
    let mut start = 0usize;
    let mut ranges: Vec<[usize; 2]> = Vec::new();
    for (output, &read) in outputs.iter().zip(reads) {
        let end = start.checked_add(usize::try_from(output.value_type().scalar_count()).ok()?)?;
        if read && start < end {
            if let Some(last) = ranges.last_mut()
                && last[1] == start
            {
                last[1] = end;
            } else {
                ranges.push([start, end]);
            }
        }
        start = end;
    }
    Some(ranges)
}
