//! Exact affine bijections from domain order to one owned Y progression.

use super::*;
use crate::{AffineStencilIndexStrideTerm, ScalarSlot, StructuredIndexDomain};

pub(super) struct TargetMap {
    pub(super) coverage: coverage::Coverage,
    pub(super) first: usize,
    pub(super) output: TensorOutputMap,
}

pub(super) fn derive(
    targets: TargetInventory<'_>,
    rows: Range<usize>,
    domain: &StructuredIndexDomain,
    capacity: usize,
) -> Checked<TargetMap> {
    if rows.is_empty() {
        return refused("native assignment has no owned Y target");
    }
    let extents = domain
        .extents()
        .map_err(|_| NativeRefreshAssignmentRefusal("invalid native domain extents"))?;
    if let TargetInventory::Projection(inventory) = targets
        && let Some(span) = inventory.dense_target_range(rows.clone())
        && span.end <= capacity
        && (span.end - 1).checked_mul(8).is_some()
    {
        let first = span.start;
        return Ok(TargetMap {
            coverage: coverage::Coverage::dense(span),
            first,
            output: TensorOutputMap {
                start: 0,
                strides: derive_strides(rows.len(), &extents, first, |offset| Ok(first + offset))?,
            },
        });
    }
    if let TargetInventory::Projection(inventory) = targets
        && let Some(target) = inventory.affine_target(rows.clone())
        && let Some(map) = target.map_for(domain)
    {
        let bounds = target.range();
        if bounds.end > capacity {
            return refused("native affine target range exceeds solver Y storage");
        }
        let coverage = coverage::reads(bounds.clone(), &map.strides, &extents)?;
        if coverage.count != target.row_count() {
            return refused("native affine targets do not exactly cover periodic blocks");
        }
        return Ok(TargetMap {
            coverage,
            first: map.start,
            output: TensorOutputMap {
                start: map.start - bounds.start,
                strides: map.strides.clone(),
            },
        });
    }
    let target_at = |ordinal: usize| match targets.get(rows.start + ordinal) {
        Some(ScalarSlot::Y { index, byte_offset })
            if index.checked_mul(8) == Some(byte_offset) && index < capacity =>
        {
            Ok(index)
        }
        _ => refused("native assignment has an invalid owned Y target"),
    };
    let first = target_at(0)?;
    let output = TensorOutputMap {
        start: first,
        strides: derive_strides(rows.len(), &extents, first, target_at)?,
    };
    let image = output
        .checked_ordinal_image(domain)
        .map_err(|_| NativeRefreshAssignmentRefusal("native target affine image overflows"))?
        .ok_or(NativeRefreshAssignmentRefusal(
            "native targets do not bijectively cover bounded periodic blocks",
        ))?;
    let mut exact = true;
    for ordinal in 0..rows.len() {
        exact &= image.output_at(ordinal) == Some(target_at(ordinal)?);
    }
    if !exact {
        return refused("native target permutation has no exact compact affine map");
    }

    let bounds = output
        .output_span(domain)
        .map_err(|_| NativeRefreshAssignmentRefusal("native target range overflows"))?;
    let coverage = coverage::reads(bounds.clone(), &output.strides, &extents)?;
    // The read checker can return a conservative superset. Since the image is
    // injective and contained in that footprint, equal cardinality proves
    // that the footprint is exact and can own writes.
    if coverage.count != rows.len() || bounds.end > capacity {
        return refused("native targets do not bijectively cover bounded periodic blocks");
    }
    Ok(TargetMap {
        coverage,
        first,
        output: TensorOutputMap {
            start: first - bounds.start,
            strides: output.strides,
        },
    })
}

fn derive_strides(
    count: usize,
    extents: &[usize],
    first: usize,
    target_at: impl Fn(usize) -> Checked<usize>,
) -> Checked<Vec<AffineStencilIndexStrideTerm>> {
    let mut strides = Vec::with_capacity(extents.len());
    let mut dense = 1usize;
    for (dimension, extent) in extents.iter().enumerate().rev() {
        let stride = if *extent > 1 {
            if dense >= count {
                return refused("native target domain differs from its structural inventory");
            }
            let next = target_at(dense)?;
            isize::try_from(next as i128 - first as i128).map_err(|_| {
                NativeRefreshAssignmentRefusal("native target affine stride overflows")
            })?
        } else {
            // Preserve the historical dense map for singleton dimensions.
            isize::try_from(dense).map_err(|_| {
                NativeRefreshAssignmentRefusal("native target affine stride overflows")
            })?
        };
        strides.push(AffineStencilIndexStrideTerm { dimension, stride });
        dense = dense
            .checked_mul(*extent)
            .ok_or(NativeRefreshAssignmentRefusal(
                "native target domain cardinality overflows",
            ))?;
    }
    if dense != count {
        return refused("native target domain differs from its structural inventory");
    }
    strides.reverse();
    Ok(strides)
}
