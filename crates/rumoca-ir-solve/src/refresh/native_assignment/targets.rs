//! Exact affine bijections from domain order to one owned Y progression.

use super::*;
use crate::{AffineStencilIndexStrideTerm, ScalarSlot, StructuredIndexDomain};

pub(super) struct TargetMap {
    pub(super) coverage: coverage::Coverage,
    pub(super) first: usize,
    pub(super) output: TensorOutputMap,
}

pub(super) fn derive(
    selected: &[Option<ScalarSlot>],
    domain: &StructuredIndexDomain,
    capacity: usize,
) -> Checked<TargetMap> {
    let indices = selected
        .iter()
        .map(|slot| match slot {
            Some(ScalarSlot::Y { index, byte_offset })
                if index.checked_mul(8) == Some(*byte_offset) && *index < capacity =>
            {
                Some(*index)
            }
            _ => None,
        })
        .collect::<Option<Vec<_>>>()
        .ok_or(NativeRefreshAssignmentRefusal(
            "native assignment has an invalid owned Y target",
        ))?;
    let first = *indices.first().ok_or(NativeRefreshAssignmentRefusal(
        "native assignment has no owned Y target",
    ))?;
    let extents = domain
        .extents()
        .map_err(|_| NativeRefreshAssignmentRefusal("invalid native domain extents"))?;
    let output = TensorOutputMap {
        start: first,
        strides: derive_strides(&indices, &extents)?,
    };
    let image = output
        .checked_ordinal_image(domain)
        .map_err(|_| NativeRefreshAssignmentRefusal("native target affine image overflows"))?
        .ok_or(NativeRefreshAssignmentRefusal(
            "native targets do not bijectively cover bounded periodic blocks",
        ))?;
    if !indices
        .iter()
        .enumerate()
        .all(|(ordinal, &target)| image.output_at(ordinal) == Some(target))
    {
        return refused("native target permutation has no exact compact affine map");
    }

    let bounds = output
        .output_span(domain)
        .map_err(|_| NativeRefreshAssignmentRefusal("native target range overflows"))?;
    let coverage = coverage::reads(bounds.clone(), &output.strides, &extents)?;
    // The read checker can return a conservative superset. Since the image is
    // injective and contained in that footprint, equal cardinality proves
    // that the footprint is exact and can own writes.
    if coverage.count != indices.len() || bounds.end > capacity {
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
    indices: &[usize],
    extents: &[usize],
) -> Checked<Vec<AffineStencilIndexStrideTerm>> {
    let mut strides = Vec::with_capacity(extents.len());
    let mut dense = 1usize;
    for (dimension, extent) in extents.iter().enumerate().rev() {
        let stride = if *extent > 1 {
            let next = indices.get(dense).ok_or(NativeRefreshAssignmentRefusal(
                "native target domain differs from its structural inventory",
            ))?;
            isize::try_from(*next as i128 - indices[0] as i128).map_err(|_| {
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
    if dense != indices.len() {
        return refused("native target domain differs from its structural inventory");
    }
    strides.reverse();
    Ok(strides)
}
