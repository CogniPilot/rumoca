//! Checked singleton equations whose targets form a separable affine Y image.

use std::ops::Range;

use rumoca_core::StructuredIndexDomain;
use serde::{Deserialize, Serialize};

use super::{SolveProblemShapeContractError, stage_error};
use crate::{AffineOutputOrdinalImage, ComputeBlock, ComputeNode, TensorOutputMap};

/// One target per source row, in the order issued by the matching family.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "AffineTargetWire", into = "AffineTargetWire")]
pub struct AffineProjectionTarget {
    wire: AffineTargetWire,
    range: Range<usize>,
    image: AffineOutputOrdinalImage,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct AffineTargetWire {
    domain: StructuredIndexDomain,
    map: TensorOutputMap,
}

impl PartialEq for AffineProjectionTarget {
    fn eq(&self, other: &Self) -> bool {
        self.wire == other.wire
    }
}

impl AffineProjectionTarget {
    pub(super) fn check(
        domain: &StructuredIndexDomain,
        map: TensorOutputMap,
    ) -> Result<Option<Self>, SolveProblemShapeContractError> {
        let shape_error = || stage_error("invalid affine projection target image");
        let Some(image) = map
            .checked_ordinal_image(domain)
            .map_err(|_| shape_error())?
        else {
            return Ok(None);
        };
        let range = map.output_span(domain).map_err(|_| shape_error())?;
        if (range.end - 1).checked_mul(8).is_none() {
            return Err(shape_error());
        }
        Ok(Some(Self {
            wire: AffineTargetWire {
                domain: domain.clone(),
                map,
            },
            range,
            image,
        }))
    }

    /// The bounding solver-Y interval, which can contain unowned indices.
    pub fn range(&self) -> Range<usize> {
        self.range.clone()
    }

    /// Number of paired source rows and solver targets.
    pub fn row_count(&self) -> usize {
        self.image.len()
    }

    /// Exact coverage, in index order, including only rows owned by this image.
    pub fn intervals(&self) -> impl Iterator<Item = std::ops::RangeInclusive<usize>> + '_ {
        self.image.intervals()
    }

    /// Coverage in the form used by the projection shape validator.
    pub fn target_indices(&self) -> crate::IndexIntervals {
        crate::IndexIntervals::of_intervals(self.intervals())
    }

    pub(super) fn ordered_range(&self) -> Option<Range<usize>> {
        self.wire.map.dense_ordered_range(&self.wire.domain).ok()?
    }

    pub(super) fn target_at(&self, offset: usize) -> Option<usize> {
        self.image.output_at(offset)
    }

    pub(crate) fn map_for(&self, domain: &StructuredIndexDomain) -> Option<&TensorOutputMap> {
        (self.wire.domain.extents().ok()? == domain.extents().ok()?).then_some(&self.wire.map)
    }

    pub(super) fn source_node(&self, source: &ComputeBlock, rows: Range<usize>) -> Option<usize> {
        source.nodes.iter().position(|node| {
            let (domain, output) = match node {
                ComputeNode::Map {
                    domain, output_map, ..
                }
                | ComputeNode::AffineStencil {
                    domain, output_map, ..
                } => (domain, output_map),
                _ => return false,
            };
            self.map_for(domain).is_some()
                && output.dense_ordered_range(domain).ok().flatten().as_ref() == Some(&rows)
        })
    }
}

impl TryFrom<AffineTargetWire> for AffineProjectionTarget {
    type Error = SolveProblemShapeContractError;

    fn try_from(wire: AffineTargetWire) -> Result<Self, Self::Error> {
        Self::check(&wire.domain, wire.map)?
            .ok_or_else(|| stage_error("affine projection target is not injective"))
    }
}

impl From<AffineProjectionTarget> for AffineTargetWire {
    fn from(target: AffineProjectionTarget) -> Self {
        target.wire
    }
}
