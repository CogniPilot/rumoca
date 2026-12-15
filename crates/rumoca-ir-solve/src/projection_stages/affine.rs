//! Checked singleton equations whose targets form a separable affine Y image.

use std::ops::Range;
use std::sync::Arc;

use rumoca_core::StructuredIndexDomain;
use serde::{Deserialize, Serialize};

use super::{ProjectionStage, SolveProblemShapeContractError, stage_error};
use crate::{
    AffineOutputOrdinalImage, ComputeBlock, ComputeNode, NativeRefreshAssignmentRefusal,
    NativeRefreshAssignmentStage, ScalarSlot, SolveLayout, TensorOutputMap, VarLayout,
};

/// One target per source row, in the order issued by the matching family.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "AffineTargetWire", into = "AffineTargetWire")]
pub struct AffineProjectionTarget {
    data: Arc<AffineTargetData>,
}

/// Both the stage and its row index refer to this immutable checked image.
#[derive(Debug)]
struct AffineTargetData {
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
        self.data.wire == other.data.wire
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
            data: Arc::new(AffineTargetData {
                wire: AffineTargetWire {
                    domain: domain.clone(),
                    map,
                },
                range,
                image,
            }),
        }))
    }

    /// The bounding solver-Y interval, which can contain unowned indices.
    pub fn range(&self) -> Range<usize> {
        self.data.range.clone()
    }

    /// Number of paired source rows and solver targets.
    pub fn row_count(&self) -> usize {
        self.data.image.len()
    }

    /// Exact coverage, in index order, including only rows owned by this image.
    pub fn intervals(&self) -> impl Iterator<Item = std::ops::RangeInclusive<usize>> + '_ {
        self.data.image.intervals()
    }

    /// Coverage in the form used by the projection shape validator.
    pub fn target_indices(&self) -> crate::IndexIntervals {
        crate::IndexIntervals::of_intervals(self.intervals())
    }

    pub(super) fn ordered_range(&self) -> Option<Range<usize>> {
        let wire = &self.data.wire;
        wire.map.dense_ordered_range(&wire.domain).ok()?
    }

    pub(super) fn target_at(&self, offset: usize) -> Option<usize> {
        self.data.image.output_at(offset)
    }

    pub(super) fn outputs(&self) -> impl Iterator<Item = usize> + '_ {
        self.data.image.outputs()
    }

    pub(crate) fn map_for(&self, domain: &StructuredIndexDomain) -> Option<&TensorOutputMap> {
        let wire = &self.data.wire;
        (wire.domain.extents().ok()? == domain.extents().ok()?).then_some(&wire.map)
    }

    pub(super) fn bind_source(
        &self,
        rows: Range<usize>,
        declaration: usize,
        source: &ComputeBlock,
        layout: &VarLayout,
    ) -> Result<NativeRefreshAssignmentStage, NativeRefreshAssignmentRefusal> {
        let first_row = rows.start;
        let node = self.source_node(source, rows).ok_or_else(|| {
            NativeRefreshAssignmentRefusal::new(
                "affine projection is not paired to its complete residual source",
            )
        })?;
        let stage = ProjectionStage::SingletonAffineRun {
            first_row,
            declaration,
            target: self.clone(),
        };
        crate::refresh::derive_affine_projection_run(stage, node, &source.nodes[node], layout)
    }

    pub(super) fn bind_declared_source(
        &self,
        rows: Range<usize>,
        declaration: usize,
        source: &ComputeBlock,
        declarations: &SolveLayout,
        layout: &VarLayout,
    ) -> Result<NativeRefreshAssignmentStage, NativeRefreshAssignmentRefusal> {
        let invalid_target = || {
            NativeRefreshAssignmentRefusal::new(
                "affine projection does not match its source and declaration",
            )
        };
        let storage = declarations
            .variable_storage_runs
            .get(declaration)
            .ok_or_else(|| {
                NativeRefreshAssignmentRefusal::new("affine projection declaration is absent")
            })?;
        let ScalarSlot::Y { index, byte_offset } = storage.base else {
            return Err(NativeRefreshAssignmentRefusal::new(
                "affine projection storage is not Y",
            ));
        };
        let end = index
            .checked_add(storage.scalar_count)
            .ok_or_else(invalid_target)?;
        let range = self.range();
        if index.checked_mul(8) != Some(byte_offset) || range.start < index || range.end > end {
            return Err(invalid_target());
        }
        self.bind_source(rows, declaration, source, layout)
    }

    pub(super) fn source_rows(
        &self,
        first_row: usize,
    ) -> Result<Range<usize>, NativeRefreshAssignmentRefusal> {
        let end = first_row
            .checked_add(self.row_count())
            .ok_or_else(|| NativeRefreshAssignmentRefusal::new("affine source rows overflow"))?;
        Ok(first_row..end)
    }

    fn source_node(&self, source: &ComputeBlock, rows: Range<usize>) -> Option<usize> {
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
        match Arc::try_unwrap(target.data) {
            Ok(data) => data.wire,
            Err(data) => data.wire.clone(),
        }
    }
}
