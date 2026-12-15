//! Compact per-operation addressing for a tensor family.
use super::*;

pub struct AffineFamily<'a> {
    pub kind: AffineTensorNodeKind,
    pub domain: &'a StructuredIndexDomain,
    pub output_map: &'a TensorOutputMap,
    pub base_ops: &'a [LinearOp],
    pub load_strides: &'a [AffineStencilLoadStride],
    pub const_strides: &'a [AffineStencilConstStride],
    pub span: Span,
}

#[derive(Serialize)]
pub struct AffineLoop<'a> {
    count: usize,
    coordinates: Vec<(usize, usize)>,
    ops: Vec<AffineOp<'a>>,
    output_start: usize,
    output_terms: Vec<AffineStencilIndexStrideTerm>,
    #[serde(skip)]
    maximum_index: usize,
}

#[derive(Serialize)]
struct AffineOp<'a> {
    op: &'a LinearOp,
    load_terms: Vec<AffineStencilIndexStrideTerm>,
    const_terms: Vec<&'a AffineStencilConstStrideTerm>,
    last_offset: Option<usize>,
}

impl AffineLoop<'_> {
    /// Includes the row count and coordinate divisors as well as storage indices.
    pub fn maximum_index(&self) -> usize {
        self.maximum_index
    }
}

fn compact_terms(
    strides: Vec<i128>,
    extents: &[usize],
) -> Result<Vec<AffineStencilIndexStrideTerm>, TensorOutputMapError> {
    strides
        .into_iter()
        .zip(extents)
        .enumerate()
        .filter(|(_, (stride, extent))| *stride != 0 && **extent > 1)
        .map(|(dimension, (stride, _))| {
            Ok(AffineStencilIndexStrideTerm {
                dimension,
                stride: isize::try_from(stride)
                    .map_err(|_| TensorOutputMapError::OutputIndexOverflow)?,
            })
        })
        .collect()
}

pub fn combined_index_terms(
    terms: &[AffineStencilIndexStrideTerm],
    domain: &StructuredIndexDomain,
) -> Result<Vec<AffineStencilIndexStrideTerm>, TensorOutputMapError> {
    let extents = domain
        .extents()
        .map_err(|error| TensorOutputMapError::StructuredIndexDomain { error })?;
    compact_terms(
        aggregate_affine_index_strides(terms, extents.len())?,
        &extents,
    )
}

impl<'a> AffineFamily<'a> {
    pub fn checked_loop(&self) -> Result<AffineLoop<'a>, SolveProblemShapeContractError> {
        let dimension = match self.kind {
            AffineTensorNodeKind::Map => "Map",
            AffineTensorNodeKind::AffineStencil => "AffineStencil",
        };
        let validation = AffineValidationContext {
            context: "affine layout",
            node_index: 0,
            dimension,
            node_kind: self.kind,
            domain: self.domain,
            base_ops: self.base_ops,
            span: self.span,
        };
        let count =
            validate_tensor_domain(validation.context, 0, dimension, self.domain, self.span)?;
        let end = validate_tensor_output_map(
            validation.context,
            0,
            dimension,
            self.domain,
            self.output_map,
            self.span,
        )?;
        let loads =
            validate_affine_stride_metadata(&validation, self.load_strides, self.const_strides)?;
        let domain_error = |error| SolveProblemShapeContractError::StructuredIndexDomain {
            context: validation.context.into(),
            node_index: 0,
            dimension,
            error,
            span: self.span,
        };
        let extents = self.domain.extents().map_err(domain_error)?;
        let strides = self.domain.ordinal_strides().map_err(domain_error)?;
        let coordinates = extents.iter().copied().zip(strides).collect();
        let overflow = |position| {
            affine_load_index_overflow(validation.context, 0, dimension, position, self.span)
        };
        let output_terms =
            combined_index_terms(&self.output_map.strides, self.domain).map_err(|error| {
                tensor_output_map_error(validation.context, 0, dimension, error, self.span)
            })?;
        let mut plan = AffineLoop {
            count,
            coordinates,
            ops: Vec::with_capacity(self.base_ops.len()),
            output_start: self.output_map.start,
            output_terms,
            maximum_index: count.max(self.output_map.start).max(end.saturating_sub(1)),
        };
        for &(extent, stride) in &plan.coordinates {
            plan.maximum_index = plan.maximum_index.max(extent).max(stride);
        }
        for (position, (op, load)) in self.base_ops.iter().zip(loads).enumerate() {
            let mut item = AffineOp {
                op,
                load_terms: Vec::new(),
                const_terms: Vec::new(),
                last_offset: None,
            };
            let upper = match (op, load) {
                (_, Some(address)) => {
                    item.load_terms =
                        compact_terms(address.strides, &extents).map_err(|_| overflow(position))?;
                    address.maximum
                }
                (
                    LinearOp::LoadY { index, .. }
                    | LinearOp::LoadP { index, .. }
                    | LinearOp::LoadSeed { index, .. },
                    None,
                ) => *index,
                (LinearOp::LoadIndexedP { base, count, .. }, None) => {
                    item.last_offset = count.checked_sub(1);
                    base.checked_add(item.last_offset.unwrap_or(0))
                        .ok_or_else(|| overflow(position))?
                }
                _ => 0,
            };
            plan.maximum_index = plan.maximum_index.max(upper);
            plan.ops.push(item);
        }
        for stride in self.const_strides {
            plan.ops[stride.op_position]
                .const_terms
                .extend(&stride.terms);
        }
        Ok(plan)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{IndexBinderProvenance, SourceId, StructuredIndexBinder};

    #[test]
    fn checked_loop_uses_the_combined_load_range_and_source_span() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 4,
                step: 1,
            }],
        };
        let output_map = TensorOutputMap::dense_contiguous(0, &domain).unwrap();
        let span = Span::from_offsets(SourceId::from_source_name("combined.mo"), 1, 9);
        let ops = [LinearOp::LoadY { dst: 0, index: 5 }];
        let load = |stride| AffineStencilLoadStride {
            op_position: 0,
            terms: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride,
            }],
        };
        let loads = [load(isize::MAX), load(2), load(-isize::MAX)];
        let mut family = AffineFamily {
            kind: AffineTensorNodeKind::Map,
            domain: &domain,
            output_map: &output_map,
            base_ops: &ops,
            load_strides: &loads,
            const_strides: &[],
            span,
        };
        let plan = family.checked_loop().unwrap();
        assert_eq!(plan.maximum_index(), 11);
        assert_eq!(plan.ops[0].load_terms, load(2).terms);
        let negative = [load(-2)];
        family.load_strides = &negative;
        assert!(
            matches!(family.checked_loop(), Err(SolveProblemShapeContractError::AffineLoadIndexRange {
            minimum: -1, span: origin, ..
        }) if origin == span)
        );
    }
}
