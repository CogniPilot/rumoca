//! Which parameter slots a Solve problem's programs read.

use std::collections::BTreeMap;
use std::ops::Range;

use crate::{
    ComputeNode, LinearOp, LinearOpSliceKind, SolveProblem, SolveVisitor, TensorInputKind,
    TensorOutputMap, TensorOutputMapError,
};

/// Parameter storage indices, held as sorted disjoint runs so a tensor load
/// over a large parameter array costs one run rather than one entry per slot.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ParameterSlots {
    runs: Vec<Range<usize>>,
}

impl ParameterSlots {
    fn from_ranges(mut ranges: Vec<Range<usize>>) -> Self {
        ranges.retain(|range| range.start < range.end);
        ranges.sort_unstable_by_key(|range| range.start);
        let mut runs: Vec<Range<usize>> = Vec::with_capacity(ranges.len());
        for range in ranges {
            match runs.last_mut() {
                Some(last) if range.start <= last.end => last.end = last.end.max(range.end),
                _ => runs.push(range),
            }
        }
        Self { runs }
    }

    /// Whether some program may read storage index `index`.
    #[must_use]
    pub fn contains(&self, index: &usize) -> bool {
        let after = self.runs.partition_point(|run| run.start <= *index);
        after > 0 && *index < self.runs[after - 1].end
    }

    /// Whether no parameter slot is read.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.runs.is_empty()
    }
}

/// Conservative coverage of the parameter slots read by programs of `problem`.
///
/// A parameter slot outside this set is folded into the programs that use it
/// (SPEC_0040 STRUCT-T10(a)), so setting it could not take effect: the FMI C
/// profile publishes such a parameter as a constant, and every override
/// surface rejects it.
#[must_use]
pub fn read_parameter_slots(problem: &SolveProblem) -> ParameterSlots {
    let mut reads = ParameterReads(Vec::new());
    let status = reads.visit_solve_problem(problem);
    reads.finish(status, problem.layout.p_scalars())
}

/// Conservative coverage of the parameter slots read by the continuous rows
/// that define the trajectory between events.
#[must_use]
pub fn read_continuous_parameter_slots(problem: &SolveProblem) -> ParameterSlots {
    let mut reads = ParameterReads(Vec::new());
    let status = reads.visit_continuous_system(&problem.continuous);
    reads.finish(status, problem.layout.p_scalars())
}

struct ParameterReads(Vec<Range<usize>>);

impl ParameterReads {
    fn finish(self, status: Result<(), TensorOutputMapError>, count: usize) -> ParameterSlots {
        // An unbound access provides no proof that a slot is unread.
        if status.is_err() {
            return ParameterSlots::from_ranges(std::iter::once(0..count).collect());
        }
        ParameterSlots::from_ranges(self.0)
    }
}

pub(crate) fn scalar_parameter_output(ops: &[LinearOp]) -> Option<usize> {
    match ops {
        [
            LinearOp::LoadP { dst, index },
            LinearOp::StoreOutput { src },
        ] if dst == src => Some(*index),
        [
            LinearOp::LoadP { dst, index },
            LinearOp::LoadSeed { dst: tangent, .. },
            LinearOp::StoreOutput { src },
        ] if dst == src && tangent != dst => Some(*index),
        _ => None,
    }
}

pub(crate) fn parameter_read_range(op: &LinearOp) -> Option<Range<usize>> {
    match op {
        LinearOp::LoadP { index, .. } => Some(*index..*index + 1),
        LinearOp::LoadIndexedP { base, count, .. } => Some(*base..*base + *count),
        LinearOp::TensorLoad {
            input: TensorInputKind::P,
            input_start,
            count,
            ..
        } => Some(*input_start..*input_start + *count),
        _ => None,
    }
}

pub(crate) fn affine_parameter_read_limit(
    node: &ComputeNode,
) -> Result<Option<usize>, TensorOutputMapError> {
    Ok(affine_parameter_read_ranges(node)?
        .into_iter()
        .map(|range| range.end)
        .max())
}

fn affine_parameter_read_ranges(
    node: &ComputeNode,
) -> Result<Vec<Range<usize>>, TensorOutputMapError> {
    let (domain, base_ops, load_strides) = match node {
        ComputeNode::Map {
            domain,
            base_ops,
            load_strides,
            ..
        }
        | ComputeNode::AffineStencil {
            domain,
            base_ops,
            load_strides,
            ..
        } => (domain, base_ops, load_strides),
        ComputeNode::ScalarPrograms(_)
        | ComputeNode::MatMul { .. }
        | ComputeNode::LinSolve { .. } => {
            return Ok(Vec::new());
        }
    };
    let mut by_op = BTreeMap::<usize, Vec<crate::AffineStencilIndexStrideTerm>>::new();
    for stride in load_strides {
        by_op
            .entry(stride.op_position)
            .or_default()
            .extend(stride.terms.iter().cloned());
    }
    let mut ranges = Vec::new();
    for (position, strides) in by_op {
        let Some(op) = base_ops.get(position) else {
            return Err(TensorOutputMapError::OutputIndexOverflow);
        };
        let Some(range) = parameter_read_range(op) else {
            continue;
        };
        if range.is_empty() {
            continue;
        }
        let map = TensorOutputMap {
            start: range.start,
            strides,
        };
        let span = map.output_span(domain)?;
        if !span.is_empty() {
            let end = span
                .end
                .checked_add(range.len() - 1)
                .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
            ranges.push(span.start..end);
        }
    }
    Ok(ranges)
}

impl SolveVisitor for ParameterReads {
    type Error = TensorOutputMapError;

    fn visit_compute_node(&mut self, index: usize, node: &ComputeNode) -> Result<(), Self::Error> {
        if let ComputeNode::Map { domain, .. } | ComputeNode::AffineStencil { domain, .. } = node
            && domain
                .extents()
                .map_err(|error| TensorOutputMapError::StructuredIndexDomain { error })?
                .contains(&0)
        {
            return Ok(());
        }
        self.0.extend(affine_parameter_read_ranges(node)?);
        crate::visitor::walk_compute_node(self, index, node)
    }
    fn visit_linear_op(
        &mut self,
        _kind: LinearOpSliceKind,
        _index: usize,
        op: &LinearOp,
    ) -> Result<(), Self::Error> {
        if let Some(range) = parameter_read_range(op) {
            self.0.push(range);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        AffineStencilIndexStrideTerm, AffineStencilLoadStride, ComputeNode, StructuredIndexDomain,
        TensorNodeMetadata, TensorOutputMap,
    };
    use rumoca_core::{IndexBinderProvenance, SourceId, Span, StructuredIndexBinder};

    fn affine_node(base: usize, stride: isize, extent: i64, stencil: bool) -> ComputeNode {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: extent,
                step: 1,
            }],
        };
        let output_map = TensorOutputMap {
            start: 0,
            strides: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        };
        let base_ops = vec![
            LinearOp::LoadP {
                dst: 0,
                index: base,
            },
            LinearOp::StoreOutput { src: 0 },
        ];
        let load_strides = vec![AffineStencilLoadStride {
            op_position: 0,
            terms: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride,
            }],
        }];
        let span = Span::from_offsets(SourceId::from_source_name(file!()), 0, 1);
        let metadata = TensorNodeMetadata::default();
        if stencil {
            ComputeNode::AffineStencil {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides: Vec::new(),
                metadata,
                span,
            }
        } else {
            ComputeNode::Map {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides: Vec::new(),
                metadata,
                span,
            }
        }
    }

    #[test]
    fn parameter_reads_cover_each_affine_window() {
        for node in [affine_node(10, 1, 6, false), affine_node(15, -1, 6, true)] {
            let mut reads = ParameterReads(Vec::new());
            reads.visit_compute_node(0, &node).unwrap();
            assert_eq!(ParameterSlots::from_ranges(reads.0).runs, vec![10..16]);
        }
    }

    #[test]
    fn an_empty_affine_domain_reads_no_parameters() {
        let mut reads = ParameterReads(Vec::new());
        reads
            .visit_compute_node(0, &affine_node(10, 2, 0, false))
            .unwrap();
        assert!(reads.0.is_empty());
    }

    #[test]
    fn slots_coalesce_overlapping_and_adjacent_ranges_and_answer_membership() {
        let slots = ParameterSlots::from_ranges(vec![10..14, 0..1, 3..3, 12..20, 20..22, 40..41]);
        let expected = |index: usize| index == 0 || (10..22).contains(&index) || index == 40;
        for index in 0..60 {
            assert_eq!(slots.contains(&index), expected(index), "slot {index}");
        }
        assert_eq!(slots.runs, vec![0..1, 10..22, 40..41]);
        assert!(!ParameterSlots::default().contains(&0));
        assert!(ParameterSlots::default().is_empty());
    }

    #[test]
    fn a_hundred_million_slot_tensor_load_is_one_run() {
        let slots = ParameterSlots::from_ranges(std::iter::once(0..100_000_000).collect());
        assert_eq!(slots.runs.len(), 1);
        assert!(slots.contains(&99_999_999));
        assert!(!slots.contains(&100_000_000));
    }
}
