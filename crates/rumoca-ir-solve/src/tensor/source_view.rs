#[cfg(test)]
mod tests;

use super::*;
use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};
use std::ops::{ControlFlow, Range};

/// Borrowed local shape and placement facts for one actual compute aggregate.
/// Enclosing layout, table, and root coverage remain the root constructor's obligations.
#[derive(Clone, Copy, Debug)]
pub struct ComputeSourceView<'source> {
    source: &'source ComputeBlock,
    context: &'static str,
    output_count: usize,
}

/// Exact output placement, with affine holes retained by the canonical map.
#[derive(Clone, Debug)]
pub enum ComputeOutputImage<'source> {
    Contiguous(Range<usize>),
    Explicit(&'source [usize]),
    ProgramRanges(&'source [ScalarProgramOutputPlacement]),
    Affine {
        domain: &'source StructuredIndexDomain,
        output_map: &'source TensorOutputMap,
        /// Cardinality issued by the canonical domain validator.
        invocations: usize,
        kind: &'static str,
        span: Span,
    },
}

/// A placement query keeps the actual node and its position in the borrowed source.
#[derive(Clone, Debug)]
pub struct ComputeOutputPlacement<'source> {
    node_index: usize,
    node: &'source ComputeNode,
    image: ComputeOutputImage<'source>,
}

impl ComputeBlock {
    /// Check exact output ownership at the checked root, not just the enclosing
    /// extent. Compact dense and separable affine images contribute runs.
    pub(crate) fn validate_exact_output_cover(
        &self,
        context: &'static str,
        expected: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        let streams = self.exact_output_run_streams(context)?;
        if exact_cover_from_sorted_iter(expected, MergedOutputRuns::new(streams)) {
            Ok(())
        } else {
            Err(output_cover_error(
                context,
                "derivative programs must define every state scalar exactly once",
            ))
        }
    }

    /// One sorted stream per original placement. Compact separable images are
    /// visited lazily, so even interleaved strided images do not allocate an
    /// output inventory. Explicit metadata may sort its authored descriptors.
    fn exact_output_run_streams(
        &self,
        context: &'static str,
    ) -> Result<Vec<OutputRunStream>, SolveProblemShapeContractError> {
        use crate::scalar_output_placements::ScalarOutputSegmentRef;
        let mut streams = Vec::with_capacity(self.nodes.len());
        let source = self.checked_source_view(context)?;
        let result = source.visit_output_placements(|placement| {
            let checked = (|| {
                let stream = match placement.image() {
                    ComputeOutputImage::Contiguous(range) => {
                        OutputRunStream::One((range.start != range.end).then(|| range.clone()))
                    }
                    ComputeOutputImage::Explicit(indices) => OutputRunStream::authored(
                        indices
                            .iter()
                            .map(|&index| singleton_run(index, context))
                            .collect::<Result<Vec<_>, _>>()?,
                    ),
                    ComputeOutputImage::ProgramRanges(entries) => {
                        let mut runs = Vec::new();
                        for segment in entries.iter().flat_map(|entry| entry.segments()) {
                            match segment {
                                ScalarOutputSegmentRef::Range(range) => {
                                    if range.start != range.end {
                                        runs.push(range.clone());
                                    }
                                }
                                ScalarOutputSegmentRef::Explicit(indices) => {
                                    for &index in indices {
                                        runs.push(singleton_run(index, context)?);
                                    }
                                }
                            }
                        }
                        OutputRunStream::authored(runs)
                    }
                    ComputeOutputImage::Affine {
                        domain,
                        output_map,
                        invocations,
                        kind,
                        span,
                    } => {
                        if *invocations == 0 {
                            return Ok(());
                        }
                        let mapped_error = |e| {
                            tensor_output_map_error(context, placement.node_index(), kind, e, *span)
                        };
                        if let Some(image) = output_map
                            .checked_ordinal_image(domain)
                            .map_err(mapped_error)?
                        {
                            OutputRunStream::Affine(image.into_intervals())
                        } else {
                            // General affine images are not necessarily in output order.
                            // Coalesce disjoint neighboring intervals as each point is
                            // visited, but reject a repeated point before coalescence.
                            let domain_error = |e| {
                                mapped_error(TensorOutputMapError::StructuredIndexDomain {
                                    error: e,
                                })
                            };
                            let mut tuples = domain.index_tuple_iter().map_err(domain_error)?;
                            let mut union = DisjointRunUnion::default();
                            if let Some(first) = tuples.next() {
                                let base = first.clone();
                                for tuple in std::iter::once(first).chain(tuples) {
                                    let index = output_map
                                        .output_index(domain, &base, &tuple)
                                        .map_err(mapped_error)?;
                                    union.insert(singleton_run(index, context)?, context)?;
                                }
                            }
                            OutputRunStream::Coalesced(union.0.into_iter())
                        }
                    }
                };
                streams.push(stream);
                Ok(())
            })();
            match checked {
                Ok(()) => ControlFlow::Continue(()),
                Err(e) => ControlFlow::Break(e),
            }
        })?;
        match result {
            ControlFlow::Continue(()) => Ok(streams),
            ControlFlow::Break(error) => Err(error),
        }
    }

    pub fn checked_source_view(
        &self,
        context: &'static str,
    ) -> Result<ComputeSourceView<'_>, SolveProblemShapeContractError> {
        self.validate_shape_contract(context)?;
        let output_count = self.output_count(context)?;
        Ok(ComputeSourceView {
            source: self,
            context,
            output_count,
        })
    }
}

fn output_cover_error(context: &'static str, detail: &str) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::DerivativeStateStorage {
        detail: format!("{context}: {detail}"),
    }
}
fn singleton_run(
    index: usize,
    context: &'static str,
) -> Result<Range<usize>, SolveProblemShapeContractError> {
    Ok(index
        ..index
            .checked_add(1)
            .ok_or_else(|| output_cover_error(context, "output index overflow"))?)
}

/// Coalescence for an output image whose points arrive in arbitrary order.
/// Invariant: stored half-open runs are positive, disjoint and nonadjacent.
/// Insertion rejects overlap before merging; adjacency changes representation
/// only, never the union or the original multiplicity of accepted ownership.
#[derive(Default)]
struct DisjointRunUnion(BTreeMap<usize, usize>);
impl DisjointRunUnion {
    fn insert(
        &mut self,
        range: Range<usize>,
        context: &'static str,
    ) -> Result<(), SolveProblemShapeContractError> {
        let (mut start, mut end) = (range.start, range.end);
        if start >= end {
            return Err(output_cover_error(context, "non-positive output run"));
        }
        if let Some((&a, &b)) = self.0.range(..=start).next_back() {
            if b > start {
                return Err(output_cover_error(
                    context,
                    "output is defined more than once",
                ));
            }
            if b == start {
                self.0.remove(&a);
                start = a;
            }
        }
        if let Some((&a, &b)) = self.0.range(start..).next() {
            if a < end {
                return Err(output_cover_error(
                    context,
                    "output is defined more than once",
                ));
            }
            if a == end {
                self.0.remove(&a);
                end = b;
            }
        }
        self.0.insert(start, end);
        Ok(())
    }
}

enum OutputRunStream {
    One(Option<Range<usize>>),
    Authored(std::vec::IntoIter<Range<usize>>),
    Affine(super::ordinal_image::AffineOutputIntervals),
    Coalesced(std::collections::btree_map::IntoIter<usize, usize>),
}
impl OutputRunStream {
    fn authored(mut runs: Vec<Range<usize>>) -> Self {
        runs.sort_unstable_by_key(|run| run.start);
        Self::Authored(runs.into_iter())
    }
}
impl Iterator for OutputRunStream {
    type Item = Range<usize>;
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Self::One(run) => run.take(),
            Self::Authored(runs) => runs.next(),
            Self::Affine(runs) => runs.next(),
            Self::Coalesced(runs) => runs.next().map(|(start, end)| start..end),
        }
    }
}

/// A k-way merge retains one frontier run per placement. Equal/overlapping
/// runs from distinct owners are still yielded separately; the admission
/// kernel rejects them. Storage for dense/separable images is O(nodes+rank).
struct MergedOutputRuns {
    streams: Vec<OutputRunStream>,
    next: BinaryHeap<Reverse<(usize, usize, usize)>>,
}
impl MergedOutputRuns {
    fn new(mut streams: Vec<OutputRunStream>) -> Self {
        let next = streams
            .iter_mut()
            .enumerate()
            .filter_map(|(stream, runs)| {
                runs.next().map(|run| Reverse((run.start, run.end, stream)))
            })
            .collect();
        Self { streams, next }
    }
}
impl Iterator for MergedOutputRuns {
    type Item = Range<usize>;
    fn next(&mut self) -> Option<Self::Item> {
        let Reverse((start, end, stream)) = self.next.pop()?;
        if let Some(run) = self.streams[stream].next() {
            self.next.push(Reverse((run.start, run.end, stream)));
        }
        Some(start..end)
    }
}

/// Mathematical admission kernel: sorted positive half-open runs are
/// endpoint-adjacent, start at zero, and end at the state extent. See the
/// independent Lean `exact_cover` theorem. Coalescence preserves multiplicity
/// only after local overlap rejection; test that normalization separately.
/// Accept one positive half-open interval extending the already admitted
/// prefix. The transition contains no arithmetic on the endpoints, including
/// usize::MAX. Its induction step is verified by the bounded-free scalar
/// Kani harness and the final cover uses the same transition.
fn advance_exact_cover_cursor(expected: usize, cursor: usize, run: Range<usize>) -> Option<usize> {
    (run.start == cursor && run.start < run.end && run.end <= expected).then_some(run.end)
}
fn exact_cover_from_sorted_iter(
    expected: usize,
    runs: impl IntoIterator<Item = Range<usize>>,
) -> bool {
    let mut cursor = 0;
    for run in runs {
        let Some(next) = advance_exact_cover_cursor(expected, cursor, run) else {
            return false;
        };
        cursor = next;
    }
    cursor == expected
}

#[cfg(test)]
pub(crate) fn exact_cover_from_sorted_runs(expected: usize, runs: &[Range<usize>]) -> bool {
    exact_cover_from_sorted_iter(expected, runs.iter().cloned())
}

impl<'source> ComputeSourceView<'source> {
    pub fn source(self) -> &'source ComputeBlock {
        self.source
    }

    pub fn output_count(self) -> usize {
        self.output_count
    }

    /// Visits one compact placement per node in source order, without sorting or deduplication.
    pub fn visit_output_placements<B>(
        self,
        mut visitor: impl FnMut(ComputeOutputPlacement<'source>) -> ControlFlow<B>,
    ) -> Result<ControlFlow<B>, SolveProblemShapeContractError> {
        let mut cursor = 0;
        for (node_index, node) in self.source.nodes.iter().enumerate() {
            let (image, next) = output_placement(self.context, node_index, node, cursor)?;
            let placement = ComputeOutputPlacement {
                node_index,
                node,
                image,
            };
            if let ControlFlow::Break(value) = visitor(placement) {
                return Ok(ControlFlow::Break(value));
            }
            cursor = next;
        }
        Ok(ControlFlow::Continue(()))
    }
}

impl<'source> ComputeOutputPlacement<'source> {
    pub fn node_index(&self) -> usize {
        self.node_index
    }

    pub fn node(&self) -> &'source ComputeNode {
        self.node
    }

    pub fn image(&self) -> &ComputeOutputImage<'source> {
        &self.image
    }

    pub(crate) fn append_indices(
        &self,
        outputs: &mut BTreeSet<usize>,
        context: &'static str,
    ) -> Result<(), SolveProblemShapeContractError> {
        match &self.image {
            ComputeOutputImage::Contiguous(range) => outputs.extend(range.clone()),
            ComputeOutputImage::Explicit(indices) => outputs.extend(indices.iter().copied()),
            ComputeOutputImage::ProgramRanges(entries) => {
                for entry in *entries {
                    entry.extend_materialized_indices(outputs);
                }
            }
            ComputeOutputImage::Affine {
                domain,
                output_map,
                kind,
                span,
                ..
            } => {
                append_tensor_output_indices(
                    outputs,
                    output_map,
                    domain,
                    TensorOutputContext {
                        context,
                        node_index: self.node_index,
                        kind,
                        span: *span,
                    },
                )?;
            }
        }
        Ok(())
    }
}

pub(crate) fn advance_compute_output_cursor(
    context: &'static str,
    node_index: usize,
    node: &ComputeNode,
    cursor: usize,
) -> Result<usize, SolveProblemShapeContractError> {
    output_placement(context, node_index, node, cursor).map(|(_, next)| next)
}

fn output_placement<'source>(
    context: &'static str,
    node_index: usize,
    node: &'source ComputeNode,
    cursor: usize,
) -> Result<(ComputeOutputImage<'source>, usize), SolveProblemShapeContractError> {
    let (image, next) = match node {
        ComputeNode::ScalarPrograms(block) => {
            let next = block.advance_compute_block_output_cursor(context, node_index, cursor)?;
            let image = match block.output_placements() {
                ScalarOutputPlacementView::Dense { .. } => {
                    ComputeOutputImage::Contiguous(cursor..next)
                }
                ScalarOutputPlacementView::Explicit(indices) => {
                    ComputeOutputImage::Explicit(indices)
                }
                ScalarOutputPlacementView::ProgramRanges(entries) => {
                    ComputeOutputImage::ProgramRanges(entries)
                }
            };
            (image, next)
        }
        ComputeNode::Map {
            domain,
            output_map,
            span,
            ..
        } => affine_placement(
            context, node_index, cursor, domain, output_map, "Map", *span,
        )?,
        ComputeNode::AffineStencil {
            domain,
            output_map,
            span,
            ..
        } => affine_placement(
            context,
            node_index,
            cursor,
            domain,
            output_map,
            "AffineStencil",
            *span,
        )?,
        ComputeNode::MatMul { m, n, span, .. } => {
            let count = m
                .checked_mul(*n)
                .ok_or_else(|| output_index_overflow(context, node_index, Some(*span)))?;
            contiguous_placement(context, node_index, cursor, count, *span)?
        }
        ComputeNode::LinSolve { n, span, .. } => {
            contiguous_placement(context, node_index, cursor, *n, *span)?
        }
    };
    Ok((image, next))
}

fn contiguous_placement(
    context: &'static str,
    node_index: usize,
    cursor: usize,
    count: usize,
    span: Span,
) -> Result<(ComputeOutputImage<'static>, usize), SolveProblemShapeContractError> {
    let next = cursor
        .checked_add(count)
        .ok_or_else(|| output_index_overflow(context, node_index, Some(span)))?;
    Ok((ComputeOutputImage::Contiguous(cursor..next), next))
}

// Direct symbolic harness for the production admission kernel. Unlike the
// independent Lean relation, this asks about actual Rust usize arithmetic.
// It deliberately does not claim placement extraction or merge correctness.
#[cfg(kani)]
mod verification {
    use super::*;

    /// Arbitrary host-width endpoints, no loop or finite-value restriction.
    /// If the admitted prefix owns precisely the ordinals below cursor once,
    /// this step extends it without overlap or gaps to the returned endpoint.
    #[kani::proof]
    fn exact_cover_cursor_step_extends_prefix_without_overlap() {
        let expected: usize = kani::any();
        let cursor: usize = kani::any();
        let start: usize = kani::any();
        let end: usize = kani::any();
        let ordinal: usize = kani::any();
        let step = advance_exact_cover_cursor(expected, cursor, start..end);
        if let Some(next) = step {
            let prefix = ordinal < cursor;
            let run = start <= ordinal && ordinal < end;
            assert!(!(prefix && run));
            assert_eq!(
                usize::from(prefix) + usize::from(run),
                usize::from(ordinal < next)
            );
            assert!(next <= expected);
        }
        kani::cover!(step.is_some());
        kani::cover!(step.is_none());
    }

    #[kani::proof]
    #[kani::unwind(6)]
    fn exact_cover_three_runs_admission_is_sound() {
        let expected: usize = kani::any();
        let ordinal: usize = kani::any();
        let runs = [
            kani::any::<usize>()..kani::any::<usize>(),
            kani::any::<usize>()..kani::any::<usize>(),
            kani::any::<usize>()..kani::any::<usize>(),
        ];
        let accepted = exact_cover_from_sorted_iter(expected, runs.iter().cloned());
        if accepted {
            let owners = runs.iter().filter(|run| run.contains(&ordinal)).count();
            assert_eq!(owners, usize::from(ordinal < expected));
        }
        kani::cover!(accepted && ordinal < expected);
        kani::cover!(!accepted);
    }
}
