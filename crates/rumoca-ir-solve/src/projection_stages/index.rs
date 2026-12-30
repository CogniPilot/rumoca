//! Lookup tables fixed when a projection stage owner is constructed.

use super::{AffineProjectionTarget, ProjectionStage};
use crate::{ScalarSlot, scalar_slot_y};
use std::collections::BTreeMap;
use std::ops::Range;

/// A run of rows with one checked target map.
#[derive(Debug)]
struct RowSegment {
    start: usize,
    len: usize,
    targets: RowTargets,
}

#[derive(Clone, Debug)]
enum RowTargets {
    /// Target of the first row, if the owning block pairs it.
    Linear(Option<usize>),
    /// A split claim still counts its offsets from the original source run.
    Affine {
        first_row: usize,
        target: AffineProjectionTarget,
    },
}

impl RowSegment {
    fn end(&self) -> usize {
        self.start.saturating_add(self.len)
    }
}

/// Row-to-target and logical-block-to-stage tables of one stage owner.
///
/// Invariants, established by [`StageIndex::build`] and never mutated:
/// - `rows` is sorted by `start` and its segments are pairwise disjoint, with
///   the first stage in order owning any row several stages claim and the first
///   position owning a row repeated inside one block;
/// - `blocks` lists, in stage order, the first logical block ordinal and stage
///   ordinal of every stage that owns at least one block, so ordinals ascend.
///
/// Both lookups are binary searches over these tables; no query walks stages.
#[derive(Debug)]
pub(super) struct StageIndex {
    rows: Box<[RowSegment]>,
    blocks: Box<[(usize, usize)]>,
}

impl StageIndex {
    pub(super) fn build(stages: &[ProjectionStage]) -> Self {
        let mut claimed = BTreeMap::<usize, RowSegment>::new();
        let mut blocks = Vec::new();
        let mut ordinal = 0usize;
        for (stage_index, stage) in stages.iter().enumerate() {
            let count = stage_block_count(stage);
            for segment in stage_segments(stage) {
                claim(&mut claimed, segment);
            }
            if count > 0 {
                blocks.push((ordinal, stage_index));
            }
            ordinal = ordinal.saturating_add(count);
        }
        Self {
            rows: merge_adjacent_targets(claimed.into_values()),
            blocks: blocks.into_boxed_slice(),
        }
    }

    pub(super) fn target_at(&self, row: usize) -> Option<ScalarSlot> {
        let segment = self.segment_at(row)?;
        let index = match &segment.targets {
            RowTargets::Linear(start) => (*start)?.checked_add(row - segment.start)?,
            RowTargets::Affine { first_row, target } => target.target_at(row - first_row)?,
        };
        Some(scalar_slot_y(index))
    }

    /// An exact consecutive target range across resolved row claims.
    pub(super) fn dense_target_range(&self, rows: Range<usize>) -> Option<Range<usize>> {
        let segment = self.segment_at(rows.start)?;
        if rows.is_empty() || rows.end > segment.end() {
            return None;
        }
        let RowTargets::Linear(Some(start)) = segment.targets else {
            return None;
        };
        let start = start.checked_add(rows.start - segment.start)?;
        Some(start..start.checked_add(rows.len())?)
    }

    pub(super) fn affine_target(&self, rows: Range<usize>) -> Option<&AffineProjectionTarget> {
        let segment = self.segment_at(rows.start)?;
        match &segment.targets {
            RowTargets::Affine { first_row, target }
                if segment.start == rows.start
                    && segment.end() == rows.end
                    && *first_row == rows.start
                    && target.row_count() == rows.len() =>
            {
                Some(target)
            }
            _ => None,
        }
    }

    fn segment_at(&self, row: usize) -> Option<&RowSegment> {
        let after = self.rows.partition_point(|segment| segment.start <= row);
        let segment = self.rows.get(after.checked_sub(1)?)?;
        (row - segment.start < segment.len).then_some(segment)
    }

    /// The stage owning logical block `index` and the block's offset inside it.
    pub(super) fn stage_of_block<'a>(
        &self,
        stages: &'a [ProjectionStage],
        index: usize,
    ) -> Option<(&'a ProjectionStage, usize)> {
        let after = self.blocks.partition_point(|&(first, _)| first <= index);
        let (first, stage_index) = *self.blocks.get(after.checked_sub(1)?)?;
        let stage = stages.get(stage_index)?;
        let count = stage_block_count(stage);
        let offset = index - first;
        (offset < count).then_some((stage, offset))
    }

    /// The logical block ordinals of each declaration run, in stage order.
    pub(super) fn declaration_runs<'a>(
        &'a self,
        stages: &'a [ProjectionStage],
    ) -> impl Iterator<Item = Range<usize>> + 'a {
        self.blocks.iter().filter_map(|&(first, stage)| {
            let stage = stages.get(stage)?;
            matches!(stage, ProjectionStage::SingletonDeclarationRun { .. })
                .then(|| first..first.saturating_add(stage_block_count(stage)))
        })
    }
}

fn merge_adjacent_targets(claimed: impl Iterator<Item = RowSegment>) -> Box<[RowSegment]> {
    let mut rows: Vec<RowSegment> = Vec::new();
    for segment in claimed {
        if let Some(previous) = rows.last_mut()
            && let RowTargets::Linear(Some(target)) = segment.targets
            && let RowTargets::Linear(Some(start)) = previous.targets
            && previous.end() == segment.start
            && start.checked_add(previous.len) == Some(target)
        {
            previous.len = segment.end() - previous.start;
        } else {
            rows.push(segment);
        }
    }
    rows.into_boxed_slice()
}

fn stage_block_count(stage: &ProjectionStage) -> usize {
    match stage {
        ProjectionStage::Explicit(_) => 1,
        ProjectionStage::SingletonDeclarationRun { storage, .. } => storage.scalar_count,
        ProjectionStage::SingletonAffineRun { target, .. } => target.row_count(),
    }
}

/// The row claims of one stage, in the stage's own position order.
fn stage_segments(stage: &ProjectionStage) -> Vec<RowSegment> {
    match stage {
        ProjectionStage::Explicit(block) => block
            .rows
            .iter()
            .enumerate()
            .map(|(position, &row)| RowSegment {
                start: row,
                len: 1,
                targets: RowTargets::Linear(block.y_indices.get(position).copied()),
            })
            .collect(),
        ProjectionStage::SingletonDeclarationRun {
            first_row, storage, ..
        } => {
            let ScalarSlot::Y { index, .. } = storage.base else {
                unreachable!("construction checked ranged Y storage");
            };
            vec![RowSegment {
                start: *first_row,
                len: storage.scalar_count,
                targets: RowTargets::Linear(Some(index)),
            }]
        }
        ProjectionStage::SingletonAffineRun {
            first_row, target, ..
        } => vec![RowSegment {
            start: *first_row,
            len: target.row_count(),
            targets: match target.ordered_range() {
                Some(range) => RowTargets::Linear(Some(range.start)),
                None => RowTargets::Affine {
                    first_row: *first_row,
                    target: target.clone(),
                },
            },
        }],
    }
}

/// Claim the rows of `segment` that no earlier claim owns.
fn claim(claimed: &mut BTreeMap<usize, RowSegment>, segment: RowSegment) {
    let end = segment.end();
    let mut overlapping = claimed
        .range(..end)
        .rev()
        .take_while(|(_, existing)| existing.end() > segment.start)
        .map(|(_, existing)| existing)
        .collect::<Vec<_>>();
    overlapping.reverse();
    let mut cursor = segment.start;
    let mut pieces = Vec::new();
    for existing in overlapping {
        if existing.start > cursor {
            pieces.push((cursor, existing.start));
        }
        cursor = cursor.max(existing.end());
    }
    if cursor < end {
        pieces.push((cursor, end));
    }
    for (start, stop) in pieces {
        claimed.insert(
            start,
            RowSegment {
                start,
                len: stop - start,
                targets: match &segment.targets {
                    RowTargets::Linear(y) => {
                        RowTargets::Linear(y.and_then(|y| y.checked_add(start - segment.start)))
                    }
                    targets => targets.clone(),
                },
            },
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        AffineStencilIndexStrideTerm, AlgebraicProjectionBlock, ImplicitRowTargets,
        ProjectionBlocks, RefreshScalarProgramSource, SolveVariableStorageRole,
        SolveVariableStorageRun, SolveVariableValueKind, TensorOutputMap,
    };
    use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};

    /// Reference semantics for one stage: its claim on `row`, if any.
    fn stage_claim(stage: &ProjectionStage, row: usize) -> Option<Option<ScalarSlot>> {
        match stage {
            ProjectionStage::Explicit(block) => {
                let position = block.rows.iter().position(|r| *r == row)?;
                Some(block.y_indices.get(position).copied().map(scalar_slot_y))
            }
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } => {
                let offset = row
                    .checked_sub(*first_row)
                    .filter(|offset| *offset < storage.scalar_count)?;
                let ScalarSlot::Y { index, .. } = storage.base else {
                    unreachable!();
                };
                Some(index.checked_add(offset).map(scalar_slot_y))
            }
            ProjectionStage::SingletonAffineRun {
                first_row, target, ..
            } => target
                .target_at(row.checked_sub(*first_row)?)
                .map(|y| Some(scalar_slot_y(y))),
        }
    }

    /// The reference semantics: walk the stages in order, first claim wins.
    fn walked_target(stages: &[ProjectionStage], row: usize) -> Option<ScalarSlot> {
        stages
            .iter()
            .find_map(|stage| stage_claim(stage, row))
            .flatten()
    }

    fn block(rows: &[usize], ys: &[usize]) -> ProjectionStage {
        ProjectionStage::Explicit(AlgebraicProjectionBlock {
            rows: rows.to_vec(),
            y_indices: ys.to_vec(),
            ..Default::default()
        })
    }

    fn run(first_row: usize, base: usize, count: usize) -> ProjectionStage {
        ProjectionStage::SingletonDeclarationRun {
            source: RefreshScalarProgramSource::checked(0, 0).unwrap(),
            first_row,
            declaration: 0,
            storage: SolveVariableStorageRun {
                base: scalar_slot_y(base),
                scalar_count: count,
                role: SolveVariableStorageRole::Algebraic,
                value_kind: SolveVariableValueKind::Real,
            },
        }
    }

    #[test]
    fn dense_target_ranges_respect_first_row_ownership() {
        let stages = [block(&[4], &[9]), run(2, 20, 5)];
        let index = StageIndex::build(&stages);

        assert_eq!(index.dense_target_range(2..4), Some(20..22));
        assert_eq!(index.dense_target_range(4..5), Some(9..10));
        assert_eq!(index.dense_target_range(5..7), Some(23..25));
        assert_eq!(index.dense_target_range(3..6), None);
        assert_eq!(index.dense_target_range(5..8), None);
        assert_eq!(index.dense_target_range(5..5), None);
    }

    #[test]
    fn dense_target_ranges_span_adjacent_resolved_claims() {
        let stages = [
            block(&[4], &[22]),
            run(2, 20, 5),
            run(7, 25, 3),
            block(&[10], &[]),
            run(10, 28, 3),
            run(14, 32, 2),
        ];
        let index = StageIndex::build(&stages);
        assert_eq!(index.dense_target_range(3..9), Some(21..27));
        assert_eq!(index.dense_target_range(2..10), Some(20..28));
        assert_eq!(index.dense_target_range(2..11), None);
        assert_eq!(index.dense_target_range(11..13), Some(29..31));
        assert_eq!(index.dense_target_range(11..15), None);
    }

    #[test]
    fn split_affine_claims_keep_offsets_and_refuse_a_complete_run() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 3,
                step: 1,
            }],
        };
        let map = TensorOutputMap {
            start: 8,
            strides: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: -2,
            }],
        };
        let target = AffineProjectionTarget::check(&domain, map)
            .unwrap()
            .unwrap();
        let stage = ProjectionStage::SingletonAffineRun {
            first_row: 2,
            declaration: 0,
            target,
        };
        let replayed: ProjectionStage =
            serde_json::from_str(&serde_json::to_string(&stage).unwrap()).unwrap();
        assert_eq!(
            stage, replayed,
            "wire replay preserves the checked affine target"
        );
        let blocks = ProjectionBlocks::from_stages(vec![stage.clone()]).unwrap();
        let targets = ImplicitRowTargets::from_projection(&blocks);
        assert!(targets.affine_target(2..5).is_some());
        assert_eq!(
            blocks.declaration_runs().count(),
            0,
            "an affine run is no declaration run"
        );
        for (ordinal, (row, index)) in [(2, 8), (3, 6), (4, 4)].into_iter().enumerate() {
            let receipt = &blocks.scalar_blocks()[ordinal];
            assert_eq!(receipt.rows, [row]);
            assert_eq!(receipt.y_indices, [index]);
            assert_eq!(blocks.scalar_block_at(ordinal).as_deref(), Some(receipt));
        }

        let blocks = ProjectionBlocks::from_stages(vec![block(&[3], &[15]), stage]).unwrap();
        let targets = ImplicitRowTargets::from_projection(&blocks);
        assert_eq!(targets.target_at(2), Some(scalar_slot_y(8)));
        assert_eq!(targets.target_at(3), Some(scalar_slot_y(15)));
        assert_eq!(targets.target_at(4), Some(scalar_slot_y(4)));
        assert!(targets.affine_target(2..5).is_none());
        assert!(targets.affine_target(2..3).is_none());
        assert!(targets.affine_target(4..5).is_none());
    }

    #[test]
    fn indexed_lookups_equal_the_ordered_stage_walk() {
        let stages = vec![
            block(&[7, 3, 7], &[40, 41, 42]),
            run(10, 100, 5),
            block(&[12, 20, 21], &[50, 51]),
            run(0, 200, 0),
            run(11, 300, 8),
            block(&[], &[]),
            run(30, 400, 3),
        ];
        let blocks = ProjectionBlocks::from_stages(stages.clone()).unwrap();
        for row in 0..40 {
            assert_eq!(
                blocks.target_at_row(row),
                walked_target(&stages, row),
                "row {row}"
            );
        }
        // Logical block ordinals: stage 0 -> 0, run -> 1..=5, stage 2 -> 6,
        // empty run -> none, run -> 7..=14, empty block -> 15, run -> 16..=18.
        let expect_explicit = [(0, true), (6, true), (15, true), (1, false), (19, false)];
        for (ordinal, is_explicit) in expect_explicit {
            assert_eq!(
                blocks.explicit_block_at(ordinal).is_some(),
                is_explicit,
                "{ordinal}"
            );
        }
        let reference = blocks.scalar_blocks();
        assert_eq!(reference.len(), blocks.len());
        for (ordinal, expected) in reference.iter().enumerate() {
            assert_eq!(blocks.scalar_block_at(ordinal).as_deref(), Some(expected));
        }
        assert!(blocks.scalar_block_at(reference.len()).is_none());
        assert_eq!(
            blocks.declaration_runs().collect::<Vec<_>>(),
            [1..6, 7..15, 16..19],
            "each run that owns a block, by its logical blocks"
        );
        for run in blocks.declaration_runs() {
            assert!(
                run.clone()
                    .all(|ordinal| reference[ordinal].rows.len() == 1)
            );
            assert!(
                run.clone()
                    .all(|ordinal| blocks.explicit_block_at(ordinal).is_none())
            );
        }
    }
}
