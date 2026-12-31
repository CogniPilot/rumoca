// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Mapping for a resident producer and consumer with independent batch elements.

use crate::CodegenError;
use minijinja::{Error, ErrorKind, Value};
use rumoca_phase_schedule::triangle;
use serde::{Deserialize, Serialize};

/// Access strategy for a repeated symmetric mass product. Sparse panels
/// require the producer to supply and check the structural ancestry.
#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum MassProduct {
    #[default]
    Packed,
    SparsePanels,
    CachedPanels,
}

/// Placement of the single-warp solve and its checkpoint output.
#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum RecordSchedule {
    #[default]
    Standard,
    /// Distribute the leading triangular rows and keep the mass tail in shared memory.
    Distributed,
    /// Stage the same tail in dead projection scratch only during a product.
    Staged,
}

/// Physical launch options for the two entries. Zero minimum occupancy
/// leaves the allocation decision to the CUDA compiler.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(default, deny_unknown_fields)]
pub struct CudaPairLaunch {
    pub threads: [u32; 2],
    /// One scalar owner per thread or a cooperative group per owner.
    pub workers_per_world: [u32; 2],
    /// Inline nested typed calls, or let NVCC compile owners separately.
    pub inline_calls: bool,
    pub min_blocks_per_sm: [u32; 2],
    /// Override the consumer's compiler bound only on the record entry.
    /// Zero inherits the regular consumer bound.
    pub record_blocks_per_sm: u32,
    pub record_schedule: RecordSchedule,
    /// Optional launch-time occupancy ceilings, independent of the compiler's
    /// register budget. Zero leaves a stage's compiled occupancy unchanged.
    pub max_blocks_per_sm: [u32; 2],
    /// Optional descending order by the producer's declared work count.
    pub order: Option<BucketOrder>,
    /// Number of consecutive factor pivots that share a trailing loop extent.
    pub pivot_band: u32,
    /// Unroll count inside a band. Changing it never reorders the pivots.
    pub pivot_unroll: u32,
    /// Peel leading pivots when at most this many rows exceed one warp.
    /// Zero keeps all excess rows in the trailing block.
    pub max_peeled_rows: u32,
    /// Maximum rows owned by one lane per triangular tile. For systems
    /// wider than a warp, tiling also folds adjacent equal supports in the
    /// transpose product. Zero keeps fixed strides and fixed vector owners.
    pub triangle_rows: u32,
    /// Load the tile mapping once per lane before the Newton iterations.
    pub preload_triangle: bool,
    /// Leading width for single-contact updates. Zero reuses the group layout.
    pub singleton_panel: u32,
    /// Pack scene pairs into words and read the next batch during the current one.
    pub prefetch_pairs: bool,
    /// Run capsule–box narrow-phase calls together and merge hits in pair order.
    pub group_box_contacts: bool,
    pub mass_product: MassProduct,
    /// Number of contact groups to retain in shared memory for repeated
    /// Jacobian products. Zero reads all groups from the exchange buffer.
    pub jacobian_groups: u32,
    /// Adjacent compact columns per store. The binding must also prove
    /// the row stride and the consumer's padded read extent.
    pub jacobian_store_width: u32,
    /// Publish proved warp-wide consumer loop decisions with CUDA votes.
    /// Lane-local predicates and the producer's work ordering stay unchanged.
    pub uniform_control: bool,
    /// Schedule a proven lane-local ordered fold with the update that
    /// produces each term. Requires a cooperating operator implementation.
    pub fuse_update_fold: bool,
    /// Optional independent band width and unroll for the producer's factor.
    pub producer_pivots: Option<[u32; 2]>,
    /// Number of complete warp batches to accumulate before draining the
    /// producer's stable prefix queue. Zero retains all pending indices.
    pub queue_batches: u32,
}

impl Default for CudaPairLaunch {
    fn default() -> Self {
        Self {
            threads: [32; 2],
            workers_per_world: [1; 2],
            inline_calls: true,
            min_blocks_per_sm: [0; 2],
            record_blocks_per_sm: 0,
            record_schedule: RecordSchedule::Standard,
            max_blocks_per_sm: [0; 2],
            order: None,
            pivot_band: 32,
            pivot_unroll: 2,
            max_peeled_rows: 3,
            triangle_rows: 0,
            preload_triangle: false,
            singleton_panel: 0,
            prefetch_pairs: false,
            group_box_contacts: false,
            mass_product: MassProduct::Packed,
            jacobian_groups: 0,
            jacobian_store_width: 1,
            uniform_control: false,
            fuse_update_fold: false,
            producer_pivots: None,
            queue_batches: 1,
        }
    }
}

/// Counts at and above the last bucket saturate there. No item is discarded.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct BucketOrder {
    pub buckets: u32,
    pub width: u32,
}

impl CudaPairLaunch {
    fn validate_record(self) -> Result<(), CodegenError> {
        let distributed = self.record_schedule != RecordSchedule::Standard;
        if self.record_blocks_per_sm > 32
            || ((distributed || self.record_blocks_per_sm != 0)
                && self.workers_per_world != [32; 2])
        {
            return Err(CodegenError::template(
                "CUDA checkpoint scheduling requires cooperative stages and at most 32 blocks per SM",
            ));
        }
        if distributed
            && (self.mass_product != MassProduct::CachedPanels
                || self.max_peeled_rows < 4
                || !self.uniform_control)
        {
            return Err(CodegenError::template(
                "Distributed checkpoint solves require cached panels, at least four peeled rows and uniform control",
            ));
        }
        Ok(())
    }

    pub(super) fn validate(self) -> Result<(), CodegenError> {
        self.validate_record()?;
        if self.max_blocks_per_sm.into_iter().any(|limit| limit > 32) {
            return Err(CodegenError::template(
                "CUDA residency ceilings must be zero or at most 32 blocks per SM",
            ));
        }
        if !matches!(self.jacobian_store_width, 1 | 2 | 4)
            || (self.jacobian_store_width > 1 && self.workers_per_world != [32; 2])
        {
            return Err(CodegenError::template(
                "CUDA compact stores require width 1, or width 2 or 4 for cooperative stages",
            ));
        }
        if self.fuse_update_fold && self.workers_per_world[1] != 32 {
            return Err(CodegenError::template(
                "CUDA update and fold fusion requires a full cooperative consumer",
            ));
        }
        if self.uniform_control && self.workers_per_world[1] != 32 {
            return Err(CodegenError::template(
                "CUDA warp-wide control requires a full cooperative consumer",
            ));
        }
        if self.group_box_contacts && (self.workers_per_world[0] != 32 || self.queue_batches != 0) {
            return Err(CodegenError::template(
                "CUDA contact grouping requires a cooperative producer and a full prefix queue",
            ));
        }
        if self.prefetch_pairs && self.workers_per_world[0] != 32 {
            return Err(CodegenError::template(
                "CUDA pair prefetch requires a cooperative producer",
            ));
        }
        if self.preload_triangle && self.triangle_rows == 0 {
            return Err(CodegenError::template(
                "CUDA tile preloading requires a triangular tile map",
            ));
        }
        if self.singleton_panel > 32
            || ((self.preload_triangle || self.singleton_panel != 0)
                && self.workers_per_world[1] != 32)
        {
            return Err(CodegenError::template(
                "CUDA Hessian panels require a cooperative consumer and at most 32 columns",
            ));
        }
        if self.jacobian_groups > 32 {
            return Err(CodegenError::template(
                "CUDA contact cache cannot exceed one warp of groups",
            ));
        }
        if self.queue_batches > 32 {
            return Err(CodegenError::template(
                "CUDA prefix queues support at most 32 batches before draining",
            ));
        }
        // The cooperative factor accepts at most 41 rows and maps 32 to lanes.
        if self.max_peeled_rows > 9 {
            return Err(CodegenError::template(
                "CUDA cooperative factors can peel at most 9 leading rows",
            ));
        }
        let valid = |[band, unroll]: [u32; 2]| {
            band.is_power_of_two() && band <= 32 && unroll.is_power_of_two() && unroll <= band
        };
        if !valid([self.pivot_band, self.pivot_unroll])
            || !self.producer_pivots.is_none_or(valid)
            || self.triangle_rows > 8
        {
            return Err(CodegenError::template(
                "CUDA factor bands and unrolls require powers of two through 32, unroll <= band and at most 8 triangular rows per lane",
            ));
        }
        for (threads, blocks) in self.threads.into_iter().zip(self.min_blocks_per_sm) {
            super::check_width(threads)?;
            // A nonzero minimum must fit at least one complete resident group.
            if blocks > 32 || threads * blocks > 2048 {
                return Err(CodegenError::template(
                    "CUDA pair launch bounds exceed block or thread capacity",
                ));
            }
        }
        for (threads, workers) in self.threads.into_iter().zip(self.workers_per_world) {
            if workers != 1 && !(workers == 32 && threads == 32) {
                return Err(CodegenError::template(
                    "CUDA pair requires one thread per owner or a single cooperative warp per block",
                ));
            }
        }
        if let Some(order) = self.order
            && (!(2..=256).contains(&order.buckets) || order.width == 0)
        {
            return Err(CodegenError::template(
                "CUDA pair requires 2..256 buckets and a positive width",
            ));
        }
        Ok(())
    }
}

/// The emitter needs column, first row and stride for a lane, which fit
/// in one word. Out-of-range lanes have a first row beyond the tile.
pub(crate) fn triangle_tiles(side: u32, max_rows: u32) -> Result<Value, Error> {
    if !(1..=8).contains(&max_rows) {
        return Err(Error::new(
            ErrorKind::InvalidOperation,
            "expected 1..8 rows per lane",
        ));
    }
    let bands = triangle::fewest_bands(side, 32, max_rows).ok_or_else(|| {
        Error::new(
            ErrorKind::InvalidOperation,
            "triangular tile exceeds a warp",
        )
    })?;
    Ok(Value::from_iter(bands.iter().map(|band| {
        let mut codes=[32u32<<8;32];
        for (code,c) in codes.iter_mut().zip(band.columns()) {
            *code=c.column|(c.first<<8)|(c.stride<<16);
        }
        minijinja::context!(begin=>band.begin, end=>band.end, rows=>band.rows, lanes=>Value::from_serialize(codes))
    })))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn panels_and_prefetch_require_their_cooperative_owners() {
        for workers in [[1, 1], [32, 1], [1, 32], [32, 32]] {
            let mut plan = CudaPairLaunch {
                workers_per_world: workers,
                prefetch_pairs: true,
                ..Default::default()
            };
            assert_eq!(plan.validate().is_ok(), workers[0] == 32);
            plan.prefetch_pairs = false;
            plan.group_box_contacts = true;
            assert!(plan.validate().is_err());
            plan.queue_batches = 0;
            assert_eq!(plan.validate().is_ok(), workers[0] == 32);
            plan.group_box_contacts = false;
            plan.preload_triangle = true;
            assert!(plan.validate().is_err());
            plan.triangle_rows = 3;
            assert_eq!(plan.validate().is_ok(), workers[1] == 32);
            plan.preload_triangle = false;
            plan.singleton_panel = 32;
            assert_eq!(plan.validate().is_ok(), workers[1] == 32);
            plan.singleton_panel = 33;
            assert!(plan.validate().is_err());
        }
    }

    // Check every partial support. Columns are sorted and distinct, so a
    // bijection on lower coordinates also proves write ownership in H.
    fn check_panel(cut: usize, count: usize) {
        let span = (2 * cut).saturating_sub(32).max(cut.div_ceil(2));
        let mut writes = [[0u8; 32]; 32];
        for lane in 0..32 {
            let (col, skip) = if lane < cut {
                (lane, 0)
            } else {
                (lane - cut, span)
            };
            let first = col + skip;
            let end = count.min(cut).min(first + span);
            for row in writes.iter_mut().take(end).skip(first) {
                row[col] += 1;
            }
            for row in writes.iter_mut().take(count).skip(lane.max(cut)) {
                row[lane] += 1;
            }
        }
        for (row, cells) in writes.iter().enumerate() {
            for (col, &owners) in cells.iter().enumerate() {
                assert_eq!(owners, u8::from(row < count && col <= row));
            }
        }
    }

    #[test]
    fn singleton_panels_cover_exactly_the_lower_triangle() {
        for cut in 1..=32 {
            for count in 0..=32 {
                check_panel(cut, count);
            }
        }
    }

    #[test]
    fn prefetch_reads_exactly_the_published_pair_indices() {
        for count in (1usize..=65).chain([127, 128, 129, 32766, 32767]) {
            check_prefetch(count);
        }
    }

    fn check_prefetch(count: usize) {
        for lane in 0..32 {
            let mut next = (lane < count).then_some(lane);
            for base in (1..=count).step_by(32) {
                let id = base + lane;
                assert_eq!(next, (id <= count).then_some(id - 1));
                next = (id + 32 <= count).then_some(id + 31);
            }
            assert!(next.is_none());
        }
    }

    #[test]
    fn warp_control_requires_a_cooperative_consumer() {
        for workers in [[1, 1], [32, 1], [1, 32], [32, 32]] {
            let plan = CudaPairLaunch {
                workers_per_world: workers,
                uniform_control: true,
                ..Default::default()
            };
            assert_eq!(plan.validate().is_ok(), workers[1] == 32);
        }
    }

    #[test]
    fn grouped_stores_need_both_cooperative_stages_and_a_native_width() {
        for workers in [[1, 1], [1, 32], [32, 1], [32, 32]] {
            for width in 0..=8 {
                let plan = CudaPairLaunch {
                    workers_per_world: workers,
                    jacobian_store_width: width,
                    ..Default::default()
                };
                assert_eq!(
                    plan.validate().is_ok(),
                    width == 1 || (matches!(width, 2 | 4) && workers == [32, 32])
                );
            }
        }
    }

    #[test]
    fn update_fold_requires_single_warp_ownership() {
        for (threads, lanes, valid) in [(32, 32, true), (64, 32, false), (32, 1, false)] {
            let plan = CudaPairLaunch {
                threads: [32, threads],
                workers_per_world: [1, lanes],
                fuse_update_fold: true,
                ..Default::default()
            };
            assert_eq!(plan.validate().is_ok(), valid);
        }
    }

    #[test]
    fn jacobian_prefix_cannot_exceed_one_warp_of_groups() {
        for jacobian_groups in [0, 1, 32, 33] {
            let plan = CudaPairLaunch {
                jacobian_groups,
                ..Default::default()
            };
            assert_eq!(plan.validate().is_ok(), jacobian_groups <= 32);
        }
    }

    fn trace_transpose_warp(trace: &mut [Vec<(usize, u32)>], batch: usize, groups: &[u64]) {
        let mut starts = 1_u32;
        for (i, pair) in groups.windows(2).enumerate() {
            if pair[0] != pair[1] {
                starts |= 2 << i;
            }
        }
        while starts != 0 {
            let begin = starts.trailing_zeros() as usize;
            starts &= starts - 1;
            let end = groups.len().min(starts.trailing_zeros() as usize);
            let mut bits = groups[begin];
            assert!(bits.count_ones() <= 32);
            for lane in 0..bits.count_ones() {
                let column = bits.trailing_zeros() as usize;
                bits &= bits - 1;
                trace[column].extend((begin..end).map(|g| (batch * 32 + g, lane)));
            }
        }
    }

    // Trace (contact group, compact column) rather than a rounded sum.
    // Equal traces prove every operand and its order, including runs
    // split by a warp boundary and columns absent from intervening groups.
    fn check_ordered_transpose(masks: &[u64]) {
        let mut trace = vec![Vec::new(); 41];
        for (batch, groups) in masks.chunks(32).enumerate() {
            trace_transpose_warp(&mut trace, batch, groups);
        }
        for (column, actual) in trace.iter().enumerate() {
            let bit = 1_u64 << column;
            let expected = masks.iter().enumerate().filter_map(|(group, bits)| {
                (bits & bit != 0).then_some((group, (bits & (bit - 1)).count_ones()))
            });
            assert!(expected.eq(actual.iter().copied()), "column {column}");
        }
    }

    #[test]
    fn tiled_transpose_preserves_the_ordered_fold_per_column() {
        for packed in 0..512 {
            check_ordered_transpose(&[packed & 7, (packed >> 3) & 7, packed >> 6]);
        }
        let full = u64::from(u32::MAX) << 9;
        let columns = [full, 1 << 40, 0, (1 << 40) | 1, full];
        for repeat in [1, 2, 3, 7, 31, 32, 33] {
            let groups: Vec<_> = (0..93)
                .map(|i| columns[(i / repeat) % columns.len()])
                .collect();
            for length in [0, 1, 31, 32, 33, 63, 64, 65, 93] {
                check_ordered_transpose(&groups[..length]);
            }
        }
    }

    #[test]
    fn factor_peeling_keeps_the_narrow_default_and_bounds_the_prefix() {
        let default: CudaPairLaunch = serde_json::from_str("{}").unwrap();
        assert_eq!(default.max_peeled_rows, 3);
        for width in [0, 1, 3, 4, 9, 10] {
            let plan: CudaPairLaunch =
                serde_json::from_value(serde_json::json!({"max_peeled_rows": width})).unwrap();
            assert_eq!(plan.max_peeled_rows, width);
            assert_eq!(plan.validate().is_ok(), width <= 9);
        }
    }

    #[test]
    fn checkpoint_placements_require_a_cooperative_wide_solve() {
        let mut launch = CudaPairLaunch::default();
        assert_eq!(launch.record_schedule, RecordSchedule::Standard);
        assert_eq!(launch.record_blocks_per_sm, 0);
        launch.record_blocks_per_sm = 1;
        assert!(launch.validate().is_err());
        launch.workers_per_world = [32; 2];
        launch.validate().unwrap();
        launch.record_blocks_per_sm = 33;
        assert!(launch.validate().is_err());
        launch.record_blocks_per_sm = 32;
        launch.validate().unwrap();

        for record_schedule in [RecordSchedule::Distributed, RecordSchedule::Staged] {
            let plan = CudaPairLaunch {
                record_schedule,
                max_peeled_rows: 4,
                mass_product: MassProduct::CachedPanels,
                uniform_control: true,
                ..launch
            };
            for jacobian_groups in [0, 1, 4, 7, 32] {
                CudaPairLaunch {
                    jacobian_groups,
                    ..plan
                }
                .validate()
                .unwrap();
            }
            for invalid in [
                CudaPairLaunch {
                    workers_per_world: [1, 32],
                    ..plan
                },
                CudaPairLaunch {
                    max_peeled_rows: 3,
                    ..plan
                },
                CudaPairLaunch {
                    mass_product: MassProduct::SparsePanels,
                    ..plan
                },
                CudaPairLaunch {
                    uniform_control: false,
                    ..plan
                },
            ] {
                assert!(invalid.validate().is_err());
            }
        }
    }

    #[test]
    fn checkpoint_target_uses_named_placements_with_independent_bounds() {
        for (target, expected) in [
            ("standard", RecordSchedule::Standard),
            ("distributed", RecordSchedule::Distributed),
            ("staged", RecordSchedule::Staged),
        ] {
            let launch: CudaPairLaunch = serde_json::from_value(serde_json::json!({
                "record_schedule": target,
                "record_blocks_per_sm": 10,
                "min_blocks_per_sm": [12, 2]
            }))
            .unwrap();
            assert_eq!(launch.record_schedule, expected);
            assert_eq!(launch.record_blocks_per_sm, 10);
            assert_eq!(launch.min_blocks_per_sm, [12, 2]);
        }
        assert!(serde_json::from_str::<CudaPairLaunch>(r#"{"record_schedule":"other"}"#).is_err());
    }

    type Tag = (usize, usize);

    fn trace_panel(lane: usize, panel: &[Tag; 32], row: &mut [Vec<(Tag, Tag)>]) {
        for (packet, chunk) in panel.as_chunks::<4>().0.iter().enumerate() {
            for (offset, &tag) in chunk.iter().enumerate() {
                row[4 * packet + offset].push((panel[lane], tag));
            }
        }
    }

    fn check_peel(extra: usize) {
        let mut columns = [[(0, 0); 32]; 2];
        let mut traces = vec![vec![Vec::new(); 32]; 32];
        for pivot in 0..extra {
            let panel = &mut columns[pivot % 2];
            *panel = std::array::from_fn(|lane| (extra + lane, pivot));
            for (lane, row) in traces.iter_mut().enumerate() {
                trace_panel(lane, panel, row);
            }
        }
        for (i, row) in traces.iter().enumerate() {
            for (j, actual) in row.iter().enumerate().take(i + 1) {
                let expected = (0..extra).map(|k| ((extra + i, k), (extra + j, k)));
                assert!(expected.eq(actual.iter().copied()));
            }
        }
    }

    // A tag identifies the source coefficient regardless of its floating
    // point value. Check the pivot operands in order on every live cell.
    #[test]
    fn distributed_peel_visits_the_same_ordered_pairs() {
        for extra in 4..=9 {
            check_peel(extra);
        }
    }

    fn begin(row: usize) -> usize {
        row * (row + 1) / 2
    }

    fn tail_registers(lane: usize, extra: usize, head: usize) -> [Option<Tag>; 2] {
        let mut cap = [None; 2];
        for row in 0..extra {
            let start = begin(row) - if row < head { 0 } else { begin(head) };
            if (start..=start + row).contains(&lane) {
                let owner = &mut cap[usize::from(row >= head)];
                assert!(owner.replace((row, lane - start)).is_none());
            }
        }
        cap
    }

    fn tail_slots(extra: usize) -> Vec<Option<Tag>> {
        let head = extra.min(7);
        let split = begin(head);
        let mut slots = vec![None; begin(extra)];
        for lane in 0..32 {
            let cap = tail_registers(lane, extra, head);
            if lane < split {
                slots[lane] = cap[0];
            }
            if split + lane < slots.len() {
                slots[split + lane] = cap[1];
            }
        }
        slots
    }

    #[test]
    fn staged_tail_has_one_owner_and_one_source_per_word() {
        for extra in 4usize..=9 {
            let slots = tail_slots(extra);
            for cell in 0..extra * extra {
                let (i, j) = (cell / extra, cell % extra);
                let tag = (i.max(j), i.min(j));
                assert_eq!(slots[begin(tag.0) + tag.1], Some(tag));
            }
        }
    }

    #[test]
    fn validate_each_region_and_the_optional_work_order() {
        let launch = CudaPairLaunch {
            threads: [32, 64],
            min_blocks_per_sm: [12, 11],
            max_blocks_per_sm: [0, 4],
            order: Some(BucketOrder {
                buckets: 64,
                width: 2,
            }),
            ..Default::default()
        };
        launch.validate().unwrap();
        CudaPairLaunch::default().validate().unwrap();
        for t in [
            CudaPairLaunch {
                max_blocks_per_sm: [33, 0],
                ..launch
            },
            CudaPairLaunch {
                pivot_band: 0,
                ..launch
            },
            CudaPairLaunch {
                pivot_band: 6,
                ..launch
            },
            CudaPairLaunch {
                pivot_band: 64,
                ..launch
            },
            CudaPairLaunch {
                pivot_band: 4,
                pivot_unroll: 8,
                ..launch
            },
            CudaPairLaunch {
                pivot_unroll: 0,
                ..launch
            },
            CudaPairLaunch {
                triangle_rows: 9,
                ..launch
            },
            CudaPairLaunch {
                queue_batches: 33,
                ..launch
            },
            CudaPairLaunch {
                producer_pivots: Some([16, 32]),
                ..launch
            },
            CudaPairLaunch {
                producer_pivots: Some([3, 2]),
                ..launch
            },
            CudaPairLaunch {
                threads: [0, 64],
                ..launch
            },
            CudaPairLaunch {
                workers_per_world: [1, 32],
                ..launch
            },
            CudaPairLaunch {
                workers_per_world: [16, 1],
                ..launch
            },
            CudaPairLaunch {
                threads: [32, 1024],
                ..launch
            },
            CudaPairLaunch {
                min_blocks_per_sm: [33, 1],
                ..launch
            },
            CudaPairLaunch {
                order: Some(BucketOrder {
                    buckets: 1,
                    width: 1,
                }),
                ..launch
            },
            CudaPairLaunch {
                order: Some(BucketOrder {
                    buckets: 64,
                    width: 0,
                }),
                ..launch
            },
            CudaPairLaunch {
                order: Some(BucketOrder {
                    buckets: 257,
                    width: 2,
                }),
                ..launch
            },
        ] {
            assert!(t.validate().is_err());
        }
    }
}
