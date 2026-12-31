// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Divide a fixed parallelism budget between independent instances.
//!
//! A caller may use this for a strided loop whose workers own disjoint
//! residue classes. The maximum is a legal upper bound on the stride, not
//! a bound on how many elements the loop visits.

pub mod cyclic;
pub mod grid;

/// Allocate whole groups per instance. A group may represent a scalar
/// worker, a vector of lanes, or one team working on a single item.
/// Even when instances outnumber available workers, each instance gets
/// at least one group, and runs in a later wave if necessary.
pub fn strided_width(
    instances: u32,
    limit: u32,
    group_width: u32,
    resident_groups: u64,
    waves: u32,
) -> Option<u32> {
    let groups = limit.checked_div(group_width)?;
    if groups == 0 || resident_groups == 0 || waves == 0 {
        return None;
    }
    let budget = u128::from(resident_groups) * u128::from(waves);
    let per_instance = budget.checked_div(u128::from(instances))?;
    Some(per_instance.clamp(1, u128::from(groups)) as u32 * group_width)
}

/// Resource limits of a target whose register file is partitioned by warp.
/// A target with a unified register file has one partition.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LaunchLimits {
    pub multiprocessors: u32,
    pub warp_size: u32,
    pub warps_per_sm: u32,
    pub blocks_per_sm: u32,
    /// Number of registers across all partitions on one multiprocessor.
    pub registers_per_sm: u32,
    pub register_partitions: u32,
    /// Maximum addressable registers per thread.
    pub registers_per_thread: u32,
    /// Allocation quantum in registers per thread of a full warp.
    pub register_granularity: u32,
    /// Usable shared memory after choosing a cache partition.
    pub shared_bytes_per_sm: u32,
}

/// Fixed grid and block resources for one already legal deployment.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LaunchShape {
    /// Total blocks in the grid, including a partially occupied final block.
    pub blocks: u32,
    /// Threads per block.
    pub threads: u32,
    /// Charged shared bytes per block including allocation rounding and overhead.
    pub shared_bytes: u32,
    /// Registers per thread from the default build. Zero uses the target maximum.
    pub default_registers: u32,
}

struct Residency {
    warps: u32,
    partitions: u32,
    /// Number of full-warp register allocation quanta in each partition.
    quanta: u32,
    /// Ceiling from block slots, warp slots, and shared memory.
    capacity: u32,
}

impl Residency {
    fn new(limits: LaunchLimits, shape: LaunchShape) -> Option<Self> {
        if limits.warp_size == 0 || limits.register_granularity == 0 || limits.multiprocessors == 0
        {
            return None;
        }
        let partitions = limits.register_partitions;
        let quanta = limits.registers_per_sm.checked_div(partitions)?
            / limits.warp_size
            / limits.register_granularity;
        let warps = shape.threads.div_ceil(limits.warp_size);
        let shared = limits
            .shared_bytes_per_sm
            .checked_div(shape.shared_bytes)
            .unwrap_or(u32::MAX);
        let capacity = limits
            .blocks_per_sm
            .min(limits.warps_per_sm.checked_div(warps)?)
            .min(shared);
        Some(Self {
            warps,
            partitions,
            quanta,
            capacity,
        })
    }

    fn blocks(&self, quanta_per_warp: u32) -> u32 {
        // Each partition can admit only whole warps. Any spare registers
        // in different partitions cannot be pooled to admit another warp.
        let per_partition = self.quanta / quanta_per_warp;
        self.capacity
            .min(per_partition * self.partitions / self.warps)
    }

    fn budget(&self, required: u32) -> Option<u32> {
        if required == 0 || required > self.capacity {
            return None;
        }
        // Even an otherwise balanced assignment must fit this many
        // whole warps into the busiest register partition.
        let busiest = required.checked_mul(self.warps)?.div_ceil(self.partitions);
        let quanta = self.quanta.checked_div(busiest)?;
        (quanta > 0).then_some(quanta)
    }

    fn cliff(&self, required: u32) -> Option<u32> {
        // The loosest ceiling represents every bound on its plateau.
        self.budget(required).map(|quanta| self.blocks(quanta))
    }
}

fn register_geometry(limits: LaunchLimits, threads: u32) -> Option<Residency> {
    Residency::new(
        limits,
        LaunchShape {
            blocks: 1,
            threads,
            shared_bytes: 0,
            default_registers: 0,
        },
    )
}

/// Largest per-thread register allocation compatible with the declared
/// block size and minimum blocks per multiprocessor. This is the register
/// budget alone. Shared memory and the actual grid can lower residency.
///
/// Return `None` for an absent request or missing or infeasible geometry.
/// The budget constrains predictions. Use the compiled allocation and
/// driver occupancy when verifying a launch.
pub fn register_budget(limits: LaunchLimits, threads: u32, minimum_blocks: u32) -> Option<u32> {
    let model = register_geometry(limits, threads)?;
    let quanta = model.budget(minimum_blocks)?;
    let ceiling = quanta
        .checked_mul(limits.register_granularity)?
        .min(limits.registers_per_thread);
    (ceiling > 0).then_some(ceiling)
}

/// One explicit minimum block count per distinct compiler register budget.
/// A different budget can change instructions and spills even if the grid
/// fits in a single wave or shared memory already limits concurrency.
/// Keep the compiler default separately, as well as occupancy-based choices.
pub fn register_bound_candidates(limits: LaunchLimits, threads: u32) -> Vec<u32> {
    let Some(model) = register_geometry(limits, threads) else {
        return Vec::new();
    };
    if limits.registers_per_thread == 0 {
        return Vec::new();
    }
    let maximum = limits
        .registers_per_thread
        .div_ceil(limits.register_granularity);
    let mut candidates = Vec::new();
    let mut required = 1;
    while let Some(quanta) = model.budget(required) {
        // Jump to the last count with this budget, including the first
        // plateau where the per-thread architectural limit is binding.
        let last = model.blocks(quanta.min(maximum));
        candidates.push(last);
        let Some(next) = last.checked_add(1) else {
            break;
        };
        required = next;
    }
    candidates
}

/// Estimate blocks per multiprocessor for a compiled or predicted allocation.
/// Grid tails do not change device capacity. An infeasible or unknown
/// allocation yields zero. The device's occupancy query remains authoritative.
pub fn resident_blocks(limits: LaunchLimits, shape: LaunchShape) -> u32 {
    if shape.default_registers == 0 || shape.default_registers > limits.registers_per_thread {
        return 0;
    }
    Residency::new(limits, shape).map_or(0, |model| {
        model.blocks(
            shape
                .default_registers
                .div_ceil(limits.register_granularity),
        )
    })
}

/// Propose minimum resident blocks per multiprocessor for a fixed block size.
/// The first candidate is always the unmodified compiler default (`None`).
/// Missing limits, empty grids and infeasible shapes yield only that baseline.
///
/// Register allocation has cliffs. A tighter bound can force spills yet admit
/// no more blocks, or admit more blocks while leaving the same final wave.
/// Jump directly to the next smaller whole-grid wave count and emit one
/// representative per distinct register ceiling. This prunes by a uniform
/// work estimate. Verify actual occupancy, spills and time after compilation.
pub fn launch_bounds_candidates(limits: LaunchLimits, shape: LaunchShape) -> Vec<Option<u32>> {
    let mut candidates = vec![None];
    let Some(model) = Residency::new(limits, shape) else {
        return candidates;
    };
    let registers = match shape.default_registers {
        0 => limits.registers_per_thread,
        measured => measured,
    };
    if registers == 0 || registers > limits.registers_per_thread {
        return candidates;
    }
    let demand = shape.blocks.div_ceil(limits.multiprocessors);
    // For large blocks an unknown default at maximum registers may not fit.
    // A legal compiler default must always admit at least one block.
    let mut resident = model
        .blocks(registers.div_ceil(limits.register_granularity))
        .max(1);
    let mut waves = demand.div_ceil(resident);
    while waves > 1 {
        let required = demand.div_ceil(waves - 1);
        let Some(next) = model.cliff(required) else {
            break;
        };
        resident = next.min(demand);
        candidates.push(Some(resident));
        waves = demand.div_ceil(resident);
    }
    candidates
}

#[cfg(test)]
mod tests {
    use super::{
        LaunchLimits, LaunchShape, launch_bounds_candidates, register_bound_candidates,
        register_budget, resident_blocks, strided_width,
    };

    #[test]
    fn register_cliffs_and_shared_limits_are_joint_constraints() {
        let block = LaunchShape {
            blocks: 1,
            threads: 32,
            shared_bytes: 0,
            default_registers: 128,
        };
        assert_eq!(resident_blocks(LIMITS, block), 16);
        assert_eq!(
            resident_blocks(
                LIMITS,
                LaunchShape {
                    default_registers: 129,
                    ..block
                }
            ),
            12
        );
        assert_eq!(
            resident_blocks(
                LIMITS,
                LaunchShape {
                    shared_bytes: 10240,
                    ..block
                }
            ),
            10
        );
        assert_eq!(
            resident_blocks(
                LIMITS,
                LaunchShape {
                    default_registers: 0,
                    ..block
                }
            ),
            0
        );
        assert_eq!(
            resident_blocks(
                LIMITS,
                LaunchShape {
                    threads: 0,
                    ..block
                }
            ),
            0
        );
    }

    #[test]
    fn invalid_or_empty_domains_have_no_launch() {
        assert_eq!(strided_width(0, 9, 1, 2, 1), None);
        assert_eq!(strided_width(4, 7, 8, 2, 1), None);
        assert_eq!(strided_width(4, 9, 0, 2, 1), None);
        assert_eq!(strided_width(4, 9, 1, 0, 1), None);
        assert_eq!(strided_width(4, 9, 1, 2, 0), None);
    }

    #[test]
    fn groups_stay_aligned_while_scaling_independent_instances() {
        assert_eq!(strided_width(4, 17, 4, 8, 2), Some(16));
        assert_eq!(strided_width(8, 17, 4, 8, 2), Some(8));
        assert_eq!(strided_width(100, 17, 4, 8, 2), Some(4));
        assert_eq!(strided_width(1, 17, 4, u64::MAX, u32::MAX), Some(16));
    }

    const LIMITS: LaunchLimits = LaunchLimits {
        multiprocessors: 82,
        warp_size: 32,
        warps_per_sm: 48,
        blocks_per_sm: 16,
        registers_per_sm: 65536,
        register_partitions: 4,
        registers_per_thread: 255,
        register_granularity: 8,
        shared_bytes_per_sm: 102400,
    };

    const GRID: LaunchShape = LaunchShape {
        blocks: 8192,
        threads: 32,
        shared_bytes: 0,
        default_registers: 0,
    };

    fn check_budgets(hw: LaunchLimits, threads: u32) {
        for minimum in 1..=hw.blocks_per_sm + 1 {
            let expected = (1..=hw.registers_per_thread).rev().find(|&registers| {
                let shape = LaunchShape {
                    threads,
                    default_registers: registers,
                    ..GRID
                };
                resident_blocks(hw, shape) >= minimum
            });
            assert_eq!(register_budget(hw, threads, minimum), expected);
        }
    }

    fn check_boundaries(hw: LaunchLimits, threads: u32) {
        let all = (1..=hw.blocks_per_sm)
            .filter(|&n| register_budget(hw, threads, n) != register_budget(hw, threads, n + 1))
            .collect::<Vec<_>>();
        assert_eq!(register_bound_candidates(hw, threads), all);
    }

    #[test]
    fn allocation_budget_is_the_last_feasible_register_across_targets() {
        for (partitions, granularity) in [(1, 1), (1, 16), (2, 4), (4, 8), (6, 12)] {
            let hw = LaunchLimits {
                register_partitions: partitions,
                register_granularity: granularity,
                ..LIMITS
            };
            for threads in [1, 32, 33, 64, 128, 256, 1024] {
                check_budgets(hw, threads);
            }
        }
    }

    #[test]
    fn compiler_budgets_cover_even_thresholds_hidden_by_wave_pruning() {
        assert_eq!(register_bound_candidates(LIMITS, 32), [8, 12, 16]);
        assert_eq!(register_bound_candidates(LIMITS, 0), []);
        for partitions in [1, 2, 3, 4, 8] {
            let hw = LaunchLimits {
                register_partitions: partitions,
                ..LIMITS
            };
            for threads in [1, 32, 33, 64, 128, 192, 256, 512, 1024] {
                check_boundaries(hw, threads);
            }
        }
    }

    #[test]
    fn explicit_bounds_include_the_partial_partition_and_the_thread_cap() {
        assert_eq!(register_budget(LIMITS, 32, 0), None);
        assert_eq!(register_budget(LIMITS, 32, 8), Some(255));
        for minimum in 9..=12 {
            assert_eq!(register_budget(LIMITS, 32, minimum), Some(168));
        }
        assert_eq!(register_budget(LIMITS, 32, 13), Some(128));
        assert_eq!(register_budget(LIMITS, 33, 5), Some(168));
        assert_eq!(register_budget(LIMITS, 0, 1), None);
        assert_eq!(
            register_budget(
                LaunchLimits {
                    register_partitions: 0,
                    ..LIMITS
                },
                32,
                12
            ),
            None
        );
    }

    #[test]
    fn only_distinct_register_cliffs_survive() {
        // Each partition can hold two warps at 169 registers, three at
        // 168 and four at 128. Padding the last warp still uses 32 lanes.
        let bounds = |default_registers| {
            launch_bounds_candidates(
                LIMITS,
                LaunchShape {
                    default_registers,
                    threads: 31,
                    ..GRID
                },
            )
        };
        assert_eq!(bounds(0), [None, Some(12), Some(16)]);
        assert_eq!(bounds(169), bounds(0));
        assert_eq!(bounds(168), [None, Some(16)]);
        assert_eq!(bounds(129), bounds(168));
        assert_eq!(bounds(128), [None]);
    }

    #[test]
    fn shared_memory_and_warp_slots_limit_residency() {
        let bounds = |shared_bytes| {
            launch_bounds_candidates(
                LIMITS,
                LaunchShape {
                    shared_bytes,
                    ..GRID
                },
            )
        };
        assert_eq!(bounds(9216), [None, Some(11)]);
        assert_eq!(bounds(12800), [None]);
        let limits = LaunchLimits {
            warps_per_sm: 11,
            ..LIMITS
        };
        let grid = LaunchShape {
            threads: 33,
            ..GRID
        };
        assert_eq!(launch_bounds_candidates(limits, grid), [None, Some(5)]);
    }

    #[test]
    fn skip_equal_wave_counts_and_keep_the_partial_tail() {
        let bounds = |blocks| launch_bounds_candidates(LIMITS, LaunchShape { blocks, ..GRID });
        assert_eq!(bounds(82 * 8), [None]);
        assert_eq!(bounds(82 * 8 + 1), [None, Some(9)]);
        // 12 and 16 blocks both need two waves. Keep the looser bound.
        assert_eq!(bounds(82 * 22), [None, Some(12)]);
        assert_eq!(bounds(82 * 16), [None, Some(16)]);
        assert_eq!(bounds(82 * 24 + 1), [None, Some(12), Some(16)]);
    }

    #[test]
    fn unified_file_and_coarse_register_granularity_skip_unreachable_counts() {
        let limits = LaunchLimits {
            multiprocessors: 1,
            warp_size: 8,
            register_partitions: 1,
            registers_per_sm: 512,
            register_granularity: 16,
            registers_per_thread: 64,
            ..LIMITS
        };
        // Four quanta per SM. Three resident warps would require the same
        // one-quantum limit as four resident warps.
        let grid = LaunchShape { threads: 8, ..GRID };
        assert_eq!(
            launch_bounds_candidates(limits, grid),
            [None, Some(2), Some(4)]
        );
    }

    #[test]
    fn missing_resources_and_empty_grids_keep_the_default() {
        for limits in [
            LaunchLimits {
                register_partitions: 0,
                ..LIMITS
            },
            LaunchLimits {
                register_granularity: 0,
                ..LIMITS
            },
            LaunchLimits {
                multiprocessors: 0,
                ..LIMITS
            },
            LaunchLimits {
                warp_size: 0,
                ..LIMITS
            },
            LaunchLimits {
                registers_per_sm: 0,
                ..LIMITS
            },
        ] {
            assert_eq!(launch_bounds_candidates(limits, GRID), [None]);
        }
        for grid in [
            LaunchShape { blocks: 0, ..GRID },
            LaunchShape { threads: 0, ..GRID },
            LaunchShape {
                shared_bytes: u32::MAX,
                ..GRID
            },
            LaunchShape {
                default_registers: 256,
                ..GRID
            },
        ] {
            assert_eq!(launch_bounds_candidates(LIMITS, grid), [None]);
        }
    }
}
