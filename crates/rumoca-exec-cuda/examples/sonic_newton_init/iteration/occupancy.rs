// SPDX-License-Identifier: Apache-2.0
// Launch sizing follows MuJoCo Warp 4.2.0, solver.py and warp_util.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Size strided work per world from device-wide kernel residency.

use rumoca_pass_schedule::worksharing::strided_width;

#[derive(Clone, Copy)]
pub(crate) enum Ownership {
    /// A warp owns each sparse Hessian group. Extra waves cover converged worlds.
    Group,
    /// A thread owns each row. Keep one wave and whole warps for prefix scans.
    Row,
}

impl Ownership {
    pub(super) fn width(self, worlds: u32, limit: u32, threads: u32, blocks: u64) -> Option<u32> {
        let warps = blocks.checked_mul(u64::from(threads / 32))?;
        match self {
            Self::Group => strided_width(worlds, limit, 1, warps, 6),
            Self::Row => strided_width(worlds, limit, 32, warps, 1),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Ownership::{Group, Row};

    #[test]
    fn one_wave_of_rows_and_six_waves_of_groups_respect_the_capture() {
        // 512 blocks of 128 threads fill 2,048 warps on this example device.
        for (worlds, slots, rows) in [(4, 448, 448), (512, 24, 128), (8192, 1, 32)] {
            assert_eq!(Group.width(worlds, 448, 128, 512), Some(slots));
            assert_eq!(Row.width(worlds, 448, 128, 512), Some(rows));
        }
        assert_eq!(Group.width(512, 7, 128, 512), Some(7));
        assert_eq!(Row.width(512, 96, 128, 512), Some(96));
    }

    #[test]
    fn strided_groups_cover_each_row_once_and_fit_the_record_counter() {
        for slots in 1..=448_usize {
            let mut hits = [0; 448];
            for slot in 0..slots {
                for row in (slot..hits.len()).step_by(slots) {
                    hits[row] += 1;
                }
            }
            assert_eq!(hits, [1; 448]);
            let entries = (23_usize * 24 / 2).div_ceil(32);
            let records = 8192 * 448_usize.next_multiple_of(slots) * 32 * entries;
            assert!(i32::try_from(records).is_ok());
        }
    }
}
