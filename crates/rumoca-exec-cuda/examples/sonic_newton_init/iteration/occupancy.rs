// SPDX-License-Identifier: Apache-2.0
// Launch sizing follows MuJoCo Warp 4.1.0 and 4.2.0, solver.py and warp_util.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Size strided work per world from device-wide kernel residency.

use crate::{Result, resident_limits::Config};
use rumoca_phase_schedule::worksharing::strided_width;
use std::{fs, io::ErrorKind, path::Path};

// The resident pitch may exceed either launch budget. Contacts are pooled
// across the batch, so a world with more than its share still gets processed.
#[derive(Clone, Copy)]
pub(crate) enum Budget {
    Rows,
    Contacts,
}

impl Budget {
    pub(crate) fn live(self, config: &Config, storage: u32) -> Result<u32> {
        if config.mjlab_live_worlds.is_none() {
            return Ok(storage);
        }
        let policy = config
            .mjlab_update
            .get(1)
            .ok_or("missing MJLab policy capture")?;
        let name = match self {
            Self::Rows => "njmax",
            Self::Contacts => "naconmax",
        };
        let mut budget = None;
        for path in [Some(policy), config.mjlab_check_sampling.as_ref()]
            .into_iter()
            .flatten()
        {
            let Some(total) = read_word(path, name)? else {
                continue;
            };
            let divisor = match self {
                Self::Rows => 1,
                Self::Contacts => read_word(path, "worlds")?.ok_or("missing capture width")?,
            };
            let width = per_world(total, divisor, storage)
                .ok_or_else(|| format!("invalid MJLab {name} {total} for {divisor} worlds"))?;
            if budget
                .replace(width)
                .is_some_and(|previous| previous != width)
            {
                return Err(format!("MJLab captures disagree on per-world {name}").into());
            }
        }
        if let Some(limit) = budget {
            println!("Live MJLab {name} budget {limit} per world, resident pitch {storage}");
            Ok(limit)
        } else {
            println!("Legacy MJLab capture without {name}, using resident pitch {storage}");
            Ok(storage)
        }
    }
}

fn per_world(total: u32, worlds: u32, storage: u32) -> Option<u32> {
    let width = total.checked_div(worlds)?;
    ((1..=storage).contains(&width) && width * worlds == total).then_some(width)
}

fn read_word(root: &Path, name: &str) -> Result<Option<u32>> {
    match fs::read(root.join(format!("{name}.bin"))) {
        Ok(bytes) => Ok(Some(u32::from_le_bytes(
            bytes
                .try_into()
                .map_err(|_| format!("invalid {name}.bin"))?,
        ))),
        Err(e) if e.kind() == ErrorKind::NotFound => Ok(None),
        Err(e) => Err(e.into()),
    }
}

#[derive(Clone, Copy)]
pub(crate) enum Ownership {
    /// A warp owns each sparse Hessian group. The two producers can have different occupancy.
    InitialGroup,
    DeltaGroup,
    /// A thread owns each row. Keep one wave and whole warps for prefix scans.
    Row,
    /// Contact parameter generation uses one wave of row workers.
    Contact,
    /// Sparse products and unordered constraint updates use six waves.
    Sparse,
}

impl Ownership {
    pub(super) fn width(
        self,
        worlds: u32,
        captured: u32,
        row_budget: u32,
        threads: u32,
        blocks: u64,
    ) -> Option<u32> {
        // Warp sizes the live workers from njmax. A trace can reserve more
        // storage, or cap a stage below njmax with a smaller captured tile.
        let limit = captured.min(row_budget);
        let warps = blocks.checked_mul(u64::from(threads / 32))?;
        match self {
            Self::InitialGroup | Self::DeltaGroup => strided_width(worlds, limit, 1, warps, 6),
            Self::Sparse | Self::Contact if (1..=32).contains(&limit) && worlds > 0 => Some(limit),
            Self::Row | Self::Contact => strided_width(worlds, limit, 32, warps, 1),
            Self::Sparse => strided_width(worlds, limit, 32, warps, 6),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Ownership::{Contact, DeltaGroup, InitialGroup, Row, Sparse};
    use super::per_world;

    #[test]
    fn scale_reference_capacity_only_when_it_is_uniform() {
        assert_eq!(per_world(300, 1, 448), Some(300));
        assert_eq!(per_world(12288, 256, 448), Some(48));
        for (capacity, worlds) in [(0, 1), (449, 1), (300, 0), (12289, 256)] {
            assert_eq!(per_world(capacity, worlds, 448), None);
        }
    }

    #[test]
    fn launch_stride_is_independent_of_storage_pitch() {
        for (worlds, rows, expected) in [
            (256, 300, 288),
            (256, 448, 448),
            (1686, 448, 448),
            (1687, 448, 416),
            (4096, 300, 160),
            (8192, 300, 64),
            (8192, 17, 17),
        ] {
            assert_eq!(Sparse.width(worlds, 448, rows, 256, 492), Some(expected));
        }
        assert_eq!(Contact.width(8192, 448, 300, 256, 492), Some(32));
        assert_eq!(Sparse.width(0, 448, 300, 256, 492), None);
        assert_eq!(Sparse.width(256, 448, 0, 256, 492), None);
    }

    #[test]
    fn one_world_uses_live_rows_for_both_hessians_and_the_transpose() {
        for (owner, threads, grid) in [(InitialGroup, 128, 75), (DeltaGroup, 256, 38)] {
            let slots = owner.width(1, 448, 300, threads, 512).unwrap();
            assert_eq!(slots, 300);
            assert_eq!(slots.div_ceil(threads / 32), grid);
        }
        assert_eq!(Row.width(1, 448, 300, 448, 164), Some(288));
        assert_eq!(Row.width(1, 224, 300, 224, 164), Some(224));
    }

    #[test]
    fn one_wave_of_rows_and_six_waves_of_groups_respect_the_capture() {
        // 512 blocks of 128 threads fill 2,048 warps on this example device.
        for (worlds, slots, rows) in [(4, 448, 448), (512, 24, 128), (8192, 1, 32)] {
            for group in [InitialGroup, DeltaGroup] {
                assert_eq!(group.width(worlds, 448, 448, 128, 512), Some(slots));
            }
            assert_eq!(Row.width(worlds, 448, 448, 128, 512), Some(rows));
        }
        assert_eq!(InitialGroup.width(512, 7, 300, 128, 512), Some(7));
        assert_eq!(Row.width(512, 96, 300, 128, 512), Some(96));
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
