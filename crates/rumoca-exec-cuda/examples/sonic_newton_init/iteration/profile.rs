// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Recover three observed solver launch widths for an ordered SONIC 089 replay.

use super::Ownership;
use crate::{
    BLOCK, Result, WarpRelease,
    hessian::{GROUP_BLOCK, WARP},
    resident_limits::Config,
};
use std::fs;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct LaunchProfile {
    initial: u32,
    delta: u32,
    transpose: u32,
}

impl LaunchProfile {
    pub(crate) fn load(
        config: &Config,
        release: WarpRelease,
        rows: u32,
        contacts: u32,
    ) -> Result<Option<Self>> {
        let Some(path) = &config.mjlab_launch_profile else {
            return Ok(None);
        };
        let sampling = config
            .mjlab_check_sampling
            .as_ref()
            .ok_or("missing MJLab sampling capture")?;
        if release != WarpRelease::Warp41 || fs::read(sampling.join("deterministic.bin"))? != [1] {
            return Err("launch profile requires deterministic MuJoCo Warp 4.1.0 sampling".into());
        }
        let updates = config.mjlab_updates.ok_or("missing MJLab update count")?;
        let profile = Self::parse(
            &fs::read_to_string(path)?,
            config.worlds,
            updates,
            rows,
            contacts,
        )?;
        Ok(Some(profile))
    }

    fn parse(line: &str, worlds: u32, updates: u32, rows: u32, contacts: u32) -> Result<Self> {
        // mjlab_launch_audit.sql emits the observed grid sizes, including partial CTAs.
        let mut fields = line.split_ascii_whitespace();
        if fields.next() != Some("sonic089-mjw410-v1") {
            return Err("unknown MJLab launch profile".into());
        }
        let mut word = || {
            fields
                .next()
                .ok_or("incomplete MJLab launch profile")?
                .parse::<u32>()
                .map_err(|_| "invalid MJLab launch profile field")
        };
        let batch = [word()?, word()?, word()?, word()?];
        let grids = [
            (worlds * rows).div_ceil(BLOCK),
            (worlds * contacts).div_ceil(BLOCK),
        ];
        if worlds == 0 || batch != [worlds, updates, grids[0], grids[1]] {
            return Err("MJLab launch profile does not match live batch and capacity grids".into());
        }
        let initial = group_slots(word()?, GROUP_BLOCK, worlds, rows)?;
        let delta = group_slots(word()?, BLOCK, worlds, rows)?;
        let transpose = word()?;
        if fields.next().is_some()
            || !(WARP..=rows).contains(&transpose)
            || !transpose.is_multiple_of(WARP)
        {
            return Err("expected a single MJLab profile with a whole-warp transpose".into());
        }
        Ok(Self {
            initial,
            delta,
            transpose,
        })
    }

    pub(super) fn width(self, ownership: Ownership) -> Option<u32> {
        match ownership {
            Ownership::InitialGroup => Some(self.initial),
            Ownership::DeltaGroup => Some(self.delta),
            Ownership::Row => Some(self.transpose),
            Ownership::Contact | Ownership::Sparse => None,
        }
    }
}

fn group_slots(grid: u32, block: u32, worlds: u32, rows: u32) -> Result<u32> {
    // One warp owns a group. At small batch sizes the reference can saturate
    // njmax and pad the final block. Reject any other ambiguous inverse.
    let groups = block / WARP;
    let capacity = grid
        .checked_mul(groups)
        .ok_or("overflow in MJLab Hessian grid")?;
    let slots = (capacity / worlds).min(rows);
    if slots == 0 || (slots * worlds).div_ceil(groups) != grid {
        return Err("MJLab Hessian grid cannot cover a uniform group domain".into());
    }
    if slots < rows && ((slots - 1) * worlds).div_ceil(groups) == grid {
        return Err("MJLab Hessian grid cannot identify its slot count".into());
    }
    Ok(slots)
}

#[cfg(test)]
mod tests {
    use super::{LaunchProfile, Ownership};

    const PROFILE: &str = "sonic089-mjw410-v1 256 2 300 48 4416 2944 224";

    #[test]
    fn only_hessians_and_transpose_follow_the_reference() {
        let profile = LaunchProfile::parse(PROFILE, 256, 2, 300, 48).unwrap();
        assert_eq!(profile.width(Ownership::InitialGroup), Some(69));
        assert_eq!(profile.width(Ownership::DeltaGroup), Some(92));
        assert_eq!(profile.width(Ownership::Row), Some(224));
        assert_eq!(profile.width(Ownership::Contact), None);
        assert_eq!(profile.width(Ownership::Sparse), None);
    }

    #[test]
    fn one_world_saturates_the_row_budget_with_a_padded_delta_grid() {
        let line = "sonic089-mjw410-v1 1 1 2 1 75 38 224\n";
        let profile = LaunchProfile::parse(line, 1, 1, 300, 48).unwrap();
        assert_eq!([profile.initial, profile.delta], [300, 300]);
        let ambiguous = line.replace("75 38", "75 37");
        assert!(LaunchProfile::parse(&ambiguous, 1, 1, 300, 48).is_err());
    }

    #[test]
    fn reject_invalid_or_cross_batch_profiles() {
        for (from, to) in [
            ("410", "420"),
            ("256", "128"),
            (" 2 ", " 3 "),
            ("300", "448"),
            ("48", "96"),
            ("4416", "4417"),
            ("4416", "0"),
            ("2944", "4294967295"),
            ("224", "225"),
            ("224", "320"),
            ("224", ""),
            ("224", "224 1"),
        ] {
            let line = PROFILE.replace(from, to);
            assert!(
                LaunchProfile::parse(&line, 256, 2, 300, 48).is_err(),
                "{line}"
            );
        }
    }
}
