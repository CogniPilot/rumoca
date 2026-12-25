// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Packed inertia inputs for the isolated layout probe. All files are little-endian.

use super::Result;
use std::{fs, io::Read, path::Path};

pub(super) struct Fixture {
    pub(super) worlds: usize,
    pub(super) dofs: usize,
    pub(super) mass: Vec<f32>,
    pub(super) vector: Vec<f32>,
    pub(super) starts: Vec<u32>,
    pub(super) entries: Vec<u64>,
    pub(super) expected: Vec<f32>,
}

impl Fixture {
    pub(super) fn load(path: &Path, worlds: usize) -> Result<Self> {
        if worlds == 0 {
            return Err("expected a positive world count".into());
        }
        match (
            path.join("Ma_initial_vector.bin").try_exists()?,
            path.join("reset.bin").try_exists()?,
        ) {
            (true, false) => Self::agibot(path, worlds),
            (false, true) => Self::microduck(path, worlds),
            _ => Err("expected one AgiBot solver snapshot or MicroDuck walking capture".into()),
        }
    }

    fn agibot(path: &Path, worlds: usize) -> Result<Self> {
        const TICKS: usize = 24;
        const DOFS: usize = 61;
        const PACKED: usize = 654;
        const TERMS: usize = 2 * PACKED - DOFS;
        if worlds > u32::MAX as usize / PACKED {
            return Err("AgiBot batch exceeds 32-bit packed indexing".into());
        }
        let offsets = read(
            path,
            "mass_product_rowadr",
            DOFS + 1,
            DOFS + 1,
            u64::from_le_bytes,
        )?;
        let mut data = Self {
            worlds: TICKS,
            dofs: DOFS,
            mass: reals(path, "M", PACKED, TICKS, TICKS)?,
            vector: reals(path, "Ma_initial_vector", DOFS, TICKS, TICKS)?,
            starts: offsets
                .into_iter()
                .map(u32::try_from)
                .collect::<std::result::Result<_, _>>()?,
            entries: read(
                path,
                "mass_product_gather",
                TERMS,
                TERMS,
                u64::from_le_bytes,
            )?,
            expected: vec![],
        };
        data.evaluate(PACKED)?;
        let active = read(path, "nefc", TICKS, TICKS, u64::from_le_bytes)?;
        let recorded = reals(path, "Ma_initial", DOFS, TICKS, TICKS)?;
        for (tick, &rows) in active.iter().enumerate() {
            if rows > 448 {
                return Err(format!("invalid AgiBot constraint count at tick {tick}").into());
            }
            // Warp skips the initial product for an unconstrained world.
            let mut range = tick * DOFS..(tick + 1) * DOFS;
            if rows > 0 && range.any(|i| data.expected[i].to_bits() != recorded[i].to_bits()) {
                return Err(format!("AgiBot Ma_initial differs at tick {tick}").into());
            }
        }
        // This capture holds one world's consecutive ticks. Cycle complete
        // matrix/vector pairs, including the partial final cycle.
        data.mass = cycle(&data.mass, worlds * PACKED);
        data.vector = cycle(&data.vector, worlds * DOFS);
        data.expected = cycle(&data.expected, worlds * DOFS);
        data.worlds = worlds;
        Ok(data)
    }

    fn microduck(path: &Path, worlds: usize) -> Result<Self> {
        const DOFS: usize = 21;
        const PACKED: usize = 156;
        let samples = usize::try_from(fs::metadata(path.join("reset.bin"))?.len() / 4)?;
        if samples > u32::MAX as usize / PACKED {
            return Err("MicroDuck capture exceeds 32-bit packed indexing".into());
        }
        let flags = read(path, "reset", samples, samples, u32::from_le_bytes)?;
        let (width, resets) = reset_shape(&flags)?;
        if worlds > width {
            return Err(format!("requested {worlds} worlds, MicroDuck recorded {width}").into());
        }
        // Every live first-tick lane has constraints, so the native seed
        // selects the grounded warm start (before this tick's solve).
        let rows = read(path, "nefc", samples, worlds, u32::from_le_bytes)?;
        if rows.iter().any(|count| !(15..=64).contains(count)) {
            return Err("expected constrained MicroDuck initial states".into());
        }
        let parents = read(path, "body_parentid", 18, 18, u32::from_le_bytes)?;
        let (starts, entries) = microduck_layout(&parents)?;
        let mut data = Self {
            worlds,
            dofs: DOFS,
            mass: reals(path, "M", PACKED, samples, worlds)?,
            vector: reals(path, "qacc_warmstart", DOFS, resets, worlds)?,
            starts,
            entries,
            expected: vec![],
        };
        data.evaluate(PACKED)?;
        Ok(data)
    }

    fn evaluate(&mut self, packed: usize) -> Result<()> {
        if self.mass.len() != self.worlds * packed || self.vector.len() != self.worlds * self.dofs {
            return Err("inconsistent mass and vector dimensions".into());
        }
        validate_layout(self.dofs, packed, &self.starts, &self.entries)?;
        self.expected.clear();
        let matrices = self.mass.chunks_exact(packed);
        let vectors = self.vector.chunks_exact(self.dofs);
        for (matrix, vector) in matrices.zip(vectors) {
            for range in self.starts.windows(2) {
                let entries = &self.entries[range[0] as usize..range[1] as usize];
                self.expected.push(product_row(matrix, vector, entries)?);
            }
        }
        Ok(())
    }
}

fn product_row(matrix: &[f32], vector: &[f32], entries: &[u64]) -> Result<f32> {
    let mut value = 0.0;
    for &word in entries {
        let slot = (word >> 32) as usize;
        let column = word as u32 as usize;
        value = matrix[slot].mul_add(vector[column], value);
    }
    if !value.is_finite() {
        return Err("nonfinite mass product".into());
    }
    Ok(value)
}

fn cycle(data: &[f32], len: usize) -> Vec<f32> {
    data.iter().copied().cycle().take(len).collect()
}

fn read<T, const N: usize>(
    path: &Path,
    name: &str,
    total: usize,
    prefix: usize,
    decode: fn([u8; N]) -> T,
) -> Result<Vec<T>> {
    let mut file = fs::File::open(path.join(format!("{name}.bin")))?;
    let bytes = file.metadata()?.len();
    if prefix > total || Some(bytes) != (total as u64).checked_mul(N as u64) {
        return Err(
            format!("{name}: expected {total} words of {N} bytes, got {bytes} bytes").into(),
        );
    }
    let mut buf = vec![0; prefix.checked_mul(N).ok_or("input size overflow")?];
    file.read_exact(&mut buf)?;
    Ok(buf.as_chunks::<N>().0.iter().copied().map(decode).collect())
}

fn reals(path: &Path, name: &str, width: usize, total: usize, count: usize) -> Result<Vec<f32>> {
    let values = read(path, name, total * width, count * width, f32::from_le_bytes)?;
    if values.iter().any(|v| !v.is_finite()) {
        return Err(format!("nonfinite {name} input").into());
    }
    Ok(values)
}

fn reset_shape(flags: &[u32]) -> Result<(usize, usize)> {
    let width = flags.iter().take_while(|&&x| x == 1).count();
    if width == 0 || !flags.len().is_multiple_of(4 * width) {
        return Err("invalid MicroDuck reset dimensions".into());
    }
    let mut resets = 0;
    for (sample, &flag) in flags.iter().enumerate() {
        match flag {
            0 => (),
            1 if (sample / width).is_multiple_of(4) => resets += 1,
            _ => return Err("invalid MicroDuck reset at a physics substep".into()),
        }
    }
    Ok((width, resets))
}

fn microduck_layout(parents: &[u32]) -> Result<(Vec<u32>, Vec<u64>)> {
    if parents != [0, 0, 0, 2, 3, 4, 5, 6, 2, 8, 9, 10, 11, 2, 13, 14, 15, 16] {
        return Err("unexpected MicroDuck body topology".into());
    }
    // The floating base ends at DOF 5 on body 2. Each subsequent body adds
    // one coordinate. Mirror each packed lower element into its column.
    let mut rows = vec![Vec::new(); 21];
    let mut slot = 0_u64;
    for axis in 0..rows.len() {
        let mut path = vec![axis];
        let mut current = axis;
        while current > 0 {
            current = if current < 6 {
                current - 1
            } else {
                parents[current - 3] as usize + 3
            };
            path.push(current);
        }
        for col in path.into_iter().rev() {
            rows[axis].push((slot << 32) | col as u64);
            if col != axis {
                rows[col].push((slot << 32) | axis as u64);
            }
            slot += 1;
        }
    }
    let mut starts = vec![0];
    let mut entries = Vec::new();
    for row in rows {
        entries.extend(row);
        starts.push(u32::try_from(entries.len())?);
    }
    Ok((starts, entries))
}

fn validate_layout(dofs: usize, packed: usize, starts: &[u32], entries: &[u64]) -> Result<()> {
    if starts.len() != dofs + 1
        || starts[0] != 0
        || starts[dofs] as usize != entries.len()
        || entries.len() + dofs != 2 * packed
    {
        return Err("invalid mass gather dimensions".into());
    }
    let mut slots = vec![None; dofs * dofs];
    let mut next = 0;
    for (row, range) in starts.windows(2).enumerate() {
        let terms = entries
            .get(range[0] as usize..range[1] as usize)
            .ok_or("invalid mass row offsets")?;
        if (terms.len() == dofs) != (row < 6) {
            return Err("only the first six mass rows must be dense".into());
        }
        let mut previous = None;
        for &word in terms {
            let slot = (word >> 32) as usize;
            let col = word as u32 as usize;
            if slot >= packed || col >= dofs || previous.is_some_and(|p| col <= p) {
                return Err(format!("invalid mass gather in row {row}").into());
            }
            if (col <= row && slot != next) || (col < row && slots[col * dofs + row] != Some(slot))
            {
                return Err(format!("invalid packed symmetry at ({row}, {col})").into());
            }
            next += usize::from(col <= row);
            slots[row * dofs + col] = Some(slot);
            previous = Some(col);
        }
        if slots[row * dofs + row].is_none() {
            return Err(format!("missing diagonal in mass row {row}").into());
        }
    }
    if next != packed {
        return Err("incomplete packed lower triangle".into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const BODY_PARENTS: &[u32] = &[0, 0, 0, 2, 3, 4, 5, 6, 2, 8, 9, 10, 11, 2, 13, 14, 15, 16];

    #[test]
    fn microduck_matches_the_modelica_packed_layout() -> Result<()> {
        let (starts, entries) = microduck_layout(BODY_PARENTS)?;
        validate_layout(21, 156, &starts, &entries)?;
        assert_eq!(
            starts,
            [
                0, 21, 42, 63, 84, 105, 126, 137, 148, 159, 170, 181, 192, 203, 214, 225, 236, 247,
                258, 269, 280, 291
            ]
        );
        // The second branch starts at coordinate 11 and skips the first branch.
        let second: Vec<_> = entries[181..192].iter().map(|&x| x as u32).collect();
        assert_eq!(second, [0, 1, 2, 3, 4, 5, 11, 12, 13, 14, 15]);
        assert_eq!(entries[290], (155 << 32) | 20);
        Ok(())
    }

    #[test]
    fn reference_keeps_the_fused_rounding_of_each_gather_step() -> Result<()> {
        let (starts, entries) = microduck_layout(BODY_PARENTS)?;
        let mut fixture = Fixture {
            worlds: 1,
            dofs: 21,
            mass: vec![0.; 156],
            vector: vec![0.; 21],
            starts,
            entries,
            expected: vec![],
        };
        let e = f32::EPSILON;
        fixture.mass[..2].copy_from_slice(&[-1., 1. + e]);
        fixture.vector[..2].copy_from_slice(&[1., 1. - e]);
        fixture.evaluate(156)?;
        assert_eq!(fixture.expected[0], -e * e);
        Ok(())
    }

    #[test]
    fn rejects_bad_offsets_reordered_columns_and_inconsistent_reflections() -> Result<()> {
        let (mut starts, mut entries) = microduck_layout(BODY_PARENTS)?;
        entries.swap(2, 3);
        assert!(validate_layout(21, 156, &starts, &entries).is_err());
        entries.swap(2, 3);
        entries[1] += 1 << 32;
        assert!(validate_layout(21, 156, &starts, &entries).is_err());
        entries[1] -= 1 << 32;
        starts[1] = u32::MAX;
        assert!(validate_layout(21, 156, &starts, &entries).is_err());
        Ok(())
    }

    #[test]
    fn walking_width_is_the_initial_reset_count() -> Result<()> {
        let mut flags = [0; 16];
        flags[..2].fill(1);
        flags[8] = 1;
        assert_eq!(reset_shape(&flags)?, (2, 3));
        flags[4] = 1;
        assert!(reset_shape(&flags).is_err());
        assert!(reset_shape(&[]).is_err());
        Ok(())
    }
}
