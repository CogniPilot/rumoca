// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare stable MJB pair numbers independent of GPU lane ordering.
//! Preserve multiplicity because both ends of a capsule may be supported.
use super::{Capture, checked_file};
use anyhow::{Result, ensure};
use std::{fs, path::Path};

const TICKS: usize = 4;
const TRACE: usize = 110;
const NCON: usize = 107;
const PAIRS: usize = 502;
const CAP: usize = 64;

struct Manifolds {
    ids: Vec<i32>,
    counts: Vec<usize>,
}

impl Manifolds {
    fn read(dir: &Path, case: &str, trace: &Capture, warp: bool) -> Result<Self> {
        let file = if warp { "pair_ids.bin" } else { "pairs.bin" };
        let path = format!("{case}/{file}");
        checked_file(dir, &trace.hashes, &path)?;
        let data = fs::read(dir.join(path))?;
        let ticks = fs::read(dir.join(case).join("ticks.bin"))?;
        let (words, rest) = data.as_chunks::<4>();
        let stride = if warp { 1 } else { 2 }; // Nabla also records the manifold slot.
        let (steps, leftover) = ticks.as_chunks::<{ TRACE * 4 }>();
        ensure!(
            rest.is_empty() && leftover.is_empty() && words.len() == steps.len() * CAP * stride,
            "invalid G1 pair trace size"
        );
        let counts = steps
            .iter()
            .map(|record| {
                let n = f32::from_le_bytes(record[NCON * 4..][..4].try_into().unwrap());
                ensure!(
                    n.fract() == 0. && (0.0..=CAP as f32).contains(&n),
                    "invalid G1 contact count"
                );
                Ok(n as usize)
            })
            .collect::<Result<_>>()?;
        let ids = words
            .iter()
            .step_by(stride)
            .copied()
            .map(i32::from_le_bytes)
            .collect();
        Ok(Self { ids, counts })
    }

    fn at(&self, i: usize) -> Result<&[i32]> {
        let (active, pad) = self.ids[i * CAP..][..CAP].split_at(self.counts[i]);
        ensure!(
            pad.iter().all(|&x| x == -1) && active.iter().all(|&x| (0..PAIRS as i32).contains(&x)),
            "G1 contact list disagrees with the trace at world {}, tick {}",
            i / TICKS,
            i % TICKS + 1
        );
        Ok(active)
    }
}

fn compare_case(case: &str, a: &Manifolds, b: &Manifolds) -> Result<bool> {
    ensure!(
        a.counts.len() == b.counts.len(),
        "inconsistent G1 trace lengths"
    );
    let mut mismatches = [0usize; TICKS];
    let mut equal_counts = [0usize; TICKS];
    for i in 0..a.counts.len() {
        let mut left = a.at(i)?.to_vec();
        let mut right = b.at(i)?.to_vec();
        left.sort_unstable();
        right.sort_unstable();
        if left == right {
            continue;
        }
        let tick = i % TICKS;
        if mismatches[tick] == 0 {
            println!(
                "{case} tick {} world {} MJB pairs, Nabla {left:?}, Warp {right:?}",
                tick + 1,
                i / TICKS
            );
        }
        mismatches[tick] += 1;
        equal_counts[tick] += usize::from(left.len() == right.len());
    }
    println!(
        "{case} G1 worlds with different contact pairs by tick {mismatches:?}, including {equal_counts:?} with equal counts"
    );
    Ok(mismatches == [0; TICKS])
}

pub(super) fn compare(a: (&Path, &Capture), b: (&Path, &Capture)) -> Result<bool> {
    let Some(schema) = b.1.meta.get("warp.contact_ids") else {
        println!("G1 Warp capture lacks per-world contact identity. Use only for diagnostics.");
        return Ok(false);
    };
    ensure!(schema == "mjb-pair-v1", "unknown G1 pair schema");
    if let Some(schema) = b.1.meta.get("warp.boundaries") {
        ensure!(
            schema == "geometry-f64-v1",
            "unknown G1 contact margin schema"
        );
        checked_file(b.0, &b.1.hashes, "contact_boundaries.tsv")?;
    }
    let mut same = true;
    for case in a.1.cases {
        let left = Manifolds::read(a.0, case, a.1, false)?;
        let right = Manifolds::read(b.0, case, b.1, true)?;
        same &= compare_case(case, &left, &right)?;
    }
    Ok(same)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn one(values: &[i32]) -> Manifolds {
        let mut ids = vec![-1; CAP];
        ids[..values.len()].copy_from_slice(values);
        Manifolds {
            ids,
            counts: vec![values.len()],
        }
    }

    #[test]
    fn contact_order_is_free_but_multiplicity_matters() {
        let left = one(&[10, 20, 10]);
        assert!(compare_case("s0", &left, &one(&[20, 10, 10])).unwrap());
        assert!(!compare_case("s0", &left, &one(&[10, 20, 20])).unwrap());
        assert!(!compare_case("s0", &left, &one(&[10, 20])).unwrap());
    }

    #[test]
    fn check_indices_and_unused_entries() {
        assert!(one(&[-1]).at(0).is_err());
        assert!(one(&[502]).at(0).is_err());
        let mut extra = one(&[1]);
        extra.ids[1] = 0;
        assert!(extra.at(0).is_err());
    }
}
