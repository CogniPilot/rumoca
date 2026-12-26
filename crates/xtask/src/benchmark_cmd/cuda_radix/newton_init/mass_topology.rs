// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build the AgiBot packed mass addresses from the ordered DOF forest.
//! The archive's layout tables serve as byte-for-byte witnesses.

use super::Format::{I32, U64, WideI32};
use super::{DOFS, Format, NewtonInitArgs, read_field};
use anyhow::{Result, ensure};
use std::{fs, path::Path};
use zip::ZipArchive;

const PACKED: usize = 654;
const GATHER: usize = 2 * PACKED - DOFS;

struct MassTopology {
    rowadr: Vec<i32>,
    rownnz: Vec<i32>,
    tiles: Vec<i32>,
    starts: Vec<i64>,
    gather: Vec<u64>,
}

impl MassTopology {
    fn from_parents(parents: &[i32]) -> Result<Self> {
        let n = parents.len();
        ensure!((1..=DOFS).contains(&n), "invalid mass dimension {n}");
        let mut tiles = vec![-1; n * n];
        let mut rowadr = Vec::with_capacity(n);
        let mut rownnz = Vec::with_capacity(n);
        let mut packed = 0;
        for (row, &parent) in parents.iter().enumerate() {
            ensure!(
                (-1..i32::try_from(row)?).contains(&parent),
                "invalid parent {parent} for DOF {row}"
            );
            let mut path = vec![row];
            let mut next = parent;
            while next != -1 {
                let ancestor = usize::try_from(next)?;
                path.push(ancestor);
                next = parents[ancestor];
            }
            rowadr.push(packed);
            rownnz.push(i32::try_from(path.len())?);
            // Each lower row stores root through diagonal. Its reflection
            // addresses the same value in the packed symmetric matrix.
            for col in path.into_iter().rev() {
                tiles[row * n + col] = packed;
                tiles[col * n + row] = packed;
                packed += 1;
            }
        }

        let (starts, gather) = ordered_gather(&mut tiles, n, packed)?;
        Ok(Self {
            rowadr,
            rownnz,
            tiles,
            starts,
            gather,
        })
    }
}

fn ordered_gather(tiles: &mut [i32], n: usize, packed: i32) -> Result<(Vec<i64>, Vec<u64>)> {
    let mut starts = vec![0];
    let mut gather = Vec::new();
    // Ascending columns preserve the floating-point accumulation order.
    for row in tiles.chunks_exact_mut(n) {
        for (col, slot) in row.iter_mut().enumerate() {
            if *slot == -1 {
                *slot = packed; // Extra zero element for structural zeros.
            } else {
                gather.push((u64::try_from(*slot)? << 32) | u64::try_from(col)?);
            }
        }
        starts.push(i64::try_from(gather.len())?);
    }
    Ok((starts, gather))
}

fn read_topology(zip: &mut ZipArchive<fs::File>, live: bool) -> Result<Option<MassTopology>> {
    // Legacy isolated solver snapshots can predate the dynamics inputs.
    if !live && zip.index_for_name("dof_parentid.npy").is_none() {
        return Ok(None);
    }
    let bytes = read_field(zip, "dof_parentid", Format::I32, &[DOFS])?;
    let parents: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(i32::from_le_bytes)
        .collect();
    let topology = MassTopology::from_parents(&parents)?;
    ensure!(
        topology.gather.len() == GATHER,
        "DOF tree does not match the {PACKED}-element AgiBot mass layout"
    );
    Ok(Some(topology))
}

fn encode<T: Copy, const WIDTH: usize>(words: &[T], to_bytes: fn(T) -> [u8; WIDTH]) -> Vec<u8> {
    words.iter().copied().flat_map(to_bytes).collect()
}

fn checked_payload(name: &str, witness: Vec<u8>, derived: Option<Vec<u8>>) -> Result<Vec<u8>> {
    let Some(bytes) = derived else {
        return Ok(witness);
    };
    ensure!(bytes == witness, "{name} disagrees with the DOF tree");
    Ok(bytes)
}

pub(super) fn stage(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    args: &NewtonInitArgs,
) -> Result<()> {
    let topology = read_topology(zip, args.live.live_dynamics || args.standalone_rollout)?;
    let mut emit = |name: &str,
                    format,
                    shape: &[usize],
                    payload: fn(&MassTopology) -> Vec<u8>|
     -> Result<()> {
        let witness = read_field(zip, name, format, shape)?;
        let bytes = checked_payload(name, witness, topology.as_ref().map(payload))?;
        fs::write(target.join(format!("{name}.bin")), bytes)?;
        Ok(())
    };
    emit("mass_product_rowadr", WideI32, &[DOFS + 1], |t| {
        encode(&t.starts, i64::to_le_bytes)
    })?;
    emit("mass_product_gather", U64, &[GATHER], |t| {
        encode(&t.gather, u64::to_le_bytes)
    })?;
    if args.resident_hessian {
        emit("mass_tile_indices", I32, &[DOFS, DOFS], |t| {
            encode(&t.tiles, i32::to_le_bytes)
        })?;
    }
    for (prefix, enabled) in [
        (
            "mass",
            args.standalone_rollout
                || args.pinned.reference_line_search.is_some()
                || args.euler_build.is_some(),
        ),
        ("M", args.live.live_dynamics),
    ] {
        if enabled {
            emit(&format!("{prefix}_rowadr"), I32, &[DOFS], |t| {
                encode(&t.rowadr, i32::to_le_bytes)
            })?;
            emit(&format!("{prefix}_rownnz"), I32, &[DOFS], |t| {
                encode(&t.rownnz, i32::to_le_bytes)
            })?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn branched_mass_has_symmetric_slots_and_ordered_products() -> Result<()> {
        let t = MassTopology::from_parents(&[-1, 0, 0, 1])?;
        assert_eq!(t.rowadr, [0, 1, 3, 5]);
        assert_eq!(t.rownnz, [1, 2, 2, 3]);
        assert_eq!(t.tiles, [0, 1, 3, 5, 1, 2, 8, 6, 3, 8, 4, 8, 5, 6, 8, 7]);
        assert_eq!(t.starts, [0, 4, 7, 9, 12]);
        let entries: Vec<_> = t
            .gather
            .iter()
            .map(|&v| (v >> 32, v & 0xffff_ffff))
            .collect();
        assert_eq!(
            entries,
            [
                (0, 0),
                (1, 1),
                (3, 2),
                (5, 3),
                (1, 0),
                (2, 1),
                (6, 3),
                (3, 0),
                (4, 2),
                (5, 0),
                (6, 1),
                (7, 3),
            ]
        );
        Ok(())
    }

    #[test]
    fn malformed_forests_are_rejected_before_traversal() {
        for parents in [&[-2][..], &[0], &[-1, 1], &[-1, 2, 1]] {
            assert!(MassTopology::from_parents(parents).is_err());
        }
    }

    #[test]
    fn only_legacy_snapshots_can_omit_the_parent_table() -> Result<()> {
        let file = zip::ZipWriter::new(tempfile::tempfile()?).finish()?;
        let mut zip = ZipArchive::new(file)?;
        assert!(read_topology(&mut zip, false)?.is_none());
        assert!(read_topology(&mut zip, true).is_err());
        Ok(())
    }

    #[test]
    fn even_in_range_gather_permutations_fail_the_archive_check() -> Result<()> {
        let mut gather = MassTopology::from_parents(&[-1, 0])?.gather;
        let bytes = encode(&gather, u64::to_le_bytes);
        let name = "mass_product_gather";
        assert_eq!(
            checked_payload(name, bytes.clone(), Some(bytes.clone()))?,
            bytes
        );
        gather.swap(0, 1);
        assert!(checked_payload(name, encode(&gather, u64::to_le_bytes), Some(bytes)).is_err());
        Ok(())
    }
}
