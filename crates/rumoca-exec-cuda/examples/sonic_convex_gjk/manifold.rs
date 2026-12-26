// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Locate published reference contacts by pair and collision ID.

use crate::{Candidates, FAMILIES, GEOMETRIES, PAIRS, Path, Result, SAMPLES, bytes, ints};
const CONTACTS: usize = 448;
const WIDTH: usize = 26;

struct Contacts {
    pairs: Vec<i32>,
    indices: Vec<i32>,
    distance: Vec<u8>,
    position: Vec<u8>,
    frame: Vec<u8>,
}

impl Contacts {
    fn read(root: &Path) -> Result<Self> {
        let total = SAMPLES * CONTACTS;
        Ok(Self {
            pairs: ints(root, "contact_geom", total * 2)?,
            indices: ints(root, "contact_geomcollisionid", total)?,
            distance: bytes(root, "contact_dist", total)?,
            position: bytes(root, "contact_pos", total * 3)?,
            frame: bytes(root, "contact_frame", total * 9)?,
        })
    }

    fn write(&self, row: &mut [u8], id: usize, mask: &mut u8) -> Result<()> {
        let index = usize::try_from(self.indices[id])?;
        if index >= 4 || *mask & (1 << index) != 0 {
            return Err(format!("invalid collision ID {index}").into());
        }
        let axes = &self.frame[id * 36..][..36];
        let start = 4 + 16 * index;
        if *mask != 0 && axes != &row[68..104] {
            return Err("the contact frame must be shared by all points in the manifold".into());
        }
        *mask |= 1 << index;
        row[..4].copy_from_slice(&((*mask).count_ones() as f32).to_le_bytes());
        row[start..start + 4].copy_from_slice(&self.distance[id * 4..][..4]);
        row[start + 4..start + 16].copy_from_slice(&self.position[id * 12..][..12]);
        row[68..104].copy_from_slice(axes);
        Ok(())
    }
}

pub(crate) fn published(candidates: &Candidates, root: &Path) -> Result<Vec<u8>> {
    let counts = ints(root, "contact_count", SAMPLES)?;
    let source = Contacts::read(root)?;
    let mut result = vec![0; SAMPLES * PAIRS * WIDTH * 4];
    let mut masks = vec![0; SAMPLES * PAIRS];
    let mut contacts = 0;
    for (world, &count) in counts.iter().enumerate() {
        if count as usize > CONTACTS {
            return Err("invalid contact count".into());
        }
        let start = world * CONTACTS;
        for id in start..start + count as usize {
            let pair = &source.pairs[id * 2..][..2];
            if pair.iter().any(|&index| index as usize >= GEOMETRIES) {
                return Err("invalid contact pair".into());
            }
            if !FAMILIES.contains(&(
                candidates.kinds[pair[0] as usize],
                candidates.kinds[pair[1] as usize],
            )) {
                continue;
            }
            let index = candidates
                .pairs
                .as_chunks::<2>()
                .0
                .iter()
                .zip(&candidates.worlds)
                .position(|(p, &sample)| sample == world as i32 && p == pair)
                .ok_or("self-contact missing from broadphase queue")?;
            let slot = candidates.slots[index];
            let record = &mut result[slot * WIDTH * 4..][..WIDTH * 4];
            source.write(record, id, &mut masks[slot])?;
            contacts += 1;
        }
    }
    println!("Checking {contacts} published convex contacts by collision ID");
    Ok(result)
}
