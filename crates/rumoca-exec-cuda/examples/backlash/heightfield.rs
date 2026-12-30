// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Dispatch height-field pairs from the filtered global queue.

use super::bindings::{Arg, Bindings, Launch, Result};
use super::box_mesh::{Meshes, Workers};
use rumoca_exec_cuda::{CudaDriver, CudaGraphStage};
use std::path::Path;

const TERRAIN: usize = 1777;
const MOVING: usize = 75;
const GEOMS: usize = TERRAIN + MOVING;
const MAPS: usize = 8;

fn validate(types: &[i32], data: &[i32], mapping: &[i32]) -> Result<()> {
    let mut assigned = [false; MAPS];
    for (i, &map) in mapping.iter().enumerate() {
        if types[i] == 1 {
            let k = usize::try_from(map)?;
            if k >= MAPS || assigned[k] || data[i] != map {
                return Err("invalid height field mapping".into());
            }
            assigned[k] = true;
        } else if map != -1 {
            return Err("non-heightfield geometry in height field mapping".into());
        }
    }
    if !assigned.into_iter().all(|x| x) {
        return Err("Velocity2 height field missing".into());
    }
    Ok(())
}

pub(crate) struct HeightField(Launch);

impl HeightField {
    pub(crate) fn new(
        driver: &CudaDriver,
        cubin: &Path,
        b: &Bindings,
        meshes: &Meshes,
        workers: &Workers,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        validate(
            &b.read_model_i32(driver, "geom_type", &[GEOMS])?,
            &b.read_model_i32(driver, "geom_dataid", &[1, GEOMS])?,
            &b.read_model_i32(driver, "hfield_mapping", &[TERRAIN])?,
        )?;
        let n = b.worlds;
        let capacity = n * 200;
        let module = driver.load_cubin(cubin)?;
        let words = driver.optional_global_u32(module, "BacklashHeightGraphV1Words")?;
        let frame_symbol = if words.is_some() {
            "BacklashHeightCertifiedFrameBytes"
        } else {
            "BacklashHeightFrameBytes"
        };
        let (blocks, width, frames) = workers.bind(
            driver,
            module,
            "BacklashHeightField",
            frame_symbol,
            capacity,
        )?;
        let args = vec![
            Address(b.model_i32("hfield_mapping", &[TERRAIN])?),
            Address(b.model("hfield_size", &[MAPS, 4])?),
            Address(b.model("hfield_data", &[MAPS * 80 * 80])?),
            Address(meshes.mapping),
            Address(meshes.vertices),
            Address(meshes.support_graph(driver, words)?),
            Address(b.model("ccd_tolerance", &[1])?),
            Address(b.model("geom_bounds", &[GEOMS, 7])?),
            Address(b.model("fixed_xpos", &[TERRAIN, 3])?),
            Address(b.data("geom_xpos", &[n, MOVING, 3])?),
            Address(b.data("geom_xmat", &[n, MOVING, 3, 3])?),
            Address(b.data_i32("ncollision", &[1])?),
            Address(b.data_i32("collision_pair", &[capacity, 2])?),
            Address(b.data_i32("collision_worldid", &[capacity])?),
            Address(b.data_i32("nacon", &[1])?),
            Address(b.data_i32("candidate_index", &[capacity])?),
            Address(b.data("contact", &[capacity, 14])?),
            Address(b.data_i32("status", &[1])?),
            Unsigned(u32::try_from(capacity)?),
            Address(frames),
        ];
        Ok(Self(Launch::new(
            driver,
            module,
            "BacklashHeightField",
            blocks,
            width,
            args,
        )?))
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 1] {
        [self.0.stage(&[])]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn maps_are_a_bijection_on_the_heightfield_subset() {
        let kinds = [1, 6, 1, 1, 1, 1, 1, 1, 1];
        let data = [5, -1, 2, 1, 4, 0, 3, 7, 6];
        validate(&kinds, &data, &data).unwrap();
        for (i, bad) in [(0, 8), (1, 4), (2, 5), (4, -1)] {
            let mut map = data;
            map[i] = bad;
            assert!(validate(&kinds, &map, &map).is_err());
        }
        let mut map = data;
        map.swap(0, 2);
        assert!(validate(&kinds, &data, &map).is_err());
    }
}
