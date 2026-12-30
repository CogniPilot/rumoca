// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the immutable convex hulls reachable from the filtered Velocity2 pairs.
//! A mesh shared by several moving bodies has one copy. Height-field and
//! box/mesh stages use the same graph and original support point ordering.

use super::bindings::{Arg, Bindings, Launch, Result};
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CudaDriver, CudaFrameUse, CudaGraphStage};
use std::cell::OnceCell;
use std::collections::BTreeSet;
use std::path::Path;

use crate::packed::{Hulls, Layout, Source};

mod support;

const TERRAIN: usize = 1777;
const MOVING: usize = 75;
const GEOMS: usize = TERRAIN + MOVING;
const PAIRS: usize = 3558;
const ROUGH: Layout = Layout {
    graph: [35192, 1],
    vertices: 5029,
    faces: 7553,
    incident: 21,
    corners: 112,
};

fn floats(driver: &CudaDriver, b: &Bindings, name: &str, shape: &[usize]) -> Result<Vec<f32>> {
    let addr = b.model(name, shape)?;
    let mut out = vec![0.0_f32; shape.iter().product()];
    driver.copy_d2h(&mut out, addr)?;
    if !out.iter().all(|v| v.is_finite()) {
        return Err(format!("nonfinite mesh field {name}").into());
    }
    Ok(out)
}

impl Source {
    fn from_device(driver: &CudaDriver, b: &Bindings) -> Result<Self> {
        let ints = |name, n| b.read_model_i32(driver, name, &[n]);
        Ok(Self {
            graph: ints("mesh_graph", 170597)?,
            graph_start: ints("mesh_graphadr", 38)?,
            vertices: floats(driver, b, "mesh_vert", &[215291, 3])?,
            vertex_start: ints("mesh_vertadr", 38)?,
            face_start: ints("mesh_polyadr", 38)?,
            normals: floats(driver, b, "mesh_polynormal", &[16483, 3])?,
            incident: ints("mesh_polymap", 55642)?,
            incident_start: ints("mesh_polymapadr", 215291)?,
            incident_count: ints("mesh_polymapnum", 215291)?,
            polygon: ints("mesh_polyvert", 55642)?,
            polygon_start: ints("mesh_polyvertadr", 16483)?,
            polygon_count: ints("mesh_polyvertnum", 16483)?,
        })
    }
}

fn reachable(types: &[i32], data: &[i32], pairs: &[i32]) -> Result<(Vec<i32>, Vec<usize>)> {
    let mut used = BTreeSet::new();
    let mut mapping = vec![-1; MOVING];
    for &geom in pairs {
        let g = usize::try_from(geom)?;
        if g >= GEOMS
            || (g < TERRAIN && !matches!(types[g], 1 | 6))
            || (g >= TERRAIN && types[g] != 7)
        {
            return Err("invalid collision geometry".into());
        }
        if g >= TERRAIN {
            used.insert(usize::try_from(data[g])?);
        }
    }
    let ids: Vec<_> = used.into_iter().collect();
    if ids.len() != 4 {
        return Err("expected four reachable Velocity2 hulls".into());
    }
    for &geom in pairs {
        let g = geom as usize;
        if g >= TERRAIN {
            let k = ids
                .binary_search(&(data[g] as usize))
                .map_err(|_| "missing mesh")?;
            mapping[g - TERRAIN] = i32::try_from(k)?;
        }
    }
    Ok((mapping, ids))
}

/// Pack the already validated length-prefixed feature rows in the same
/// one-based CSR format as the support graph. A hull's offsets are local
/// to its own slice. A [width,blocks] matrix with width < blocks identifies
/// CSR input to featureWord. Pad the suffix up to a whole block.
fn features(dense: &[i64], rows: usize, width: usize, blocks: usize) -> Result<Vec<i64>> {
    let stride = blocks * width;
    if rows == 0
        || width == 0
        || blocks <= width
        || rows >= stride
        || !dense.len().is_multiple_of(rows * width)
    {
        return Err("invalid feature storage shape".into());
    }
    let mut packed = Vec::new();
    for hull in dense.chunks_exact(rows * width) {
        let base = packed.len();
        packed.resize(base + rows + 1, 0);
        packed[base] = i64::try_from(rows + 2)?;
        for (i, row) in hull.chunks_exact(width).enumerate() {
            let count = usize::try_from(row[0])?;
            let ids = row.get(1..=count).ok_or("malformed feature row")?;
            packed.extend_from_slice(ids);
            packed[base + i + 1] = i64::try_from(packed.len() - base + 1)?;
        }
        if packed.len() - base > stride {
            return Err("feature table exceeds generated capacity".into());
        }
        packed.resize(base + stride, 0);
    }
    Ok(packed)
}

fn bytes(driver: &CudaDriver, src: Vec<u8>) -> Result<CUdeviceptr> {
    let dst = driver.alloc_bytes(src.len())?;
    driver.copy_bytes_h2d(dst, &src)?;
    Ok(dst)
}

fn reals(driver: &CudaDriver, src: &[f32]) -> Result<CUdeviceptr> {
    let dst = driver.alloc::<f32>(src.len())?;
    driver.copy_h2d(dst, src)?;
    Ok(dst)
}

pub(crate) struct Meshes {
    pub(crate) mapping: CUdeviceptr,
    pub(crate) vertices: CUdeviceptr,
    graph: CUdeviceptr,
    certified: OnceCell<(u32, CUdeviceptr)>,
    points: Vec<f32>,
    links: Vec<i64>,
    normals: CUdeviceptr,
    incidence: CUdeviceptr,
    polygons: CUdeviceptr,
    extents: CUdeviceptr,
}

impl Meshes {
    pub(super) fn graph_words(
        driver: &CudaDriver,
        module: CUmodule,
        prefix: &str,
    ) -> Result<Option<u32>> {
        support::layout(
            driver.optional_global_u32(module, &format!("{prefix}GraphV1Words"))?,
            driver.optional_global_u32(module, &format!("{prefix}GraphV11Words"))?,
        )
    }

    // Older modules request only the original CSR. Both certified modules
    // can share one table. Validate each descriptor, including on reuse.
    pub(super) fn support_graph(
        &self,
        driver: &CudaDriver,
        words: Option<u32>,
    ) -> Result<CUdeviceptr> {
        let Some(words) = words else {
            return Ok(self.graph);
        };
        if let Some(&(width, address)) = self.certified.get() {
            if words != width {
                return Err("incompatible convex support descriptors".into());
            }
            return Ok(address);
        }
        let graph = support::pack(&self.points, &self.links, words)?;
        let address = bytes(
            driver,
            graph.into_iter().flat_map(i64::to_le_bytes).collect(),
        )?;
        self.certified
            .set((words, address))
            .map_err(|_| "support graph already bound")?;
        Ok(address)
    }

    pub(crate) fn new(driver: &CudaDriver, b: &Bindings) -> Result<Self> {
        let types = b.read_model_i32(driver, "geom_type", &[GEOMS])?;
        let data = b.read_model_i32(driver, "geom_dataid", &[1, GEOMS])?;
        let pairs = b.read_model_i32(driver, "nxn_geom_pair_filtered", &[PAIRS, 2])?;
        let (mapping, ids) = reachable(&types, &data, &pairs)?;
        let source = Source::from_device(driver, b)?;
        let mut hulls = Hulls::default();
        for mesh in ids {
            hulls.append(&source, mesh, ROUGH)?;
        }
        let mut size = floats(driver, b, "geom_size", &[1, GEOMS, 3])?;
        for (i, &kind) in types[..TERRAIN].iter().enumerate() {
            if kind == 6 && size[3 * i..3 * i + 3].iter().any(|&x| x <= 0.) {
                return Err("box requires positive half extents".into());
            }
        }
        // For boxes only row 1 is used. A padded tail makes each slice
        // addressable across the complete checked vertex argument extent.
        size.resize(3 * (TERRAIN + ROUGH.vertices - 1), 0.);
        let upload =
            |v: Vec<i64>| bytes(driver, v.into_iter().flat_map(i64::to_le_bytes).collect());
        Ok(Self {
            mapping: bytes(
                driver,
                mapping.into_iter().flat_map(i32::to_le_bytes).collect(),
            )?,
            vertices: reals(driver, &hulls.vertices)?,
            graph: bytes(
                driver,
                hulls.graph.iter().flat_map(|v| v.to_le_bytes()).collect(),
            )?,
            certified: OnceCell::new(),
            points: hulls.vertices,
            links: hulls.graph,
            normals: reals(driver, &hulls.normals)?,
            incidence: upload(features(
                &hulls.incidence,
                ROUGH.vertices,
                ROUGH.incident + 1,
                1372,
            )?)?,
            polygons: upload(features(
                &hulls.polygons,
                ROUGH.faces,
                ROUGH.corners + 1,
                290,
            )?)?,
            extents: reals(driver, &size)?,
        })
    }
}

#[derive(serde::Deserialize, Default)]
#[serde(deny_unknown_fields)]
pub(super) struct Workers {
    threads: Option<u32>,
    limit: Option<u32>,
    budget_bytes: Option<usize>,
}

impl Workers {
    pub(super) fn bind(
        &self,
        driver: &CudaDriver,
        module: CUmodule,
        kernel: &str,
        name: &str,
        capacity: usize,
    ) -> Result<(u32, u32, CUdeviceptr)> {
        // Contacts are appended by a signed 32-bit counter, at most four per candidate.
        if capacity > i32::MAX as usize / 4 || capacity > u32::MAX as usize / 14 {
            return Err("Velocity2 contact offsets exceed 32-bit representation".into());
        }
        let function = driver.get_function(module, kernel)?;
        let resources = driver.kernel_resources(function)?;
        let usage = match self.threads {
            Some(threads @ 1..=32) => CudaFrameUse::GridStride { threads },
            Some(_) => return Err("convex worker blocks require 1..=32 lanes".into()),
            None => CudaFrameUse::Independent {
                resident_blocks: driver.resident_blocks(function, 32)?.try_into()?,
            },
        };
        let items = u32::try_from(capacity)?.min(self.limit.unwrap_or(u32::MAX));
        let pool = driver.bind_frames(
            module,
            name,
            items,
            self.budget_bytes.unwrap_or(256 << 20),
            usage,
        )?;
        let (blocks, width) = pool.grid().ok_or("missing convex worker grid")?;
        println!("{kernel} launch {blocks} blocks × {width} threads, {resources:?}");
        Ok((blocks, width, pool.address()))
    }
}

pub(crate) struct BoxMesh(Launch);

impl BoxMesh {
    pub(crate) fn new(
        driver: &CudaDriver,
        cubin: &Path,
        b: &Bindings,
        meshes: &Meshes,
        workers: &Workers,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let n = b.worlds;
        let capacity = n * 200;
        let module = driver.load_cubin(cubin)?;
        let words = Meshes::graph_words(driver, module, "BacklashBox")?;
        let frame_symbol = if words.is_some() {
            "BacklashBoxCertifiedFrameBytes"
        } else {
            "BacklashBoxCsrFrameBytes"
        };
        let (blocks, width, frames) =
            workers.bind(driver, module, "BacklashBoxMesh", frame_symbol, capacity)?;
        let args = vec![
            Address(b.model_i32("geom_type", &[GEOMS])?),
            Address(meshes.extents),
            Address(meshes.mapping),
            Address(meshes.vertices),
            Address(meshes.support_graph(driver, words)?),
            Address(meshes.normals),
            Address(meshes.incidence),
            Address(meshes.polygons),
            Address(b.model("ccd_tolerance", &[1])?),
            Address(b.model("fixed_xpos", &[TERRAIN, 3])?),
            Address(b.model("fixed_xmat", &[TERRAIN, 3, 3])?),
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
            "BacklashBoxMesh",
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
    fn feature_offsets_remain_local_across_empty_rows_and_shared_hulls() -> Result<()> {
        let dense = [2, 0, 2, 0, 0, 0, 1, 4, 0, 1, 9, 0];
        let out = features(&dense, 2, 3, 4)?;
        assert_eq!(&out[..12], &[4, 6, 6, 0, 2, 0, 0, 0, 0, 0, 0, 0]);
        assert_eq!(&out[12..], &[4, 5, 6, 4, 9, 0, 0, 0, 0, 0, 0, 0]);
        assert!(features(&dense, 2, 3, 3).is_err());
        assert!(features(&[3, 4, 5], 1, 3, 4).is_err());
        assert!(features(&[-1, 0, 0], 1, 3, 4).is_err());
        assert!(features(&[1, 3, 1, 7, 1, 2], 3, 2, 3).is_err());
        Ok(())
    }

    #[test]
    fn only_reachable_meshes_have_offsets_and_identical_meshes_share_storage() -> Result<()> {
        let mut kinds = vec![6; GEOMS];
        kinds[TERRAIN..].fill(7);
        let mut data = vec![-1; GEOMS];
        data[TERRAIN..TERRAIN + 6].copy_from_slice(&[3, 20, 18, 20, 2, 20]);
        let pairs = [0, 1777, 1778, 1779, 1780, 1781];
        let (mapping, meshes) = reachable(&kinds, &data, &pairs)?;
        assert_eq!(meshes, [2, 3, 18, 20]);
        assert_eq!(&mapping[..6], &[1, 3, 2, 3, 0, -1]);
        data[TERRAIN] = -1;
        assert!(reachable(&kinds, &data, &pairs).is_err());
        assert!(reachable(&kinds, &data, &[GEOMS as i32]).is_err());
        Ok(())
    }
}
