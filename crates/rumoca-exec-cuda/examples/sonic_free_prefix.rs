//! Check the direct CUDA deployment against frozen MuJoCo Warp stage outputs.

#![allow(unsafe_code)]

mod sonic_free_prefix {
    // The modules below name the items of this file as `super::`.
    use super::*;

    pub(super) mod broadphase;
    pub(super) mod euler;
    pub(super) mod forces;
    pub(super) mod geometry;
    pub(super) mod inertia;
    pub(super) mod policy_bridge;
}
mod sonic_resident;
use sonic_free_prefix::{broadphase, euler, forces, geometry, inertia, policy_bridge};
use sonic_resident::{inertia_abi, resident, warp_abi};

use resident::{
    BODIES, BRANCH_ENTRIES, Buffers, CONSTANTS, DOFS, JOINTS, Kernel, MASS_ENTRIES, QPOS, STATE,
    init_state, kernel, load_constants, prepare_kernels, upload_initial_buffer,
};
use rumoca_exec_cuda::{
    CUdeviceptr, CUstream, CudaDriver, CudaGraph, CudaGraphStage, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use std::{
    collections::BTreeMap,
    error::Error,
    fs::File,
    io::{BufReader, Read},
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Layout = &'static [(&'static str, usize)];

const STEPS: usize = 24;
const MODEL: &str = "2be200da3c8c4a994f2fc4a97ee6648aa6f2d266e36f0dcc5265bf63edb9bac1";
const WORD: usize = 4;
enum Stage {
    Kernel(Kernel),
    Copy {
        source: CUdeviceptr,
        destination: CUdeviceptr,
        bytes: usize,
    },
}

struct Reference {
    worlds: usize,
    samples: BufReader<File>,
    forces: Option<forces::Trace>,
    geometry: Option<geometry::Trace>,
    broadphase: Option<broadphase::Trace>,
    euler: Option<euler::Trace>,
    inertia: Option<inertia::Trace>,
}

fn read_reference(root: &Path) -> Result<Reference> {
    let manifest: serde_json::Value =
        serde_json::from_reader(File::open(root.join("reference.json"))?)?;
    let worlds = manifest["worlds"]
        .as_u64()
        .and_then(|count| usize::try_from(count).ok())
        .filter(|&count| count > 0 && count <= i32::MAX as usize / (DOFS * DOFS))
        .ok_or("expected a positive SONIC 089 world count within the device index domain")?;
    if manifest["model_sha256"] != MODEL
        || manifest["steps"] != STEPS
        || manifest["branch_entries"] != BRANCH_ENTRIES
        || manifest["state_fields"] != field_names(STATE)?
    {
        return Err("expected the pinned SONIC 089 free-motion archive".into());
    }
    let forces = forces::Trace::open(root, &manifest, worlds)?;
    let geometry = geometry::Trace::open(root, &manifest, worlds)?;
    let broadphase = broadphase::Trace::open(root, &manifest, worlds)?;
    let euler = euler::Trace::open(root, &manifest, worlds)?;
    let inertia = inertia::Trace::open(root, &manifest, worlds)?;
    if euler.is_some() && forces.is_none() {
        return Err("Euler replay requires the force archive with initial velocity".into());
    }
    if broadphase.is_some() && geometry.is_none() {
        return Err("Broadphase replay requires resident geometry frames".into());
    }
    if inertia.is_some() && euler.is_none() {
        return Err("Inertia replay requires the Euler archive".into());
    }
    Ok(Reference {
        worlds,
        samples: read_samples(root, "samples.bin", STATE, worlds)?,
        forces,
        geometry,
        broadphase,
        euler,
        inertia,
    })
}

fn field_names(layout: Layout) -> Result<serde_json::Value> {
    let names: Vec<_> = layout.iter().map(|(field, _)| field).collect();
    Ok(serde_json::to_value(names)?)
}

fn read_samples(root: &Path, file: &str, layout: Layout, worlds: usize) -> Result<BufReader<File>> {
    let input = File::open(root.join(file))?;
    let cells: usize = layout.iter().map(|(_, cells)| cells).sum();
    if input.metadata()?.len() != cells as u64 * WORD as u64 * worlds as u64 * STEPS as u64 {
        return Err(format!("unexpected SONIC 089 snapshot file size for {file}").into());
    }
    Ok(BufReader::new(input))
}

fn upload_inputs(
    driver: &CudaDriver,
    buffers: &Buffers,
    input: &mut impl Read,
    layout: Layout,
) -> Result<()> {
    for &(field, cells) in layout {
        let mut bytes = vec![0; cells * WORD * buffers.worlds];
        input.read_exact(&mut bytes)?;
        driver.copy_bytes_h2d(buffers[field], &bytes)?;
    }
    Ok(())
}

fn check_outputs(
    driver: &CudaDriver,
    buffers: &Buffers,
    input: &mut impl Read,
    step: usize,
    layout: Layout,
) -> Result<usize> {
    let mut compared = 0;
    for &(field, cells) in layout {
        let mut expected = vec![0; cells * WORD * buffers.worlds];
        let mut actual = vec![0; expected.len()];
        input.read_exact(&mut expected)?;
        driver.copy_bytes_d2h(&mut actual, buffers[field])?;
        let different = expected
            .as_chunks::<WORD>()
            .0
            .iter()
            .zip(actual.as_chunks::<WORD>().0)
            .enumerate()
            .find(|(_, (a, b))| a != b);
        if let Some((index, (a, b))) = different {
            let expected = f32::from_le_bytes(*a);
            let actual = f32::from_le_bytes(*b);
            return Err(format!(
                "{field} step {step} world {} cell {}: expected {expected:?} ({:#010x}), got {actual:?} ({:#010x})",
                index / cells, index % cells, expected.to_bits(), actual.to_bits()
            ).into());
        }
        compared += cells * buffers.worlds;
    }
    Ok(compared)
}

fn build_graph<'device>(
    driver: &'device CudaDriver,
    cubins: &Path,
    stages: &[Stage],
) -> Result<CudaGraph<'device>> {
    build_graph_with(driver, stages, |module| {
        cubins.join(format!("{module}.cubin"))
    })
}

fn build_graph_with<'device>(
    driver: &'device CudaDriver,
    stages: &[Stage],
    module_path: impl Fn(&str) -> PathBuf,
) -> Result<CudaGraph<'device>> {
    let modules = stages
        .iter()
        .filter_map(|stage| match stage {
            Stage::Kernel(kernel) => Some(kernel.module),
            Stage::Copy { .. } => None,
        })
        .collect::<std::collections::BTreeSet<_>>()
        .into_iter()
        .map(|name| Ok((name, driver.load_cubin(&module_path(name))?)))
        .collect::<Result<BTreeMap<_, _>>>()?;
    let predecessors: Vec<_> = (0..stages.len()).map(|i| i.checked_sub(1)).collect();
    let plan = stages
        .iter()
        .zip(&predecessors)
        .map(|(stage, predecessor)| match stage {
            Stage::Kernel(kernel) => Ok(CudaGraphStage::Kernel(CudaKernelStage {
                function: driver
                    .get_function(modules[kernel.module], kernel.symbol)
                    .map_err(|error| {
                        format!("{}.cubin {}: {error}", kernel.module, kernel.symbol)
                    })?,
                grid: [kernel.grid, 1, 1],
                block: [kernel.block, 1, 1],
                shared_bytes: kernel.shared_bytes,
                arguments: &kernel.arguments,
                predecessors: predecessor.as_slice(),
            })),
            &Stage::Copy {
                source,
                destination,
                bytes,
            } => Ok(CudaGraphStage::Copy {
                source,
                destination,
                bytes,
                predecessors: predecessor.as_slice(),
            }),
        })
        .collect::<Result<Vec<_>>>()?;
    // The module symbols and resident allocations implement the pinned fixture ABI.
    Ok(unsafe { driver.build_graph(&plan)? })
}

impl Reference {
    fn prepare(&self, driver: &CudaDriver, archive: &Path) -> Result<(Buffers, Vec<Stage>)> {
        let mut buffers = Buffers::new(self.worlds);
        load_constants(driver, archive, CONSTANTS, &mut buffers)?;
        init_state(driver, STATE, &mut buffers)?;
        if self.forces.is_some() {
            forces::load_buffers(driver, archive, &mut buffers)?;
        }
        let mut stages: Vec<_> = prepare_kernels(&buffers, self.forces.is_some())
            .into_iter()
            .flatten()
            .map(Stage::Kernel)
            .collect();
        if self.geometry.is_some() {
            geometry::load_buffers(driver, archive, &mut buffers)?;
            stages.insert(1, Stage::Kernel(geometry::schedule(&buffers)));
        }
        if let Some(broadphase) = &self.broadphase {
            broadphase.load_buffers(driver, archive, &mut buffers)?;
            stages.splice(2..2, broadphase.schedule(&buffers));
        }
        if let Some(euler) = &self.euler {
            euler::load_buffers(driver, archive, &mut buffers)?;
            if self.inertia.is_some() {
                inertia::load_buffers(driver, archive, &mut buffers)?;
            }
            let [slope, copy, diagonal, velocity, position, time] =
                euler::schedule(&buffers, euler.warn_badqacc);
            if self.inertia.is_some() {
                let [smooth, damped] = inertia::schedule(&buffers);
                stages.extend([
                    smooth, slope, copy, diagonal, damped, velocity, position, time,
                ]);
            } else {
                stages.extend([slope, copy, diagonal, velocity, position, time]);
            }
        }
        Ok((buffers, stages))
    }

    fn upload(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
        bridge: Option<&mut policy_bridge::Bridge>,
    ) -> Result<usize> {
        let continuing = self.euler.is_some() && step > 0;
        let mut compared = 0;
        if continuing {
            compared += check_outputs(driver, buffers, &mut self.samples, step, &STATE[..1])?;
        } else {
            upload_inputs(driver, buffers, &mut self.samples, &STATE[..1])?;
        }
        if let Some(force) = &mut self.forces {
            compared += force.upload(driver, buffers, step, continuing, bridge)?;
        }
        if let Some(euler) = &mut self.euler {
            euler.upload(driver, buffers, self.inertia.is_some())?;
        }
        if let Some(inertia) = &mut self.inertia {
            inertia.upload(driver, buffers)?;
        }
        Ok(compared)
    }

    fn check(&mut self, driver: &CudaDriver, buffers: &Buffers, step: usize) -> Result<usize> {
        // Check producers first so a failed solve is reported before its Euler consumers.
        let mut compared = check_outputs(driver, buffers, &mut self.samples, step, &STATE[1..])?;
        if let Some(geometry) = &mut self.geometry {
            compared += geometry.check(driver, buffers, step)?;
        }
        if let Some(force) = &mut self.forces {
            compared += force.check(driver, buffers, step)?;
        }
        if let Some(inertia) = &mut self.inertia {
            compared += inertia.check(driver, buffers, step)?;
        }
        if let Some(euler) = &mut self.euler {
            compared += euler.check(driver, buffers, step)?;
        }
        Ok(compared)
    }
}

fn replay(
    cubins: &Path,
    archive: &Path,
    warp_broadphase: Option<&Path>,
    policy: Option<(&Path, &[usize])>,
) -> Result<()> {
    let mut reference = read_reference(archive)?;
    let driver = CudaDriver::new()?;
    let (buffers, mut stages) = reference.prepare(&driver, archive)?;
    let mut bridge = if let Some((_, ports)) = policy {
        if reference.forces.is_none() || reference.euler.is_none() {
            return Err("policy bridge replay requires archived forces and Euler state".into());
        }
        let bridge = policy_bridge::Bridge::prepare(&driver, archive, buffers.worlds, ports)?;
        stages.splice(0..0, bridge.schedule(&buffers));
        Some(bridge)
    } else {
        None
    };
    let graph = build_graph_with(&driver, &stages, |module| match (module, policy) {
        ("policy_bridge", Some((file, _))) => file.to_path_buf(),
        _ => cubins.join(format!("{module}.cubin")),
    })?;
    let mut timing = warp_broadphase
        .map(|warp| broadphase::Paired::open(&driver, &buffers, cubins, archive, warp))
        .transpose()?;
    let mut compared = 0;
    let mut pairs = 0;
    let mut bridge_values = 0;
    for step in 0..STEPS {
        compared += reference.upload(&driver, &buffers, step, bridge.as_mut())?;
        if let Some(bridge) = bridge.as_mut() {
            bridge.expect_state(&driver, &buffers)?;
        }
        unsafe { graph.enqueue(CUstream::null())? };
        driver.synchronize()?;
        if let Some(bridge) = &bridge {
            bridge_values += bridge.check(&driver, &buffers, step)?;
        }
        compared += reference.check(&driver, &buffers, step)?;
        if let Some(broadphase) = &mut reference.broadphase {
            pairs += broadphase.check(&driver, &buffers, step)?;
        }
        if let Some(timing) = &mut timing {
            timing.sample(&driver, &buffers, step)?;
        }
    }
    if bridge.is_some() {
        println!(
            "SONIC 089 CUDA policy bridge: {bridge_values} bitwise state and control cells across {STEPS} substeps"
        );
    }
    if let Some(broadphase) = &mut reference.broadphase {
        broadphase.finish()?;
        println!(
            "SONIC 089 CUDA broadphase: {pairs} matching candidate records across {STEPS} snapshots"
        );
    }
    println!(
        "SONIC 089 CUDA free-motion prefix: {compared} bitwise values over {} worlds × {STEPS} snapshots, {} graph stages",
        reference.worlds,
        stages.len(),
    );
    if let Some(timing) = timing {
        timing.finish()?;
    }
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<_> = std::env::args_os().skip(1).collect();
    match args.as_slice() {
        [cubins, archive] => replay(Path::new(cubins), Path::new(archive), None, None),
        [mode, cubins, archive, stock] if mode == "--compare-broadphase" => replay(
            Path::new(cubins),
            Path::new(archive),
            Some(Path::new(stock)),
            None,
        ),
        [mode, cubins, archive, bridge, ports @ ..] if mode == "--policy-bridge" => {
            let values = ports.iter().map(|port| -> Result<usize> {
                Ok(port.to_str().ok_or("non-UTF8 policy bridge coordinate")?.parse()?)
            }).collect::<Result<Vec<_>>>()?;
            replay(Path::new(cubins), Path::new(archive), None, Some((Path::new(bridge), &values)))
        }
        [mode, cubins, archive] if mode == "--inertia-only" => {
            inertia::replay(Path::new(cubins), Path::new(archive), inertia::Abi::Resident)
        }
        [mode, cubins, archive] if mode == "--inertia-abi" => {
            inertia::replay(Path::new(cubins), Path::new(archive), inertia::Abi::Pinned)
        }
        [mode, cubins, archive, stock] if mode == "--compare-inertia-abi" => {
            inertia::compare(Path::new(cubins), Path::new(archive), Path::new(stock))
        }
        [mode, candidate, archive, stock] if mode == "--compare-inertia-factors" => {
            inertia::compare_factors(Path::new(candidate), Path::new(archive), Path::new(stock), false)
        }
        [mode, candidate, archive, stock] if mode == "--compare-inertia-pivots" => {
            inertia::compare_factors(Path::new(candidate), Path::new(archive), Path::new(stock), true)
        }
        _ => Err(
            "usage: sonic_free_prefix [--inertia-only | --inertia-abi] <cubin-directory> <reference-directory>\n\
             or: sonic_free_prefix --compare-broadphase <cubin-directory> <reference-directory> <warp-cubin>\n\
             or: sonic_free_prefix --policy-bridge <cubin-directory> <reference-directory> <bridge-cubin> <port-coordinates...>\n\
             or: sonic_free_prefix --compare-inertia-abi <cubin-directory> <reference-directory> <warp-cubin>\n\
             or: sonic_free_prefix [--compare-inertia-factors | --compare-inertia-pivots] <publishing-cubin> <reference-directory> <warp-publishing-cubin>"
                .into(),
        ),
    }
}
