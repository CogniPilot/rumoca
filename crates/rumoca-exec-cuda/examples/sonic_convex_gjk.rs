// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check native convex narrowphase against a pinned SONIC 089 collision capture.

#![allow(unsafe_code)]

mod resident_limits;
mod sonic_convex_gjk {
    pub(super) mod geometry;
    pub(super) mod launch;
    pub(super) mod manifold;
}

use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraphStage, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use sonic_convex_gjk::{
    geometry::{self, FAMILIES, GEOMETRIES, bytes, ints, upload},
    launch, manifold,
};
use std::{error::Error, path::Path};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

const SAMPLES: usize = 24;
const PAIRS: usize = 1799;
const OUTPUTS: [(&str, usize); 3] = [("convex_phase", 65), ("convex_epa", 33), ("manifold", 26)];
fn upload_ints(device: &CudaDriver, data: &[i32]) -> Result<Arg> {
    let raw = data
        .iter()
        .flat_map(|value| value.to_le_bytes())
        .collect::<Vec<_>>();
    upload(device, &raw)
}

struct Candidates {
    pairs: Vec<i32>,
    ids: Vec<i32>,
    worlds: Vec<i32>,
    slots: Vec<usize>,
    kinds: Vec<i32>,
}

impl Candidates {
    fn append(&mut self, slot: usize, row: &[i32]) -> Result<()> {
        if row[..2].iter().any(|&id| id as usize >= GEOMETRIES) || row[2..] != [-1, -1] {
            return Err("expected implicit geometry pairs without sensors".into());
        }
        self.pairs.extend_from_slice(&row[..2]);
        self.ids.extend_from_slice(&row[2..]);
        self.worlds.push((slot / PAIRS) as i32);
        self.slots.push(slot);
        Ok(())
    }

    fn read(root: &Path) -> Result<Self> {
        let counts = ints(root, "broadphase_count", SAMPLES)?;
        let records = ints(root, "broadphase_pairs", SAMPLES * PAIRS * 4)?;
        let kinds = ints(root, "geom_type", GEOMETRIES)?;
        let mut queue = Self {
            pairs: vec![],
            ids: vec![],
            worlds: vec![],
            slots: vec![],
            kinds,
        };
        for (world, &count) in counts.iter().enumerate() {
            if count as usize > PAIRS {
                return Err("invalid candidate count".into());
            }
            for slot in world * PAIRS..world * PAIRS + count as usize {
                queue.append(slot, &records[4 * slot..4 * slot + 4])?;
            }
        }
        if queue.slots.is_empty() {
            return Err("empty candidate queue".into());
        }
        Ok(queue)
    }

    fn arguments(
        &self,
        device: &CudaDriver,
        root: &Path,
        layout: geometry::SupportLayout,
    ) -> Result<Vec<Arg>> {
        let field = |name, count| upload(device, &bytes(root, name, count)?);
        let mut args = vec![
            upload_ints(device, &[self.slots.len() as i32])?,
            upload_ints(device, &self.pairs)?,
            upload_ints(device, &self.ids)?,
            upload_ints(device, &self.worlds)?,
            upload_ints(device, &self.kinds)?,
            field("geom_size", GEOMETRIES * 3)?,
            field("geom_margin", GEOMETRIES)?,
            field("geom_gap", GEOMETRIES)?,
            field("geom_xpos", SAMPLES * GEOMETRIES * 3)?,
            field("geom_xquat", SAMPLES * GEOMETRIES * 4)?,
        ];
        args.extend(geometry::mesh_inputs(device, root, layout)?);
        Ok(args)
    }

    fn compare(
        &self,
        root: &Path,
        actual: &[f32],
        statuses: &[u8],
        name: &str,
        width: usize,
    ) -> Result<()> {
        let expected = if name == "manifold" {
            manifold::published(self, root)?
        } else {
            bytes(root, name, SAMPLES * PAIRS * width)?
        };
        let reference = expected.as_chunks::<4>().0;
        let mut counts = [0; FAMILIES.len()];
        let mut epa = 0;
        let mut shallow = 0;
        let mut mismatches = [0; FAMILIES.len()];
        for (row, &slot) in self.slots.iter().enumerate() {
            let pair = &self.pairs[2 * row..2 * row + 2];
            let first = self.kinds[pair[0] as usize];
            let second = self.kinds[pair[1] as usize];
            let status = i32::from_le_bytes(statuses.as_chunks::<4>().0[row]);
            let family = FAMILIES.iter().position(|&v| v == (first, second));
            if status != i32::from(family.is_some()) {
                return Err(format!("slot {slot}, pair {pair:?} returned status {status}").into());
            }
            let Some(family) = family else {
                continue;
            };
            counts[family] += 1;
            let phase = &actual[row * width..][..width];
            if name == "convex_phase" {
                epa += usize::from(phase[0] == 1.0);
                shallow += usize::from(phase[0] == 0.0 && phase[17] > 0.0);
            }
            compare_row(
                pair,
                slot,
                phase,
                &reference[slot * width..][..width],
                &mut mismatches[family],
            );
        }
        let total: usize = counts.iter().sum();
        if name == "convex_phase" {
            println!("GJK pairs {FAMILIES:?} counts {counts:?}, EPA {epa}, inflated {shallow}");
        }
        let failed: usize = mismatches.iter().sum();
        println!(
            "{name} {failed}/{} mismatched words, by family {mismatches:?}",
            width * total
        );
        if total == 0 || failed != 0 {
            return Err(format!("{name} replay failed").into());
        }
        Ok(())
    }
}

fn compare_row(
    pair: &[i32],
    slot: usize,
    phase: &[f32],
    expected: &[[u8; 4]],
    mismatches: &mut usize,
) {
    for (word, (&value, &target)) in phase.iter().zip(expected).enumerate() {
        if value.to_le_bytes() == target {
            continue;
        }
        if *mismatches < 8 {
            eprintln!(
                "world {} slot {} pair {pair:?} word {word}: {value:?} expected {:?}",
                slot / PAIRS,
                slot % PAIRS,
                f32::from_le_bytes(target)
            );
        }
        *mismatches += 1;
    }
}

fn launch(
    device: &CudaDriver,
    module: CUmodule,
    plan: &launch::Launch,
    args: &[Arg],
    status: CUdeviceptr,
    count: u32,
) -> Result<()> {
    let function = device.get_function(module, plan.entry())?;
    let submissions = plan.submissions(args)?;
    let mut stages = vec![CudaGraphStage::Fill {
        destination: status,
        byte: 0,
        bytes: 4 * count as usize,
        predecessors: &[],
    }];
    let deps = (0..submissions.len())
        .map(|index| [index])
        .collect::<Vec<_>>();
    for (submission, predecessors) in submissions.iter().zip(&deps) {
        let (grid, block, shared_bytes) = submission.dimensions();
        stages.push(CudaGraphStage::Kernel(CudaKernelStage {
            function,
            grid,
            block,
            shared_bytes,
            arguments: &submission.arguments,
            predecessors,
        }));
    }
    // The caller validates the complete argument ABI and owns all allocations
    // until this stream has synchronized.
    let graph = unsafe { device.build_graph(&stages)? };
    unsafe { graph.enqueue(CUstream::null())? };
    device.synchronize()?;
    Ok(())
}

fn main() -> Result<()> {
    if resident_limits::config().atomic_scatter {
        return Err("the convex contact replay has no Newton scatter".into());
    }
    let args = resident_limits::args().collect::<Vec<_>>();
    let [cubin, root] = args.as_slice() else {
        return Err("expected a convex GJK cubin and staged capture path".into());
    };
    let root = Path::new(root);
    let candidates = Candidates::read(root)?;
    let count = candidates.slots.len();
    let device = resident_limits::driver()?;
    let module = device.load_cubin_or_baseline(Path::new(cubin), launch::LEGACY)?;
    let plan = launch::Launch::bind(&device, module, count as u32)?;
    let mut arguments = candidates.arguments(&device, root, plan.support)?;
    let mut outputs = vec![];
    for (name, width) in OUTPUTS {
        let ptr = device.alloc::<f32>(count * width)?;
        outputs.push((name, width, ptr));
        arguments.push(Arg::Address(ptr));
    }
    let status = device.alloc_bytes(count * 4)?;
    arguments.extend([
        Arg::Address(status),
        Arg::Unsigned(count as u32),
        Arg::Unsigned(SAMPLES as u32),
    ]);
    launch(&device, module, &plan, &arguments, status, count as u32)?;
    let mut statuses = vec![0; count * 4];
    device.copy_bytes_d2h(&mut statuses, status)?;
    // Report differences at every boundary of this same kernel invocation.
    let mut failures = Vec::new();
    for (name, width, ptr) in outputs {
        let mut values = vec![0.0; count * width];
        device.copy_d2h(&mut values, ptr)?;
        if let Err(error) = candidates.compare(root, &values, &statuses, name, width) {
            failures.push(error.to_string());
        }
    }
    if !failures.is_empty() {
        return Err(failures.join(", ").into());
    }
    Ok(())
}
