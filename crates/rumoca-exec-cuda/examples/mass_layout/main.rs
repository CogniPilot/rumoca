// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Interleaved device timings of ordered mass products on captured inputs.

#![allow(unsafe_code)]

mod fixture;

use fixture::Fixture;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use rumoca_phase_schedule::layout::{self, Region, Variant};
use std::{env, error::Error, path::Path};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const FULL: usize = 6;
const BLOCK: u32 = 256;
const REPEATS: usize = 16;
const TRIALS: usize = 15;
const NAMES: [&str; 5] = ["packed", "split", "panel", "hybrid", "pack+hybrid"];

fn main() -> Result<()> {
    let mut args = env::args_os().skip(1);
    let cubin = args.next().ok_or("missing cubin")?;
    let dir = args.next().ok_or("missing input directory")?;
    let worlds = args
        .next()
        .ok_or("missing world count")?
        .to_string_lossy()
        .parse()?;
    let data = Fixture::load(Path::new(&dir), worlds)?;
    let device = CudaDriver::new()?;
    device.in_context(|| {
        let module = device.load_cubin(Path::new(&cubin))?;
        profile(&device, module, &data)
    })
}

// This single-use example owns one CUDA context. Inputs and outputs remain
// resident through all graphs and are released together on context teardown.
fn upload<T: Copy, const N: usize>(
    device: &CudaDriver,
    words: &[T],
    encode: fn(T) -> [u8; N],
) -> Result<CUdeviceptr> {
    let bytes: Vec<_> = words.iter().copied().flat_map(encode).collect();
    let dst = device.alloc_bytes(bytes.len())?;
    device.copy_bytes_h2d(dst, &bytes)?;
    Ok(dst)
}

struct Launch {
    name: &'static str,
    cells: u32,
    args: Vec<Arg>,
}

fn graph<'d>(
    device: &'d CudaDriver,
    module: CUmodule,
    sequence: &[&Launch],
) -> Result<CudaGraph<'d>> {
    let count = sequence.len() * REPEATS;
    let indices: Vec<_> = (0..count).collect();
    let mut stages = Vec::with_capacity(count);
    for (i, launch) in sequence.iter().cycle().take(count).enumerate() {
        stages.push(CudaKernelStage {
            function: device.get_function(module, launch.name)?,
            grid: [launch.cells.div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &launch.args,
            predecessors: &indices[i.saturating_sub(1)..i],
        });
    }
    // All inputs have checked indices. A predecessor chain serializes panel
    // production, consumption and reuse of the output across repetitions.
    Ok(unsafe { device.build_kernel_graph(&stages)? })
}

struct Output {
    address: CUdeviceptr,
    expected: Vec<f32>,
}

impl Output {
    fn new(device: &CudaDriver, expected: Vec<f32>) -> Result<Self> {
        Ok(Self {
            address: device.alloc::<f32>(expected.len() + BLOCK as usize)?,
            expected,
        })
    }

    fn clear(&self, device: &CudaDriver) -> Result<()> {
        device.copy_h2d(
            self.address,
            &vec![f32::NAN; self.expected.len() + BLOCK as usize],
        )?;
        Ok(())
    }

    fn verify(&self, device: &CudaDriver, name: &str) -> Result<()> {
        let mut words = vec![0.0_f32; self.expected.len() + BLOCK as usize];
        device.copy_d2h(&mut words, self.address)?;
        let (values, guard) = words.split_at(self.expected.len());
        if let Some(i) = values
            .iter()
            .zip(&self.expected)
            .position(|(a, b)| a.to_bits() != b.to_bits())
        {
            return Err(format!(
                "{name} mismatch at {i}: {} vs {}",
                values[i], self.expected[i]
            )
            .into());
        }
        if guard
            .iter()
            .any(|word| word.to_bits() != f32::NAN.to_bits())
        {
            return Err(format!("{name} wrote past the output").into());
        }
        Ok(())
    }
}

fn profile(device: &CudaDriver, module: CUmodule, data: &Fixture) -> Result<()> {
    use Arg::{Address, Unsigned};
    let worlds = u32::try_from(data.worlds)?;
    let dofs = u32::try_from(data.dofs)?;
    let count = u32::try_from(data.mass.len() / data.worlds)?;
    let width = FULL * data.dofs;
    let matrix = upload(device, &data.mass, f32::to_le_bytes)?;
    let vector = upload(device, &data.vector, f32::to_le_bytes)?;
    let starts = upload(device, &data.starts, u32::to_le_bytes)?;
    let entries = upload(device, &data.entries, u64::to_le_bytes)?;
    let expected_panel = data
        .mass
        .chunks_exact(count as usize)
        .flat_map(|world| {
            data.entries[..width]
                .iter()
                .map(move |&key| world[(key >> 32) as usize])
        })
        .collect();
    let panel = Output::new(device, expected_panel)?;
    let result = Output::new(device, data.expected.clone())?;
    let pack = Launch {
        name: "mass_panel",
        cells: u32::try_from(panel.expected.len())?,
        args: vec![
            Address(matrix),
            Address(entries),
            Address(panel.address),
            Unsigned(worlds),
            Unsigned(count),
            Unsigned(width as u32),
        ],
    };
    let product = |name| Launch {
        name,
        cells: worlds * dofs,
        args: vec![
            Address(matrix),
            Address(starts),
            Address(entries),
            Address(vector),
            Address(panel.address),
            Address(result.address),
            Unsigned(worlds),
            Unsigned(dofs),
            Unsigned(count),
            Unsigned(FULL as u32),
        ],
    };
    let hybrid = product("mass_hybrid");
    let graphs = [
        graph(device, module, &[&product("mass_packed")])?,
        graph(device, module, &[&product("mass_split")])?,
        graph(device, module, &[&pack])?,
        graph(device, module, &[&hybrid])?,
        graph(device, module, &[&pack, &hybrid])?,
    ];
    let times = measure(device, &graphs, &result, &panel)?;
    println!("Mass layout {worlds} worlds × {dofs} rows, all products and panel bitwise verified");
    for (name, time) in NAMES.into_iter().zip(times) {
        println!("Mass layout {name} {time} ns");
    }
    for uses in [1, 2, 4, 8] {
        let plan = select(times, uses)?;
        println!(
            "Mass layout model {uses} uses, {} ns, {:?}",
            plan.duration_ns,
            plan.choices[1..]
                .iter()
                .map(|&i| ["packed", "split", "hybrid"][i])
                .collect::<Vec<_>>()
        );
    }
    Ok(())
}

fn measure(
    device: &CudaDriver,
    graphs: &[CudaGraph<'_>; 5],
    result: &Output,
    panel: &Output,
) -> Result<[u64; 5]> {
    let mut timer = device.graph_timer()?;
    let mut measure_one = |i: usize| -> Result<u64> {
        let pack = matches!(i, 2 | 4);
        let product = i != 2;
        if pack {
            panel.clear(device)?;
        }
        if product {
            result.clear(device)?;
        }
        // Warmup packs the panel before its first isolated use. The timer
        // waits for every write before checking the buffers and next graph.
        let elapsed = unsafe { timer.measure(&graphs[i], CUstream::null())? };
        if pack {
            panel.verify(device, NAMES[i])?;
        }
        if product {
            result.verify(device, NAMES[i])?;
        }
        Ok(u64::try_from(elapsed.as_nanos() / REPEATS as u128)?)
    };
    for i in 0..graphs.len() {
        measure_one(i)?;
    }
    let mut samples = [[0; 5]; TRIALS];
    for (trial, sample) in samples.iter_mut().enumerate() {
        for offset in 0..graphs.len() {
            let i = (trial + offset) % graphs.len();
            sample[i] = measure_one(i)?;
        }
    }
    Ok(std::array::from_fn(|i| {
        let mut v = samples.map(|trial| trial[i]);
        v.sort_unstable();
        v[TRIALS / 2]
    }))
}

// The measured combined graph is an independent check of the additive estimate.
// Each use is a new vector against one unchanged matrix.
fn select([packed, split, pack, hybrid, _]: [u64; 5], uses: usize) -> Result<layout::Selection> {
    let mut regions = vec![Region {
        inputs: vec![],
        variants: vec![Variant {
            inputs: vec![],
            output: 0,
            duration_ns: 0,
            conversions: [(1, pack)].into(),
        }],
    }];
    regions.extend((0..uses).map(|_| {
        Region {
            inputs: vec![0],
            variants: [(0, packed), (0, split), (1, hybrid)]
                .into_iter()
                .map(|(layout, duration_ns)| Variant {
                    inputs: vec![layout],
                    output: 0,
                    duration_ns,
                    conversions: Default::default(),
                })
                .collect(),
        }
    }));
    Ok(layout::select(&regions, 1 + uses * 6)?)
}

#[test]
fn priced_panel_is_shared_across_vector_products() -> Result<()> {
    let costs = [12, 10, 7, 6, 14];
    assert_eq!(select(costs, 1)?.choices, [0, 1]);
    assert_eq!(select(costs, 2)?.choices, [0, 2, 2]);
    assert_eq!(select(costs, 2)?.duration_ns, 19);
    Ok(())
}
