//! Check the resident NXN collision queue against captured stock Warp records.

mod edges;

use super::{
    Buffers, Layout, Result, STEPS, Stage, WORD, build_graph, build_graph_with, load_constants,
    read_reference, upload_initial_buffer,
};
use rumoca_exec_cuda::{CUstream, CudaDriver, CudaGraph, CudaGraphTimer};
use std::{
    fs::File,
    io::{BufReader, Read},
    path::Path,
    time::Duration,
};

use super::resident::collision::{self, BLOCK, GEOMETRIES, PAIRS, PER_WORLD_CAPACITY};
const RECORD_WORDS: usize = 5;
const WARP_ENTRY: &str = "_nxn_broadphase__locals__kernel_666dcbd0_cuda_kernel_forward";
const LAUNCHES_PER_TIMING: usize = 16;
type Record = [i32; RECORD_WORDS];

const CONSTANTS: Layout = &[
    ("geom_type", GEOMETRIES),
    ("geom_aabb", GEOMETRIES * 6),
    ("geom_rbound", GEOMETRIES),
    ("geom_margin", GEOMETRIES),
    ("geom_gap", GEOMETRIES),
    ("nxn_pairid_filtered", PAIRS * 2),
];

struct Launch {
    block: u32,
    grid: u32,
    max_blocks: u32,
    capacity: usize,
}

pub(crate) struct Trace {
    launch: Launch,
    records: BufReader<File>,
}

impl Trace {
    pub(crate) fn open(
        root: &Path,
        manifest: &serde_json::Value,
        worlds: usize,
    ) -> Result<Option<Self>> {
        let Some(launch) = manifest.get("broadphase") else {
            return Ok(None);
        };
        let field = |name: &str| {
            launch[name]
                .as_u64()
                .and_then(|value| u32::try_from(value).ok())
                .ok_or_else(|| format!("expected an unsigned broadphase {name}"))
        };
        let launch = Launch {
            block: field("block")?,
            grid: field("grid")?,
            max_blocks: field("max_blocks")?,
            capacity: field("capacity")? as usize,
        };
        if launch.block != BLOCK
            || launch.max_blocks == 0
            || launch.grid
                != ((worlds * PAIRS) as u32)
                    .div_ceil(BLOCK)
                    .min(launch.max_blocks)
            || launch.capacity != PER_WORLD_CAPACITY * worlds
        {
            return Err(
                "unexpected Warp SONIC 089 broadphase launch geometry or queue capacity".into(),
            );
        }
        let records = File::open(root.join("broadphase-outputs.bin"))?;
        let bytes = records.metadata()?.len();
        let maximum = (STEPS * WORD * (1 + RECORD_WORDS * launch.capacity)) as u64;
        if bytes < (STEPS * WORD) as u64 || bytes > maximum {
            return Err("unexpected SONIC 089 broadphase snapshot size".into());
        }
        Ok(Some(Self {
            launch,
            records: BufReader::new(records),
        }))
    }

    pub(crate) fn load_buffers(
        &self,
        driver: &CudaDriver,
        root: &Path,
        buffers: &mut Buffers,
    ) -> Result<()> {
        let pair_ids = std::fs::read(root.join("nxn_pairid_filtered.bin"))?;
        if pair_ids.len() != 2 * PAIRS * WORD || pair_ids.iter().any(|&byte| byte != 0xff) {
            return Err("the pinned SONIC 089 broadphase expects no explicit contact pairs".into());
        }
        let pairs = std::fs::read(root.join("nxn_geom_pair_filtered.bin"))?;
        let (indices, tail) = pairs.as_chunks::<WORD>();
        if !tail.is_empty()
            || indices.len() != 2 * PAIRS
            || indices
                .iter()
                .any(|&index| u32::from_le_bytes(index) as usize >= GEOMETRIES)
        {
            return Err("unexpected SONIC 089 broadphase geometry indices".into());
        }
        upload_initial_buffer(driver, buffers, "nxn_geom_pair_filtered", &pairs)?;
        load_constants(driver, root, CONSTANTS, buffers)?;
        upload_initial_buffer(driver, buffers, "broadphase_zero", &[0; WORD])?;
        upload_initial_buffer(driver, buffers, "ncollision", &[0; WORD])?;
        for (field, width) in [
            ("collision_pair", 2),
            ("collision_pairid", 2),
            ("collision_worldid", 1),
        ] {
            upload_initial_buffer(
                driver,
                buffers,
                field,
                &vec![0; width * self.launch.capacity * WORD],
            )?;
        }
        Ok(())
    }

    pub(crate) fn schedule(&self, buffers: &Buffers) -> [Stage; 2] {
        self.schedule_for(buffers, "SonicResidentBroadphase")
    }

    fn schedule_for(&self, buffers: &Buffers, symbol: &'static str) -> [Stage; 2] {
        [
            Stage::Copy {
                source: buffers["broadphase_zero"],
                destination: buffers["ncollision"],
                bytes: WORD,
            },
            Stage::Kernel(collision::broadphase(
                buffers,
                symbol,
                self.launch.grid,
                self.launch.capacity,
            )),
        ]
    }

    pub(crate) fn check(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        let mut count = [0; WORD];
        self.records.read_exact(&mut count)?;
        let expected_count = u32::from_le_bytes(count) as usize;
        if expected_count > self.launch.capacity {
            return Err(format!("stock broadphase queue overflow in snapshot {step}").into());
        }
        driver.copy_bytes_d2h(&mut count, buffers["ncollision"])?;
        let actual_count = u32::from_le_bytes(count) as usize;
        if actual_count != expected_count {
            return Err(format!(
                "broadphase step {step}: expected {expected_count} pairs, got {actual_count}"
            )
            .into());
        }

        let mut bytes = vec![0; expected_count * RECORD_WORDS * WORD];
        self.records.read_exact(&mut bytes)?;
        let expected: Vec<Record> = bytes
            .as_chunks::<{ RECORD_WORDS * WORD }>()
            .0
            .iter()
            .map(|row| std::array::from_fn(|i| word(row, i)))
            .collect();
        let actual = download_queue(driver, buffers, actual_count)?;
        if let Some((index, (a, b))) = expected
            .iter()
            .zip(&actual)
            .enumerate()
            .find(|(_, (a, b))| a != b)
        {
            return Err(format!(
                "broadphase step {step}, sorted record {index}: expected {a:?}, got {b:?}"
            )
            .into());
        }
        Ok(actual_count)
    }

    pub(crate) fn finish(&mut self) -> Result<()> {
        if self.records.read(&mut [0; 1])? != 0 {
            return Err("unexpected trailing SONIC 089 broadphase records".into());
        }
        Ok(())
    }
}

pub(crate) struct Paired<'device> {
    stock_trace: Trace,
    stock: CudaGraph<'device>,
    candidate: CudaGraph<'device>,
    timer: CudaGraphTimer<'device>,
    stock_time: Vec<Duration>,
    candidate_time: Vec<Duration>,
}

impl<'device> Paired<'device> {
    pub(crate) fn open(
        driver: &'device CudaDriver,
        buffers: &Buffers,
        cubins: &Path,
        archive: &Path,
        warp: &Path,
    ) -> Result<Self> {
        let stock_trace = read_reference(archive)?
            .broadphase
            .ok_or("the paired broadphase requires captured candidate records")?;
        edges::compare(driver, cubins, warp)?;
        // Queue reset stays inside each measured iteration. Grouping launches
        // in one graph amortizes scheduling of the two CUDA events.
        let candidate_stages: Vec<_> = (0..LAUNCHES_PER_TIMING)
            .flat_map(|_| stock_trace.schedule(buffers))
            .collect();
        let stock_stages: Vec<_> = (0..LAUNCHES_PER_TIMING)
            .flat_map(|_| stock_trace.schedule_for(buffers, WARP_ENTRY))
            .collect();
        let candidate = build_graph(driver, cubins, &candidate_stages)?;
        let stock = build_graph_with(driver, &stock_stages, |_| warp.to_path_buf())?;
        Ok(Self {
            stock_trace,
            stock,
            candidate,
            timer: driver.graph_timer()?,
            stock_time: Vec::with_capacity(STEPS),
            candidate_time: Vec::with_capacity(STEPS),
        })
    }

    pub(crate) fn sample(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<()> {
        if step == 0 {
            for _ in 0..8 {
                unsafe { self.stock.enqueue(CUstream::null())? };
                unsafe { self.candidate.enqueue(CUstream::null())? };
            }
            driver.synchronize()?;
        }
        if step.is_multiple_of(2) {
            self.time_stock()?;
            self.time_candidate()?;
            // Put validation readback after both timed graphs. Re-publish the
            // stock queue when the candidate was the last timed graph.
            unsafe { self.stock.enqueue(CUstream::null())? };
            driver.synchronize()?;
        } else {
            self.time_candidate()?;
            self.time_stock()?;
        }
        self.stock_trace.check(driver, buffers, step)?;
        Ok(())
    }

    fn time_stock(&mut self) -> Result<()> {
        self.stock_time
            .push(unsafe { self.timer.measure(&self.stock, CUstream::null())? });
        Ok(())
    }

    fn time_candidate(&mut self) -> Result<()> {
        self.candidate_time
            .push(unsafe { self.timer.measure(&self.candidate, CUstream::null())? });
        Ok(())
    }

    pub(crate) fn finish(mut self) -> Result<()> {
        self.stock_trace.finish()?;
        let stock = median_microseconds(&mut self.stock_time) / LAUNCHES_PER_TIMING as f64;
        let candidate = median_microseconds(&mut self.candidate_time) / LAUNCHES_PER_TIMING as f64;
        println!(
            "SONIC 089 paired broadphase over {STEPS} snapshots (queue reset and kernel): Warp {stock:.3} µs, Rumoca {candidate:.3} µs, {:.3}x Warp throughput",
            stock / candidate,
        );
        Ok(())
    }
}

fn median_microseconds(values: &mut [Duration]) -> f64 {
    values.sort_unstable();
    let upper = values.len() / 2;
    let lower = (values.len() - 1) / 2;
    (values[lower].as_secs_f64() + values[upper].as_secs_f64()) * 0.5e6
}

fn download_queue(driver: &CudaDriver, buffers: &Buffers, count: usize) -> Result<Vec<Record>> {
    if count == 0 {
        return Ok(Vec::new());
    }
    let mut pairs = vec![0; 2 * count * WORD];
    let mut ids = vec![0; 2 * count * WORD];
    let mut worlds = vec![0; count * WORD];
    driver.copy_bytes_d2h(&mut pairs, buffers["collision_pair"])?;
    driver.copy_bytes_d2h(&mut ids, buffers["collision_pairid"])?;
    driver.copy_bytes_d2h(&mut worlds, buffers["collision_worldid"])?;
    let mut records: Vec<_> = (0..count)
        .map(|i| {
            [
                word(&worlds, i),
                word(&pairs, 2 * i),
                word(&pairs, 2 * i + 1),
                word(&ids, 2 * i),
                word(&ids, 2 * i + 1),
            ]
        })
        .collect();
    // Warp allocates slots with atomics. Collision records are compared as a
    // multiset before the downstream deterministic collision sort.
    records.sort_unstable();
    Ok(records)
}

fn word(bytes: &[u8], index: usize) -> i32 {
    i32::from_le_bytes(bytes[index * WORD..(index + 1) * WORD].try_into().unwrap())
}
