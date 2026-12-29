// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare every possible box slot, including those missing in the reference.

mod carry_interval;
mod guards;
mod refinement;
pub(super) mod starts;
pub(super) mod train;

use clap::Parser;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{
    error::Error,
    fs,
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const N: usize = 4 * 656;
const INPUT: usize = 238;
const SLOTS: usize = 8 + 33 * 2;
const CONTACTS: usize = 64;

#[derive(Parser)]
struct Args {
    reference: PathBuf,
    #[arg(long)]
    ordered: bool,
    #[arg(long, conflicts_with = "ordered")]
    compare_orders: bool,
    #[arg(long)]
    pullback: bool,
    #[arg(long, requires = "pullback")]
    finite_difference: bool,
    #[arg(long)]
    time_guards: Option<PathBuf>,
    #[arg(long, requires_all = ["time_guards", "pullback"])]
    step_study: Option<PathBuf>,
}

fn status(driver: &CudaDriver, status: CUdeviceptr, n: usize) -> Result<()> {
    let mut flags = vec![0; n * 4];
    driver.copy_bytes_d2h(&mut flags, status)?;
    for (i, &b) in flags.as_chunks::<4>().0.iter().enumerate() {
        let code = i32::from_le_bytes(b);
        if code != 0 {
            return Err(format!("carry sample {i} failed with status {code}").into());
        }
    }
    Ok(())
}

fn field(dir: &Path, name: &str, count: usize) -> Result<Vec<f32>> {
    floats(dir, &format!("{name}.bin"), count)
}

fn floats(dir: &Path, name: &str, count: usize) -> Result<Vec<f32>> {
    let bytes = fs::read(dir.join(name))?;
    if bytes.len() != count * 4 {
        return Err(format!("incorrect {name} size").into());
    }
    let data: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|x| f32::from_le_bytes(*x))
        .collect();
    if !data.iter().all(|x| x.is_finite()) {
        return Err(format!("non-finite {name}").into());
    }
    Ok(data)
}

struct Capture {
    inputs: Vec<f32>,
    pairs: Vec<f32>,
    contacts: Vec<f32>,
    one: Vec<f32>,
}

impl Capture {
    fn read(dir: &Path) -> Result<Self> {
        Ok(Self {
            inputs: field(dir, "input", N * INPUT)?,
            pairs: field(dir, "pairs", 536 * 4)?,
            contacts: field(dir, "contacts", N * CONTACTS * 9)?,
            one: field(dir, "step1", N * 242)?,
        })
    }

    fn slots(&self, world: usize) -> Result<[Option<&[f32]>; SLOTS]> {
        let mut result = [None; SLOTS];
        let count = index(self.one[world * 242 + 126], CONTACTS + 1)?;
        for i in world * CONTACTS..world * CONTACTS + count {
            let point = &self.contacts[9 * i..9 * i + 9];
            let pair = index(point[0], 536)?;
            let a = index(self.pairs[4 * pair], 34)?;
            let b = index(self.pairs[4 * pair + 1], 35)?;
            if b != 34 {
                continue;
            }
            let id = if a == 0 {
                index(point[1], 8)?
            } else {
                8 + 2 * (a - 1) + index(point[1], 2)?
            };
            if result[id].replace(point).is_some() || point[2] >= 0.0 {
                return Err("invalid or duplicate box contact".into());
            }
        }
        Ok(result)
    }

    fn upload(&self, driver: &CudaDriver, start: usize, width: usize) -> Result<CUdeviceptr> {
        let values: Vec<_> = self
            .inputs
            .as_chunks::<INPUT>()
            .0
            .iter()
            .flat_map(|x| &x[start..start + width])
            .copied()
            .collect();
        let ptr = driver.alloc::<f32>(values.len())?;
        driver.copy_h2d(ptr, &values)?;
        Ok(ptr)
    }
}

fn index(value: f32, end: usize) -> Result<usize> {
    let id = value as usize;
    if id >= end || id as f32 != value {
        return Err(format!("invalid index {value} for {end}").into());
    }
    Ok(id)
}

fn evaluate(
    driver: &CudaDriver,
    module: CUmodule,
    capture: &Capture,
    ordered: bool,
) -> Result<Vec<f32>> {
    let mut out = vec![0.0_f32; N * SLOTS * 14];
    let mut boxes = vec![0.0_f32; N * 10];
    let mut rows = vec![0.0_f32; N * (1 + 9 * CONTACTS)];
    let contacts = driver.alloc::<f32>(rows.len())?;
    let pointers = [
        capture.upload(driver, 0, 43)?,
        capture.upload(driver, 43, 41)?,
        capture.upload(driver, 125, 29)?,
        driver.alloc::<f32>(boxes.len())?,
        driver.alloc::<f32>(out.len())?,
    ];
    let stage = CudaKernelStage {
        function: driver.get_function(module, "box_witnesses")?,
        grid: [N as u32, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &pointers.map(Arg::Address),
        predecessors: &[],
    };
    let scene = CudaKernelStage {
        function: driver.get_function(module, "scene_contacts")?,
        grid: [N as u32, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &[pointers[0], pointers[1], pointers[2], contacts].map(Arg::Address),
        predecessors: &[],
    };
    // SAFETY: one warp per row with three input and two output buffers sized
    // above for the generated kernel. All remain live through synchronization.
    let graph = unsafe { driver.build_kernel_graph(&[stage, scene])? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    driver.copy_d2h(&mut boxes, pointers[3])?;
    driver.copy_d2h(&mut out, pointers[4])?;
    driver.copy_d2h(&mut rows, contacts)?;
    driver.free(contacts)?;
    for ptr in pointers {
        driver.free(ptr)?;
    }
    if !boxes.iter().chain(&out).chain(&rows).all(|x| x.is_finite()) {
        return Err("nonfinite box witness or invalid tree".into());
    }
    compare_scene(capture, &rows, ordered)?;
    Ok(out)
}

fn witness_ids(a: &[f32]) -> String {
    a.as_chunks::<9>()
        .0
        .iter()
        .map(|x| format!("{}.{}", x[0], x[1]))
        .collect::<Vec<_>>()
        .join(" ")
}

fn compare_scene(data: &Capture, rows: &[f32], ordered: bool) -> Result<()> {
    if rows.len() != data.one.len() / 242 * (1 + 9 * CONTACTS)
        || !rows.iter().all(|x| x.is_finite())
    {
        return Err("incomplete or non-finite scene contacts".into());
    }
    let (mut total, mut geometry, mut order, mut missed) = (0, 0, 0, 0);
    let mut worst = 0.0_f32;
    for (i, block) in rows
        .as_chunks::<{ 1 + 9 * CONTACTS }>()
        .0
        .iter()
        .enumerate()
    {
        let count = index(block[0], CONTACTS + 1)?;
        let reference = index(data.one[242 * i + 126], CONTACTS + 1)?;
        let actual = &block[1..1 + 9 * count];
        let points = &data.contacts[i * 9 * CONTACTS..i * 9 * CONTACTS + reference * 9];
        let mut mismatch = count != reference;
        let mut seen = [false; CONTACTS];
        for (j, x) in actual.as_chunks::<9>().0.iter().enumerate() {
            let Some((k, y)) = points
                .as_chunks::<9>()
                .0
                .iter()
                .enumerate()
                .find(|(_, y)| x[..2] == y[..2])
            else {
                missed += 1;
                mismatch = true;
                continue;
            };
            if seen[k] {
                return Err("duplicate pair/slot".into());
            }
            seen[k] = true;
            mismatch |= j != k;
            let error = x[2..]
                .iter()
                .zip(&y[2..])
                .fold(0.0_f32, |v, (a, b)| v.max((a - b).abs()));
            if error > 0.0 && geometry < 3 {
                eprintln!("sample {i} witness {x:?} expected {y:?}");
            }
            if error > 0.0 {
                geometry += 1;
                worst = worst.max(error);
            }
        }
        missed += seen[..reference].iter().filter(|&&x| !x).count();
        if mismatch {
            if ordered && order < 3 {
                eprintln!(
                    "sample {i} actual   {}\n           expected {}",
                    witness_ids(actual),
                    witness_ids(points)
                );
            }
            order += 1;
        }
        total += count;
    }
    println!(
        "scene contacts {total}, missing or extra {missed}, geometry {geometry}, worst {worst:e}, samples out of order {order}"
    );
    if total == 0 || missed + geometry > 0 || (ordered && order > 0) {
        return Err("scene contact mismatch".into());
    }
    Ok(())
}

#[derive(Default, Debug)]
struct Stats {
    active: usize,
    missing: usize,
    extra: usize,
    different: usize,
    max_error: [f32; 3],
}

impl Stats {
    fn check(&mut self, id: usize, row: &[f32], expected: Option<&[f32]>) -> Result<()> {
        if row[13] == 0.0 {
            self.missing += usize::from(expected.is_some());
            return Ok(());
        }
        let slot = if id < 8 { id } else { id % 2 };
        if row[13] != (slot + 1) as f32 || row[12] >= 0.0 {
            return Err("invalid native witness".into());
        }
        self.active += 1;
        let Some(point) = expected else {
            self.extra += 1;
            return Ok(());
        };
        let mut error = [0.0_f32; 3];
        error[0] = (row[12] - point[2]).abs();
        for k in 0..3 {
            error[1] = error[1].max((row[k] - point[k + 3]).abs());
            error[2] = error[2].max((row[k + 3] - point[k + 6]).abs());
        }
        self.different += usize::from(error != [0.0; 3]);
        for (max, x) in self.max_error.iter_mut().zip(error) {
            *max = max.max(x);
        }
        Ok(())
    }
}

fn compare(data: &Capture, out: &[f32]) -> Result<()> {
    let mut stats = [Stats::default(), Stats::default()];
    for world in 0..N {
        for (id, expected) in data.slots(world)?.into_iter().enumerate() {
            let start = (world * SLOTS + id) * 14;
            stats[usize::from(id >= 8)].check(id, &out[start..start + 14], expected)?;
        }
    }
    println!(
        "{N} transitions, floor {:?}, robot {:?}",
        stats[0], stats[1]
    );
    if stats
        .iter()
        .any(|s| s.active == 0 || s.missing + s.extra + s.different != 0)
    {
        return Err("box contact mismatch".into());
    }
    Ok(())
}

pub(super) fn run(
    driver: &CudaDriver,
    module: CUmodule,
    args: impl Iterator<Item = std::ffi::OsString>,
) -> Result<()> {
    let args = Args::try_parse_from(std::iter::once("g1-carry".into()).chain(args))?;
    if args.pullback && !(args.ordered || args.compare_orders) {
        return Err("pullback requires ordered traversal".into());
    }
    let capture = Capture::read(&args.reference)?;
    let reference = if args.compare_orders {
        carry_interval::contrast(&args.reference, &capture)?
    } else {
        capture
    };
    let witnesses = evaluate(
        driver,
        module,
        &reference,
        args.ordered || args.compare_orders,
    )?;
    compare(&reference, &witnesses)?;
    if !(args.ordered || args.compare_orders) {
        println!("Contact geometry only. Capture with --also-ordered to check the dynamics.");
        return Ok(());
    }
    let dir = if args.compare_orders {
        args.reference.join("ordered")
    } else {
        args.reference.clone()
    };
    let states = carry_interval::forward::verify(driver, module, &reference, &dir)?;
    if let Some(path) = &args.time_guards {
        guards::run(driver, path, &reference, &states)?;
    }
    if args.pullback {
        carry_interval::gradient::verify(driver, module, &reference, &dir, args.finite_difference)?;
    }
    if let (Some(study), Some(floor)) = (&args.step_study, &args.time_guards) {
        refinement::run(driver, module, &reference, &dir, study, floor)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn blank() -> Capture {
        Capture {
            inputs: Vec::new(),
            pairs: vec![0.0; 536 * 4],
            contacts: vec![0.0; 9 * CONTACTS],
            one: vec![0.0; 242],
        }
    }

    #[test]
    fn late_slots_are_distinct_and_duplicates_fail() -> Result<()> {
        let mut data = blank();
        data.one[126] = 2.0;
        data.pairs[1] = 34.0;
        data.pairs[4] = 33.0;
        data.pairs[5] = 34.0;
        data.contacts[0..3].copy_from_slice(&[0., 7., -0.01]);
        data.contacts[9..12].copy_from_slice(&[1., 1., -0.02]);
        let slots = data.slots(0)?;
        assert!(slots[7].is_some() && slots[SLOTS - 1].is_some());
        data.contacts[9..12].copy_from_slice(&[0., 7., -0.01]);
        assert!(data.slots(0).is_err());
        Ok(())
    }

    #[test]
    fn ordered_gate_requires_order_and_both_gates_require_the_exact_set() {
        let mut data = blank();
        data.one[126] = 2.0;
        data.contacts[0] = 1.0;
        data.contacts[9] = 2.0;
        let mut rows = vec![0.; 1 + 9 * CONTACTS];
        rows[0] = 2.;
        rows[1] = 2.;
        rows[10] = 1.;
        assert!(compare_scene(&data, &rows, false).is_ok());
        assert!(compare_scene(&data, &rows, true).is_err());
        rows[10] = 2.;
        assert!(compare_scene(&data, &rows, false).is_err());
        rows[10] = 1.;
        rows[3] = f32::EPSILON;
        assert!(compare_scene(&data, &rows, false).is_err());
        assert!(compare_scene(&data, &rows[..1], false).is_err());
    }

    #[test]
    fn wrong_gap_and_missing_or_invented_contacts_fail_independently() -> Result<()> {
        let mut s = Stats::default();
        let point = [0., 0., -0.5, 0., 0., 0., 0., 0., 1.];
        let mut row = [0.; 14];
        s.check(0, &row, Some(&point))?;
        row[13] = 1.;
        row[12] = -0.50000006;
        row[5] = 1.;
        s.check(0, &row, Some(&point))?;
        s.check(0, &row, None)?;
        assert_eq!((s.missing, s.extra, s.different), (1, 1, 1));
        assert!(s.check(2, &row, Some(&point)).is_err());
        Ok(())
    }
}
