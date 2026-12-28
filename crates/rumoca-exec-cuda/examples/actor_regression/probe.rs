// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Interleaved, isolated timing of the products present in a training
//! graph. The probes do not read or mutate the policy or optimizer state.

mod ffi;
mod lt;
mod oracle;

use super::{
    Ptr, Result,
    blas::{BF16, BYTES, Blas, COMPUTE_32F, Destroy, Handle, Init, Matrix, check, geometry},
};
use ffi::Api;
use geometry::Geometry;
use lt::{Choice, Options};
use rumoca_exec_cuda::{CUstream, CudaDriver, CudaGraph, CudaGraphSection};
use std::{collections::BTreeMap, fs::File, io::Write, path::Path};

const ROUNDS: usize = 8;
const HEADER: &str = "shape\tuses\tm\tn\tk\ttranspose_a\ttranspose_b\tlt_version\tmajor\tminor\tsms\tl2_bytes\talgorithm\trank\ttile\tsplit\twaves\tworkspace\tmedian_ns\trounds_ns";

/// The offset reproduces any suballocation with less than 256-byte alignment.
struct Operand<'a> {
    device: &'a CudaDriver,
    allocation: Ptr,
    matrix: Matrix,
}

impl<'a> Operand<'a> {
    fn new(device: &'a CudaDriver, original: Matrix, alignment: u32) -> Result<Self> {
        let bytes = usize::try_from(2 * u64::from(original.rows) * u64::from(original.cols))?;
        let offset = if alignment == 256 {
            0
        } else {
            alignment as usize
        };
        let allocation =
            device.alloc_bytes(bytes.checked_add(offset).ok_or("allocation overflow")?)?;
        let matrix = Matrix {
            data: allocation + offset as u64,
            ..original
        };
        Ok(Self {
            device,
            allocation,
            matrix,
        })
    }

    fn fill(&self, left: bool) -> Result<()> {
        let payload = oracle::input(self.matrix, left)?;
        Ok(self.device.copy_bytes_h2d(self.matrix.data, &payload)?)
    }
}

impl Drop for Operand<'_> {
    fn drop(&mut self) {
        let _ = self.device.free(self.allocation);
    }
}

struct Bench<'d> {
    driver: &'d CudaDriver,
    blas: &'d Blas,
    options: Options<'d>,
    _storage: [Operand<'d>; 3],
    product: [Matrix; 3],
}

struct Trial<'a> {
    graph: CudaGraph<'a>,
    choice: Option<Choice>,
    rank: usize,
    samples: [u128; ROUNDS],
}

impl<'d> Bench<'d> {
    fn new(
        driver: &'d CudaDriver,
        blas: &'d Blas,
        api: &'d Api,
        original: [Matrix; 3],
    ) -> Result<Self> {
        let shape = Geometry::check(original)?;
        if original.iter().any(|m| m.storage.bytes() != 2) {
            return Err("the cancellation probe requires three BF16 matrices".into());
        }
        let make = |i: usize| Operand::new(driver, original[i], shape.alignments[i]);
        let storage = [make(0)?, make(1)?, make(2)?];
        storage[0].fill(true)?;
        storage[1].fill(false)?;
        let product = storage.each_ref().map(|buf| buf.matrix);
        if Geometry::check(product)? != shape {
            return Err("probe changed product geometry".into());
        }
        Ok(Self {
            driver,
            blas,
            options: Options::new(api, product)?,
            _storage: storage,
            product,
        })
    }

    fn trial(&self, choice: Option<Choice>, rank: usize) -> Result<Trial<'d>> {
        // SAFETY: one contraction, distinct and fully allocated operands.
        // The replay list is private and dropped before this bench's storage.
        let graph = unsafe {
            self.driver
                .build_graph_with_capture(&[CudaGraphSection::Capture], |_, stream| {
                    if let Some(algo) = choice {
                        self.options
                            .launch(stream, self.product, algo, self.blas.scratch)
                    } else {
                        self.blas.bind(stream)?;
                        let [a, b, c] = self.product;
                        self.blas.product(a, b, c)
                    }
                })?
        };
        Ok(Trial {
            graph,
            choice,
            rank,
            samples: [0; ROUNDS],
        })
    }

    fn compare(&self, trial: &Trial<'_>, out: &mut [u8]) -> Result<()> {
        let dst = self.product[2].data;
        out.fill(255);
        self.driver.copy_bytes_h2d(dst, out)?;
        let mut timer = self.driver.graph_timer()?;
        // SAFETY: the complete graph uses only this bench's live buffers.
        unsafe {
            timer.measure(&trial.graph, CUstream::null())?;
        }
        self.driver.copy_bytes_d2h(out, dst)?;
        Ok(())
    }

    fn measure(&self, parallel: bool, output: &mut impl Write, prefix: &str) -> Result<()> {
        let base = self.trial(None, 0)?;
        let reference = oracle::expected(self.product);
        let mut out = vec![0; reference.len()];
        self.compare(&base, &mut out)?;
        if out != reference {
            let i = reference
                .iter()
                .zip(&out)
                .position(|(a, b)| a != b)
                .unwrap()
                / 2;
            let value = |x: &[u8]| f32::from_le_bytes([0, 0, x[i * 2], x[i * 2 + 1]]);
            return Err(format!(
                "baseline lost the FP32 residual at {i}: got {}, expected {}",
                value(&out),
                value(&reference)
            )
            .into());
        }
        let mut data = Vec::from([base]);
        for (rank, option) in self.options.query(parallel)?.into_iter().enumerate() {
            let trial = self.trial(Some(option), rank + 1)?;
            self.compare(&trial, &mut out)?;
            if reference == out {
                data.push(trial);
            } else {
                eprintln!("excluded {} on the signed unit probe", option.label());
            }
        }
        rounds(self.driver, &mut data)?;
        for trial in data {
            trial.report(output, prefix)?;
        }
        Ok(())
    }
}

fn rounds(driver: &CudaDriver, data: &mut [Trial<'_>]) -> Result<()> {
    let mut timer = driver.graph_timer()?;
    let stream = CUstream::null();
    let n = data.len();
    for round in 0..ROUNDS {
        for i in 0..n {
            // Reverse each pair and rotate the start between pairs.
            let j = if round % 2 == 0 { i } else { n - i - 1 };
            let trial = &mut data[(j + round / 2) % n];
            // SAFETY: serial measurement on one stream, live inputs,
            // disjoint result and a private scratch region shared in order.
            trial.samples[round] = unsafe { timer.measure(&trial.graph, stream)? }.as_nanos();
        }
    }
    Ok(())
}

impl Trial<'_> {
    fn report(self, out: &mut impl Write, prefix: &str) -> Result<()> {
        let (id, tile, split, waves, bytes) = match self.choice {
            Some(c) => (c.label(), c.tile(), c.split(), c.waves, c.workspace),
            None => ("baseline".to_owned(), 0, 1, 0., 0),
        };
        let mut sorted = self.samples;
        sorted.sort();
        let ns = (sorted[ROUNDS / 2 - 1] + sorted[ROUNDS / 2]) as f64 * 0.5;
        let raw = self.samples.map(|n| n.to_string()).join(",");
        writeln!(
            out,
            "{prefix}\t{id}\t{}\t{tile}\t{split}\t{waves}\t{bytes}\t{ns}\t{raw}",
            self.rank
        )?;
        Ok(())
    }
}

pub(super) fn run(
    path: &Path,
    blas: &Blas,
    driver: &CudaDriver,
    products: &[([Matrix; 3], u32)],
    output: &Path,
    parallel: bool,
) -> Result<()> {
    let api = Api::open(path)?;
    let version = api.version;
    let (major, minor) = driver.compute_capability()?;
    let sms = driver.multiprocessor_count()?;
    let l2 = driver.l2_cache_bytes()?;
    let mut groups = BTreeMap::new();
    for &(product, count) in products {
        if count != 1 {
            return Err("isolated cuBLASLt probes require an unpartitioned product".into());
        }
        groups
            .entry(Geometry::check(product)?)
            .or_insert((product, 0u32))
            .1 += 1;
    }
    let mut file = File::create_new(output)?;
    writeln!(file, "{HEADER}")?;
    for (shape, (product, uses)) in groups {
        let Geometry {
            m,
            n,
            k,
            transpose_a: a,
            transpose_b: b,
            ..
        } = shape;
        let prefix = format!(
            "{}\t{uses}\t{m}\t{n}\t{k}\t{}\t{}\t{version}\t{major}\t{minor}\t{sms}\t{l2}",
            shape,
            u8::from(a),
            u8::from(b)
        );
        println!("product probe {} uses={uses}", shape);
        Bench::new(driver, blas, &api, product)?.measure(parallel, &mut file, &prefix)?;
    }
    Ok(())
}
