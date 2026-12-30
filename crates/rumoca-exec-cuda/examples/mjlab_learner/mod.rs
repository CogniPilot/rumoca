// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Verify 24-decision rollouts and time live PPO updates. The learner carries
//! its weights, rate and Adam moments through five epochs. Each RSL-RL
//! revision controls when observations update the two normalizers.

#![allow(unsafe_code)]

mod clip;
pub(crate) mod environment;
mod layout;
mod linear;
mod network;
mod normalization;
mod pollen;
mod projection;
mod rollout;
mod sampling;
pub(crate) mod train;
mod update_checks;
mod verify;

#[allow(
    unused_imports,
    reason = "The rollout runner imports the resident learner"
)]
pub(crate) use train::resident;

use environment::Environment;
use layout::Layout;
use linear::{Blas, Libraries, Linear};
use normalization::Normalizer;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraphSection};
use std::{
    error::Error,
    ffi::c_void,
    fs::{self, OpenOptions},
    io::Write,
    path::{Path, PathBuf},
    ptr,
    rc::Rc,
};
use verify::Checks;

type Result<T> = std::result::Result<T, Box<dyn Error>>;

const INPUTS: [u32; 4] = [32, 512, 256, 128];
pub(crate) const STEPS: usize = 24;
const MINIBATCHES: usize = 4;
const EPOCHS: usize = 5;
pub(crate) const MAX_LIVE_WORLDS: u32 = 8192;

struct Buffer<'a> {
    driver: &'a CudaDriver,
    data: CUdeviceptr,
    count: usize,
}

impl<'a> Buffer<'a> {
    fn matrix(driver: &'a CudaDriver, rows: u32, columns: u32) -> Result<Self> {
        let count = (rows as usize)
            .checked_mul(columns as usize)
            .ok_or("matrix size overflow")?;
        Ok(Self {
            driver,
            data: driver.alloc::<f32>(count)?,
            count,
        })
    }

    fn load(&self, dir: &Path, name: &str) -> Result<()> {
        let data = verify::load(dir, name, self.count)?;
        self.driver.copy_h2d(self.data, &data)?;
        Ok(())
    }

    fn record(&self, dir: &Path, name: &str, append: bool) -> Result<()> {
        let mut bytes = vec![0; self.count * 4];
        self.driver.copy_bytes_d2h(&mut bytes, self.data)?;
        let path = dir.join(format!("{name}.bin"));
        if append {
            OpenOptions::new()
                .append(true)
                .create(true)
                .open(path)?
                .write_all(&bytes)?;
        } else {
            fs::write(path, bytes)?;
        }
        Ok(())
    }

    fn verify(&self, dir: &Path, name: &str) -> Result<()> {
        let mut values = vec![0.0f32; self.count];
        self.driver.copy_d2h(&mut values, self.data)?;
        let expected = verify::load(dir, name, self.count)?;
        update_checks::check_tensor(&dir.join(format!("{name}.bin")), &values, &expected)
    }

    fn check(&self, dir: &Path, name: &str, checks: &mut Checks) -> Result<()> {
        let mut values = vec![0.0f32; self.count];
        self.driver.copy_d2h(&mut values, self.data)?;
        checks.compare(dir, name, &values)
    }
}

impl Drop for Buffer<'_> {
    fn drop(&mut self) {
        let _ = self.driver.free(self.data);
    }
}

fn launch(
    driver: &CudaDriver,
    kernel: CUfunction,
    stream: CUstream,
    grid: u32,
    block: u32,
    buffers: &[&Buffer<'_>],
    sizes: &[u32],
) -> Result<()> {
    let pointers: Vec<_> = buffers.iter().map(|b| b.data).collect();
    launch_addresses(driver, kernel, stream, grid, block, &pointers, sizes)
}

fn launch_addresses(
    driver: &CudaDriver,
    kernel: CUfunction,
    stream: CUstream,
    grid: u32,
    block: u32,
    pointers: &[CUdeviceptr],
    sizes: &[u32],
) -> Result<()> {
    let mut args: Vec<*mut c_void> = pointers
        .iter()
        .map(|p| ptr::from_ref(p).cast_mut().cast())
        .chain(sizes.iter().map(|n| ptr::from_ref(n).cast_mut().cast()))
        .collect();
    // CUDA snapshots the argument words on submission. The enclosing graph
    // borrows the backing tensors through the final synchronized read.
    unsafe {
        driver.enqueue_kernel(
            kernel,
            [grid, 1, 1],
            [block, 1, 1],
            stream,
            &mut args,
            "Modelica policy operator",
        )?;
    }
    Ok(())
}

struct Operators<'a> {
    driver: &'a CudaDriver,
    normalize: CUfunction,
    elu: CUfunction,
    bias: CUfunction,
    project: Option<CUfunction>,
}

impl<'a> Operators<'a> {
    fn new(driver: &'a CudaDriver, module: CUmodule, inputs: [u32; 4]) -> Result<Self> {
        let (ptr, bytes) = driver.module_global(module, "MlpWidthsV1")?;
        let mut widths = [0u8; size_of_val(&INPUTS)];
        if bytes != widths.len() {
            return Err("invalid Modelica policy layer count".into());
        }
        driver.copy_bytes_d2h(&mut widths, ptr)?;
        if widths != inputs.map(u32::to_le_bytes).as_flattened() {
            return Err("the compiled Modelica widths differ from the pinned network".into());
        }
        Ok(Self {
            driver,
            project: match driver.optional_global_u32(module, "MlpProjectionV1")? {
                Some(1) => Some(driver.get_function(module, "mlp_observation_projection")?),
                _ => None,
            },
            normalize: driver.get_function(module, "mlp_normalize")?,
            elu: driver.get_function(module, "mlp_elu")?,
            bias: driver.get_function(module, "mlp_broadcast_bias")?,
        })
    }

    fn pointwise(
        &self,
        kernel: CUfunction,
        stream: CUstream,
        inputs: &[&Buffer<'_>],
        out: &Buffer<'_>,
    ) -> Result<()> {
        let count = u32::try_from(out.count)?;
        let mut buffers = inputs.to_vec();
        buffers.push(out);
        launch(
            self.driver,
            kernel,
            stream,
            count.div_ceil(128),
            128,
            &buffers,
            &[count],
        )
    }
}

struct Layer<'a> {
    weight: Rc<Buffer<'a>>,
    bias: Rc<Buffer<'a>>,
    affine: Buffer<'a>,
    activation: Option<Buffer<'a>>,
}

struct Pass<'a> {
    widths: [u32; 4],
    observations: Buffer<'a>,
    normalizer: Rc<Normalizer<'a>>,
    normalized: Buffer<'a>,
    layers: Vec<Layer<'a>>,
    rows: u32,
}

impl<'a> Pass<'a> {
    fn with_inputs(
        driver: &'a CudaDriver,
        rows: u32,
        widths: [u32; 4],
        outputs: u32,
    ) -> Result<Self> {
        let buffer = |n, width| Buffer::matrix(driver, n, width);
        let mut layers = Vec::new();
        for (index, &inputs) in widths.iter().enumerate() {
            let hidden = widths.get(index + 1);
            let width = hidden.copied().unwrap_or(outputs);
            layers.push(Layer {
                weight: Rc::new(buffer(width, inputs)?),
                bias: Rc::new(buffer(1, width)?),
                affine: buffer(rows, width)?,
                activation: hidden.map(|&n| buffer(rows, n)).transpose()?,
            });
        }
        Ok(Self {
            widths,
            observations: buffer(rows, widths[0])?,
            normalizer: Rc::new(Normalizer::initial(driver, widths[0])?),
            normalized: buffer(rows, widths[0])?,
            layers,
            rows,
        })
    }

    fn load_weights(&self, dir: &Path) -> Result<()> {
        for (index, layer) in self.layers.iter().enumerate() {
            layer.weight.load(dir, &format!("w{index}"))?;
            layer.bias.load(dir, &format!("b{index}"))?;
        }
        Ok(())
    }

    // The batch changes shape after bootstrap. Keep the initial parameters and
    // first-update normalization state in their original device allocations.
    fn with_rows(&self, rows: u32) -> Result<Self> {
        let driver = self.observations.driver;
        let mut layers = Vec::with_capacity(self.layers.len());
        for layer in &self.layers {
            let width = layer.bias.count.try_into()?;
            layers.push(Layer {
                weight: Rc::clone(&layer.weight),
                bias: Rc::clone(&layer.bias),
                affine: Buffer::matrix(driver, rows, width)?,
                activation: layer
                    .activation
                    .as_ref()
                    .map(|_| Buffer::matrix(driver, rows, width))
                    .transpose()?,
            });
        }
        Ok(Self {
            widths: self.widths,
            observations: Buffer::matrix(driver, rows, self.widths[0])?,
            normalizer: Rc::clone(&self.normalizer),
            normalized: Buffer::matrix(driver, rows, self.widths[0])?,
            layers,
            rows,
        })
    }

    fn linear(&self, index: usize) -> Result<Linear> {
        let layer = &self.layers[index];
        let x = if index == 0 {
            &self.normalized
        } else {
            self.layers[index - 1]
                .activation
                .as_ref()
                .ok_or("missing hidden activation")?
        };
        Ok(Linear {
            rows: self.rows,
            inputs: self.widths[index],
            outputs: layer.bias.count.try_into()?,
            weight: layer.weight.data,
            bias: layer.bias.data,
            input: x.data,
            output: layer.affine.data,
        })
    }

    fn forward(&self, ops: &Operators<'_>, blas: &Blas<'_>, stream: CUstream) -> Result<()> {
        ops.pointwise(
            ops.normalize,
            stream,
            &[
                &self.observations,
                &self.normalizer.mean,
                &self.normalizer.deviation,
            ],
            &self.normalized,
        )?;
        for (index, layer) in self.layers.iter().enumerate() {
            let op = self.linear(index)?;
            if op.outputs == 1 {
                ops.pointwise(ops.bias, stream, &[&layer.bias], &layer.affine)?;
            }
            let projection = match (index, ops.project, &layer.activation) {
                (0, Some(kernel), Some(y)) => Some(projection::Projection {
                    driver: ops.driver,
                    kernel,
                    activation: y.data,
                }),
                _ => None,
            };
            // Each descriptor uses the extents allocated together in Pass::with_inputs.
            // The affine, optional activation and workspace use this stream.
            if unsafe { blas.affine(op, stream, projection)? } {
                continue;
            }
            if let Some(y) = &layer.activation {
                ops.pointwise(ops.elu, stream, &[&layer.affine], y)?;
            }
        }
        Ok(())
    }

    fn check(&self, dir: &Path, checks: &mut Checks) -> Result<()> {
        self.normalizer.mean.verify(dir, "mean")?;
        self.normalizer.deviation.verify(dir, "std")?;
        self.normalized.check(dir, "normalized", checks)?;
        for (index, layer) in self.layers.iter().enumerate() {
            layer.affine.check(dir, &format!("affine{index}"), checks)?;
            if let Some(y) = &layer.activation {
                y.check(dir, &format!("elu{index}"), checks)?;
            }
        }
        Ok(())
    }
}

fn world_count(
    captured: usize,
    samples: Option<u32>,
    updates: Option<u32>,
    live_worlds: Option<u32>,
) -> Result<usize> {
    let Some(n) = live_worlds else {
        return Ok(captured);
    };
    if !(1..=MAX_LIVE_WORLDS).contains(&n)
        || samples.unwrap_or_default() == 0
        || updates.unwrap_or_default() == 0
    {
        return Err("live worlds require 1..8192 worlds and timed updates".into());
    }
    Ok(n as usize)
}

fn check_scalar_rows(worlds: usize, minimum: Option<u32>) -> Result<()> {
    let rows = worlds * STEPS / MINIBATCHES;
    // Older scalar bias and metric kernels read at least 16 entries.
    let required = minimum.unwrap_or(16);
    if required == 0 || rows < required as usize {
        return Err(format!(
            "rebuild mlp_gradient.cubin for {rows} PPO rows per minibatch (module requires {required})"
        ).into());
    }
    Ok(())
}

#[derive(Default)]
pub(crate) struct Comparison<'a> {
    pub(crate) witness: Option<&'a Path>,
    pub(crate) record_live: Option<&'a Path>,
    pub(crate) stream_seed: Option<u32>,
}

pub(crate) fn recording_path(base: &Path, atomic: bool) -> PathBuf {
    base.join(if atomic {
        "nondeterministic"
    } else {
        "deterministic"
    })
}

pub(crate) fn run(
    driver: &CudaDriver,
    paths: &[PathBuf],
    environment: Option<&mut dyn Environment>,
    samples: Option<u32>,
    (updates, live_worlds): (Option<u32>, Option<u32>),
    Comparison {
        witness,
        record_live,
        stream_seed,
    }: Comparison<'_>,
    atomic: bool,
) -> Result<()> {
    let [build, capture, library] = paths else {
        return Err("expected generated modules, MJLab capture and cuBLASLt library".into());
    };
    let worlds = world_count(verify::worlds(capture)?, samples, updates, live_worlds)?;
    let seed_only = live_worlds.is_some();
    if stream_seed.is_some() && (!seed_only || witness.is_some()) {
        return Err(
            "an independent sampling seed requires live worlds without a replay witness".into(),
        );
    }
    if record_live.is_some()
        && !(seed_only && samples == Some(1) && (witness.is_some() || stream_seed.is_some()))
    {
        return Err("live recording needs a seed or witness, live worlds and one sample".into());
    }
    let libraries = Libraries::open(library)?;
    let scratch = Buffer::matrix(
        driver,
        1,
        (linear::WORKSPACE / size_of::<f32>()).try_into()?,
    )?;
    let blas = Blas::new(&libraries, scratch.data)?;
    let layout = Layout::capture(capture)?;
    let forwards_only = verify::is_pollen(capture)?;
    if forwards_only || layout.per_step() {
        if environment.is_some()
            || samples.is_some()
            || updates.is_some()
            || witness.is_some()
            || atomic
        {
            return Err("split observation captures require standalone verification".into());
        }
        if forwards_only {
            return pollen::verify(driver, &blas, build, capture, worlds);
        }
    }
    let (ops, critic) = layout.operators(driver, build)?;
    let networks = [&ops, critic.as_ref().unwrap_or(&ops)];
    let modules = [
        driver.load_cubin(&build.join("gradient/mlp_gradient.cubin"))?,
        driver.load_cubin(&build.join("schedule/mlp_schedule.cubin"))?,
        driver.load_cubin(&build.join("returns/mlp_returns.cubin"))?,
    ];
    layout.check(driver, modules)?;
    check_scalar_rows(
        worlds,
        driver.optional_global_u32(modules[0], "MlpScalarMinimumRows")?,
    )?;
    let Some(samples) = samples else {
        if atomic {
            return Err("atomic runs require a timed replay".into());
        }
        return train::verify_update(
            networks,
            &blas,
            modules,
            capture,
            worlds,
            layout,
            environment,
        );
    };
    let task = environment.ok_or("timing requires live GPU physics")?;
    if seed_only {
        println!("Live PPO: {worlds} worlds from initial network weights");
    } else if !atomic {
        train::verify_update(
            networks,
            &blas,
            modules,
            capture,
            worlds,
            layout,
            Some(task),
        )?;
        task.audit(false)?;
    }
    let timing = train::Timing {
        samples,
        atomic,
        worlds,
        record_live: record_live.map(|base| recording_path(base, atomic)),
        sampling: updates
            .map(|n| {
                sampling::Sampler::new(driver, build, n, worlds, witness, seed_only, stream_seed)
            })
            .transpose()?,
    };
    timing.run(&ops, &blas, modules, capture, task)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scalar_sums_must_fit_one_minibatch_including_the_last_metric() {
        for worlds in [1, 2, 3, 4, 32, 256, 8192] {
            assert!(check_scalar_rows(worlds, Some(1)).is_ok());
            assert_eq!(check_scalar_rows(worlds, None).is_ok(), worlds >= 3);
        }
        assert!(check_scalar_rows(1, Some(6)).is_ok());
        assert!(check_scalar_rows(1, Some(7)).is_err());
        assert!(check_scalar_rows(1, Some(0)).is_err());
    }

    #[test]
    fn live_dimensions_are_explicit_and_timing_only() {
        assert_eq!(world_count(32, None, None, None).unwrap(), 32);
        assert_eq!(world_count(32, Some(1), Some(2), Some(1)).unwrap(), 1);
        assert!(world_count(32, Some(1), Some(2), Some(0)).is_err());
        let live = Some(8192);
        let count = world_count(32, Some(1), Some(1), live).unwrap();
        assert_eq!(count * STEPS, 196_608);
        assert_eq!(count * STEPS / MINIBATCHES, 49_152);
        assert!(world_count(32, None, Some(1), live).is_err());
        assert!(world_count(32, Some(1), None, live).is_err());
        assert!(world_count(32, Some(1), Some(1), Some(8193)).is_err());
    }
}
