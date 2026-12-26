// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare generated GPU inference with every forward pass of an MJLab update.
//! Capture four graphs (actor/critic, rollout/minibatch) once and replay the
//! changing model parameters. References are only read after the forward pass.

#![allow(unsafe_code)]

mod linear;
mod verify;

use linear::{Blas, Libraries, Linear};
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraphSection};
use std::{
    error::Error,
    ffi::c_void,
    path::{Path, PathBuf},
    ptr,
};
use verify::Checks;

type Result<T> = std::result::Result<T, Box<dyn Error>>;

const INPUTS: [u32; 4] = [32, 512, 256, 128];
const STEPS: usize = 24;
const MINIBATCHES: usize = 4;
const EPOCHS: usize = 5;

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

struct Operators<'a> {
    driver: &'a CudaDriver,
    normalize: CUfunction,
    elu: CUfunction,
    bias: CUfunction,
}

impl<'a> Operators<'a> {
    fn new(driver: &'a CudaDriver, module: CUmodule) -> Result<Self> {
        let (ptr, bytes) = driver.module_global(module, "MlpWidthsV1")?;
        let mut widths = [0u8; size_of_val(&INPUTS)];
        if bytes != widths.len() {
            return Err("invalid Modelica policy layer count".into());
        }
        driver.copy_bytes_d2h(&mut widths, ptr)?;
        if widths != INPUTS.map(u32::to_le_bytes).as_flattened() {
            return Err("the compiled Modelica widths differ from the pinned network".into());
        }
        Ok(Self {
            driver,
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
        let mut args: Vec<*mut c_void> = inputs
            .iter()
            .map(|b| ptr::from_ref(&b.data).cast_mut().cast())
            .collect();
        args.push(ptr::from_ref(&out.data).cast_mut().cast());
        args.push(ptr::from_ref(&count).cast_mut().cast());
        // The generated pointwise ABI ends with a destination and u32 length.
        // All argument words live through capture and their buffers through replay.
        unsafe {
            self.driver.enqueue_kernel(
                kernel,
                [count.div_ceil(128), 1, 1],
                [128, 1, 1],
                stream,
                &mut args,
                "Modelica policy operator",
            )?;
        }
        Ok(())
    }
}

struct Layer<'a> {
    weight: Buffer<'a>,
    bias: Buffer<'a>,
    affine: Buffer<'a>,
    activation: Option<Buffer<'a>>,
}

struct Pass<'a> {
    observations: Buffer<'a>,
    mean: Buffer<'a>,
    deviation: Buffer<'a>,
    normalized: Buffer<'a>,
    layers: Vec<Layer<'a>>,
    rows: u32,
}

impl<'a> Pass<'a> {
    fn new(driver: &'a CudaDriver, rows: u32, outputs: u32) -> Result<Self> {
        let buffer = |n, width| Buffer::matrix(driver, n, width);
        let mut layers = Vec::new();
        for (index, &inputs) in INPUTS.iter().enumerate() {
            let hidden = INPUTS.get(index + 1);
            let width = hidden.copied().unwrap_or(outputs);
            layers.push(Layer {
                weight: buffer(width, inputs)?,
                bias: buffer(1, width)?,
                affine: buffer(rows, width)?,
                activation: hidden.map(|&n| buffer(rows, n)).transpose()?,
            });
        }
        Ok(Self {
            observations: buffer(rows, INPUTS[0])?,
            mean: buffer(1, INPUTS[0])?,
            deviation: buffer(1, INPUTS[0])?,
            normalized: buffer(rows, INPUTS[0])?,
            layers,
            rows,
        })
    }

    fn load(&self, dir: &Path) -> Result<()> {
        self.observations.load(dir, "input")?;
        self.mean.load(dir, "mean")?;
        self.deviation.load(dir, "std")?;
        for (index, layer) in self.layers.iter().enumerate() {
            layer.weight.load(dir, &format!("w{index}"))?;
            layer.bias.load(dir, &format!("b{index}"))?;
        }
        Ok(())
    }

    fn forward(&self, ops: &Operators<'_>, blas: &Blas<'_>, stream: CUstream) -> Result<()> {
        ops.pointwise(
            ops.normalize,
            stream,
            &[&self.observations, &self.mean, &self.deviation],
            &self.normalized,
        )?;
        let mut x = &self.normalized;
        for (index, layer) in self.layers.iter().enumerate() {
            let op = Linear {
                rows: self.rows,
                inputs: INPUTS[index],
                outputs: layer.bias.count.try_into()?,
                weight: layer.weight.data,
                bias: layer.bias.data,
                input: x.data,
                output: layer.affine.data,
            };
            if op.outputs == 1 {
                ops.pointwise(ops.bias, stream, &[&layer.bias], &layer.affine)?;
            }
            // Each descriptor uses the extents allocated together in Pass::new.
            // All operations on the shared library workspace use this stream.
            unsafe {
                blas.affine(op, stream)?;
            }
            if let Some(y) = &layer.activation {
                ops.pointwise(ops.elu, stream, &[&layer.affine], y)?;
                x = y;
            }
        }
        Ok(())
    }

    fn check(&self, dir: &Path, checks: &mut Checks) -> Result<()> {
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

fn replay(
    ops: &Operators<'_>,
    blas: &Blas<'_>,
    dir: &Path,
    worlds: usize,
    outputs: u32,
    checks: &mut Checks,
) -> Result<()> {
    let driver = ops.driver;
    let rollout = STEPS + usize::from(outputs == 1);
    let minibatch = worlds * STEPS / MINIBATCHES;
    for (rows, calls) in [
        (worlds, 0..rollout),
        (minibatch, rollout..rollout + EPOCHS * MINIBATCHES),
    ] {
        let pass = Pass::new(driver, rows.try_into()?, outputs)?;
        // The graph holds only these device pointers and the loaded module.
        // Synchronize each call before reading any intermediate or reusing it.
        let graph = unsafe {
            driver.build_graph_with_capture(&[CudaGraphSection::Capture], |_, stream| {
                pass.forward(ops, blas, stream)
            })?
        };
        for call in calls {
            let input = dir.join(format!("{call:03}"));
            pass.load(&input)?;
            unsafe {
                graph.enqueue(CUstream::null())?;
            }
            driver.synchronize()?;
            pass.check(&input, checks)?;
        }
    }
    Ok(())
}

fn main() -> Result<()> {
    let [module, capture, library]: [PathBuf; 3] = std::env::args_os()
        .skip(1)
        .map(PathBuf::from)
        .collect::<Vec<_>>()
        .try_into()
        .map_err(|_| "expected generated module, MJLab capture and cuBLASLt library")?;
    let worlds = verify::worlds(&capture)?;
    let driver = CudaDriver::new()?;
    let ops = Operators::new(&driver, driver.load_cubin(&module)?)?;
    let libraries = Libraries::open(&library)?;
    let scratch = Buffer::matrix(
        &driver,
        1,
        (linear::WORKSPACE / size_of::<f32>()).try_into()?,
    )?;
    let blas = Blas::new(&libraries, scratch.data)?;
    let mut exact = true;
    for (name, outputs) in [("actor", 29), ("critic", 1)] {
        let mut checks = Checks::default();
        replay(
            &ops,
            &blas,
            &capture.join(name),
            worlds,
            outputs,
            &mut checks,
        )?;
        println!(
            "{name}, {worlds} rollout rows and {} minibatch rows",
            worlds * STEPS / MINIBATCHES
        );
        if let Err(error) = checks.finish(worlds, outputs) {
            eprintln!("{name}: {error}");
            exact = false;
        }
    }
    if !exact {
        return Err("MLP forward parity failed".into());
    }
    Ok(())
}
