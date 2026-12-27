// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! GPU buffers for a batch of constrained steps and their implicit pullbacks.
//! Layout matches the Modelica-derived G1 step, with a separate warm start.
//! The implicit derivative is with respect to state and commands only.
pub(crate) mod replay;

use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::error::Error;

pub(crate) type Result<T> = std::result::Result<T, Box<dyn Error>>;
pub(crate) const NQ: usize = 36;
pub(crate) const NV: usize = 35;
pub(crate) const NU: usize = 29;
pub(crate) const STATE: usize = NQ + NV;
pub(crate) const DIFF: usize = STATE + NU;
pub(crate) const INPUT: usize = DIFF + NV + 4;
pub(crate) const OUTPUT: usize = STATE + NV + 3 + NV;

fn bytes(driver: &CudaDriver, module: CUmodule, port: &str) -> Result<usize> {
    let (p, length) = driver.module_global(module, &format!("G1Split_{port}_bytes"))?;
    if length != 4 {
        return Err("invalid workspace size header".into());
    }
    let mut bytes = [0; 4];
    driver.copy_bytes_d2h(&mut bytes, p)?;
    let size = u32::from_le_bytes(bytes) as usize;
    if !(4..=1 << 22).contains(&size) || !size.is_multiple_of(4) {
        return Err(format!("invalid {port} workspace {size}").into());
    }
    Ok(size)
}

#[derive(Clone, Copy)]
pub(crate) enum Rule {
    Exact,
    Walking,
}

pub(crate) struct Batch {
    pub(crate) next: Vec<f32>,
    pub(crate) gradient: Vec<f32>,
}

struct Storage {
    x: Ptr,
    seed: Ptr,
    system: Ptr,
    z: Ptr,
    dual: Ptr,
    grad: Ptr,
    status: Ptr,
}
impl Storage {
    fn new(driver: &CudaDriver, module: CUmodule, n: usize) -> Result<Self> {
        Ok(Self {
            x: driver.alloc::<f32>(n * INPUT)?,
            seed: driver.alloc::<f32>(n * STATE)?,
            system: driver.alloc_bytes(n * bytes(driver, module, "exchange")?)?,
            z: driver.alloc::<f32>(n * OUTPUT)?,
            dual: driver.alloc_bytes(n * bytes(driver, module, "dual")?)?,
            grad: driver.alloc::<f32>(n * DIFF)?,
            status: driver.alloc_bytes(n * 4)?,
        })
    }
    fn free(self, driver: &CudaDriver) -> Result<()> {
        for ptr in [
            self.x,
            self.seed,
            self.system,
            self.z,
            self.dual,
            self.grad,
            self.status,
        ] {
            driver.free(ptr)?;
        }
        Ok(())
    }

    fn graph<'a>(
        &self,
        driver: &'a CudaDriver,
        module: CUmodule,
        n: u32,
        rule: Rule,
    ) -> Result<rumoca_exec_cuda::CudaGraph<'a>> {
        let Self {
            x,
            seed,
            system,
            z,
            dual,
            grad,
            status,
        } = *self;
        let addresses = [
            ("system", vec![x, system, status]),
            ("step", vec![x, system, z, status]),
            ("dual", vec![x, system, z, seed, dual, grad, status]),
            ("gradient", vec![x, system, z, dual, grad, status]),
        ];
        let mut params: Vec<Vec<_>> = addresses
            .iter()
            .map(|(_, p)| p.iter().copied().map(Arg::Address).collect())
            .collect();
        params[3].push(Arg::Unsigned(u32::from(matches!(rule, Rule::Walking))));
        let previous = [0, 1, 2];
        let mut stages = Vec::new();
        for (i, (kernel, _)) in addresses.iter().enumerate() {
            stages.push(CudaKernelStage {
                function: driver.get_function(module, &format!("G1Split_{kernel}"))?,
                grid: [n, 1, 1],
                block: [32, 1, 1],
                shared_bytes: 0,
                arguments: &params[i],
                predecessors: &previous[i.saturating_sub(1)..i],
            });
        }
        // SAFETY: all stages access one allocation per port, with a single
        // block for each world. Every stage depends on its producer.
        Ok(unsafe { driver.build_kernel_graph(&stages)? })
    }

    fn read(&self, driver: &CudaDriver, n: usize) -> Result<Batch> {
        let mut status = vec![255; n * 4];
        driver.copy_bytes_d2h(&mut status, self.status)?;
        for (i, word) in status.as_chunks::<4>().0.iter().enumerate() {
            let code = u32::from_le_bytes(*word);
            if code != 0 {
                return Err(format!("world {i} failed in stage {code}").into());
            }
        }
        let mut next = vec![0.; n * OUTPUT];
        let mut gradient = vec![0.; n * DIFF];
        driver.copy_d2h(&mut next, self.z)?;
        driver.copy_d2h(&mut gradient, self.grad)?;
        if !next.iter().chain(&gradient).all(|x: &f32| x.is_finite()) {
            return Err("missing or nonfinite step output".into());
        }
        Ok(Batch { next, gradient })
    }
}

pub(crate) fn evaluate(
    driver: &CudaDriver,
    module: CUmodule,
    x: &[f32],
    seed: &[f32],
    rule: Rule,
) -> Result<Batch> {
    let n = x.len() / INPUT;
    if n == 0 || n * INPUT != x.len() || n * STATE != seed.len() || n > 1 << 20 {
        return Err("invalid step batch".into());
    }
    let buffers = Storage::new(driver, module, n)?;
    let graph = buffers.graph(driver, module, n.try_into()?, rule)?;
    driver.copy_h2d(buffers.x, x)?;
    driver.copy_h2d(buffers.seed, seed)?;
    let launch = || -> Result<Batch> {
        driver.copy_bytes_h2d(buffers.status, &vec![255; n * 4])?;
        driver.copy_h2d(buffers.z, &vec![f32::NAN; n * OUTPUT])?;
        driver.copy_h2d(buffers.grad, &vec![f32::NAN; n * DIFF])?;
        // SAFETY: module and all storage remain alive through the synchronous read.
        unsafe {
            graph.enqueue(CUstream::null())?;
        }
        buffers.read(driver, n)
    };
    let first = launch()?;
    let second = launch()?;
    let bits = |b: &Batch| {
        b.next
            .iter()
            .chain(&b.gradient)
            .map(|v| v.to_bits())
            .collect::<Vec<_>>()
    };
    if bits(&first) != bits(&second) {
        return Err("constrained step changed bits on replay".into());
    }
    drop(graph);
    buffers.free(driver)?;
    Ok(second)
}
