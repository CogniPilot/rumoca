// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checked FFI for the common host and CUDA deployment.
#![allow(unsafe_code)]

use crate::Result;
use clap::ValueEnum;
use libloading::Library;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUstream, CudaDriver};
use std::{path::Path, ptr};

pub(super) const WARP: u32 = 32;
pub(crate) const JOINTS: usize = 14;
pub(crate) const V: usize = JOINTS + 6;
pub(crate) const Q: usize = V + 1;
pub(crate) const OBS: usize = 9 + 3 * JOINTS;
pub(crate) const SEED: usize = Q + 3 * V + 2 + JOINTS;
pub(crate) const STATE: usize = SEED + V;
// Input order is state, raw action, command, next cotangent, obs cotangent, reward cotangent.
pub(crate) const COMMAND: usize = STATE + JOINTS;
pub(crate) const LOAD: usize = COMMAND + 3;
pub(super) const INPUT: usize = LOAD + SEED + OBS + 1;
// Output is next state, obs, reward, fall flag, action, ctrl, state and raw gradients, status.
pub(crate) const SCORE: usize = STATE + OBS;
pub(crate) const ACTION: usize = SCORE + 2;
pub(crate) const BAR: usize = ACTION + 2 * JOINTS;
pub(crate) const RAW_BAR: usize = BAR + SEED;
pub(super) const OUTPUT: usize = RAW_BAR + JOINTS + 1;
pub(crate) type Input = [f32; INPUT];
pub(crate) type Output = [f32; OUTPUT];
pub(crate) type State = [f32; STATE];

#[derive(Copy, Clone, ValueEnum, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum Device {
    Cpu,
    Cuda,
}

#[derive(Copy, Clone)]
#[repr(i32)]
pub(crate) enum Mode {
    Initial,
    Observe,
    Forward,
    Pullback,
}

pub(crate) fn input(x: &[f32], raw: &[f32], command: &[f32]) -> Input {
    let mut data = [0.; INPUT];
    data[..STATE].copy_from_slice(x);
    data[STATE..COMMAND].copy_from_slice(raw);
    data[COMMAND..LOAD].copy_from_slice(command);
    data
}

type HostWalk = unsafe extern "C" fn(i32, *const f32, *mut f32, i32, i32, i32) -> i32;

struct Gpu {
    driver: CudaDriver,
    function: CUfunction,
    space: Option<(CUdeviceptr, CUdeviceptr, usize)>,
}

impl Gpu {
    fn reserve(&mut self, n: usize) -> Result<(CUdeviceptr, CUdeviceptr)> {
        if let Some((x, y, capacity)) = self.space.take() {
            if capacity >= n {
                self.space = Some((x, y, capacity));
                return Ok((x, y));
            }
            self.driver.free(x)?;
            self.driver.free(y)?;
        }
        let x = self.driver.alloc::<f32>(n * INPUT)?;
        let y = self.driver.alloc::<f32>(n * OUTPUT)?;
        self.space = Some((x, y, n));
        Ok((x, y))
    }

    fn launch(&mut self, mode: i32, x: &[Input], out: &mut [Output], rows: i32) -> Result<()> {
        let (input, output) = self.reserve(x.len())?;
        self.driver.copy_h2d(input, x.as_flattened())?;
        enqueue_walk(&self.driver, self.function, mode, input, output, rows)?;
        self.driver.copy_d2h(out.as_flattened_mut(), output)?;
        Ok(())
    }
}

pub(super) fn enqueue_walk(
    driver: &CudaDriver,
    function: CUfunction,
    mut mode: i32,
    mut input: CUdeviceptr,
    mut output: CUdeviceptr,
    mut rows: i32,
) -> Result<()> {
    let (mut source, mut target) = (INPUT as i32, OUTPUT as i32);
    let mut args = [
        ptr::from_mut(&mut mode).cast(),
        ptr::from_mut(&mut input).cast(),
        ptr::from_mut(&mut output).cast(),
        ptr::from_mut(&mut rows).cast(),
        ptr::from_mut(&mut source).cast(),
        ptr::from_mut(&mut target).cast(),
    ];
    // SAFETY: walk.cu takes these six scalar arguments in order. The kernel
    // validates both record widths before using the row-sized allocations.
    unsafe {
        driver.enqueue_kernel(
            function,
            [rows as u32, 1, 1],
            [WARP, 1, 1],
            CUstream::null(),
            &mut args,
            "BAM control",
        )?;
    }

    Ok(())
}

enum Backend {
    Cpu { _image: Library, invoke: HostWalk },
    Cuda(Box<Gpu>),
}

pub(crate) struct Walker(Backend);

impl Walker {
    pub(crate) fn open(bundle: &Path, device: Device) -> Result<Self> {
        match device {
            Device::Cpu => {
                // SAFETY: --bundle identifies a trusted local build of walk.cu.
                // The owning library remains loaded for the lifetime of invoke.
                let (image, invoke) = unsafe {
                    let image = Library::new(bundle.join("walk.so"))?;
                    let invoke = *image.get::<HostWalk>(b"walk")?;
                    (image, invoke)
                };
                Ok(Self(Backend::Cpu {
                    _image: image,
                    invoke,
                }))
            }
            Device::Cuda => {
                let driver = CudaDriver::new()?;
                let image = driver.load_cubin(&bundle.join("walk.cubin"))?;
                let function = driver.get_function(image, "walk_warp")?;
                Ok(Self(Backend::Cuda(Box::new(Gpu {
                    driver,
                    function,
                    space: None,
                }))))
            }
        }
    }

    pub(crate) fn initial(&mut self) -> Result<State> {
        let start = self.run(Mode::Initial, &[[0.; INPUT]])?;
        Ok(start[0][..STATE].try_into()?)
    }

    pub(crate) fn run(&mut self, mode: Mode, rows: &[Input]) -> Result<Vec<Output>> {
        if rows.is_empty() || rows.len() > i32::MAX as usize / OUTPUT.max(INPUT) {
            return Err("empty or unaddressable world batch".into());
        }
        if !rows.as_flattened().iter().all(|x| x.is_finite()) {
            return Err("nonfinite world input".into());
        }
        let count = i32::try_from(rows.len())?;
        let mut out = vec![[0.; OUTPUT]; rows.len()];
        match &mut self.0 {
            Backend::Cpu { invoke, .. } => {
                // SAFETY: the slices span count records of the explicitly checked
                // widths. walk copies each row into aligned C++ object storage.
                let status = unsafe {
                    invoke(
                        mode as i32,
                        rows.as_flattened().as_ptr(),
                        out.as_flattened_mut().as_mut_ptr(),
                        count,
                        INPUT as i32,
                        OUTPUT as i32,
                    )
                };
                if status != 0 {
                    return Err(format!("control ABI mismatch ({status})").into());
                }
            }
            Backend::Cuda(gpu) => gpu.launch(mode as i32, rows, &mut out, count)?,
        }
        for (i, row) in out.iter().enumerate() {
            if row[OUTPUT - 1] != 0. || !row.iter().all(|x| x.is_finite()) {
                return Err(format!("bad world {i}, operator status {}", row[OUTPUT - 1]).into());
            }
        }
        Ok(out)
    }
}
