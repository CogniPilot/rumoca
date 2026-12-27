// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Device allocations and an independent check against the pinned G1 input corpus.

use super::{Args, INPUTS, INTERVAL, Result, STATE, check, download, nabla, read};
use libloading::Library;
use rumoca_exec_cuda::{CUdeviceptr, CUstream, CudaDriver, CudaGraph, StagePairBuffers};
use std::path::Path;

pub(super) struct Physics<'d> {
    // The graph must be destroyed before unloading any external kernels.
    graph: CudaGraph<'d>,
    _library: Option<Library>,
    pub(super) inputs: [CUdeviceptr; 6],
    pub(super) outputs: [CUdeviceptr; 4],
    pub(super) packed: bool,
    worlds: usize,
}

impl<'d> Physics<'d> {
    pub(super) fn new(driver: &'d CudaDriver, args: &Args) -> Result<Self> {
        let n = args.worlds as usize;
        let mut inputs = [0; 6];
        for (address, (_, width)) in inputs.iter_mut().zip(INPUTS) {
            *address = driver.alloc::<f32>(n * width)?;
        }
        if let Some(directory) = &args.rumoca {
            let producer = driver.load_cubin(&directory.join("control.cubin"))?;
            let consumer = driver.load_cubin(&directory.join("control.consumer.cubin"))?;
            let pair = driver.bind_stage_pair_modules(producer, consumer, "G1Split")?;
            let exchange = driver.alloc_bytes(pair.exchange_bytes(args.worlds, INTERVAL)?)?;
            let status = driver.alloc_bytes(n * 4)?;
            let states = (0..INTERVAL)
                .map(|_| driver.alloc::<f32>(n * STATE))
                .collect::<std::result::Result<Vec<_>, _>>()?;
            let buffers = StagePairBuffers {
                inputs: &inputs,
                exchange,
                status,
                states: &states,
            };
            // SAFETY: The six inputs use the packed G1 ABI. Each tick owns one
            // output and the driver owns all allocations through final sync.
            let graph = unsafe { pair.build(driver, args.worlds, &buffers)? };
            let last = states[INTERVAL - 1];
            Ok(Self {
                graph,
                _library: None,
                inputs,
                outputs: [last, last, last, status],
                packed: true,
                worlds: n,
            })
        } else {
            let outputs = [
                driver.alloc::<f32>(n * 36)?,
                driver.alloc::<f32>(n * 35)?,
                driver.alloc::<f32>(n * 35)?,
                driver.alloc_bytes(n * 4 * 4)?,
            ];
            let (graph, library) = nabla::capture(driver, args, &inputs, &outputs)?;
            Ok(Self {
                graph,
                _library: Some(library),
                inputs,
                outputs,
                packed: false,
                worlds: n,
            })
        }
    }

    pub(super) fn enqueue(&self) -> Result<()> {
        // SAFETY: The task keeps the bound buffers live and serializes every replay.
        unsafe {
            self.graph.enqueue(CUstream::null())?;
        }
        Ok(())
    }

    pub(super) fn read_state(&self, driver: &CudaDriver) -> Result<Vec<f32>> {
        let n = self.worlds;
        let mut info = vec![0u8; n * 4 * if self.packed { 1 } else { 4 }];
        driver.copy_bytes_d2h(&mut info, self.outputs[3])?;
        let counts = info
            .as_chunks::<4>()
            .0
            .iter()
            .copied()
            .map(i32::from_le_bytes)
            .collect::<Vec<_>>();
        if self.packed {
            if counts.iter().any(|&v| v != 0) {
                return Err("Rumoca forward reported failure".into());
            }
            return download(driver, self.outputs[0], n * STATE);
        }
        let mut packed = vec![0.0; n * STATE];
        for (w, (row, stats)) in packed
            .as_chunks_mut::<STATE>()
            .0
            .iter_mut()
            .zip(counts.as_chunks::<4>().0)
            .enumerate()
        {
            if stats[3] != 0 {
                return Err(format!("Nabla unsupported world {w}").into());
            }
            for (slot, &c) in row[106..].iter_mut().zip(stats) {
                *slot = c as f32;
            }
        }
        for (k, offset) in [0, 36, 71].into_iter().enumerate() {
            let width = INPUTS[k].1;
            let data = download(driver, self.outputs[k], n * width)?;
            for (row, src) in packed
                .as_chunks_mut::<STATE>()
                .0
                .iter_mut()
                .zip(data.chunks_exact(width))
            {
                row[offset..offset + width].copy_from_slice(src);
            }
        }
        Ok(packed)
    }

    pub(super) fn verify(&self, driver: &CudaDriver, case: &Path) -> Result<()> {
        for ((key, width), address) in INPUTS.into_iter().zip(self.inputs) {
            let values = read(&case.join(format!("{key}.bin")), self.worlds * width)?;
            driver.copy_h2d(address, &values)?;
        }
        self.enqueue()?;
        driver.synchronize()?;
        let ticks = read(&case.join("ticks.bin"), self.worlds * INTERVAL * 110)?;
        let expected = ticks
            .as_chunks::<{ INTERVAL * 110 }>()
            .0
            .iter()
            .flat_map(|row| &row[330..330 + STATE])
            .copied()
            .collect::<Vec<_>>();
        check(&self.read_state(driver)?, &expected)
    }

    pub(super) fn ground(&self, driver: &CudaDriver) -> Result<()> {
        driver.copy_h2d(self.inputs[4], &vec![1.0f32; self.worlds])?;
        driver.copy_h2d(self.inputs[5], &vec![0.0f32; self.worlds * 3])?;
        Ok(())
    }
}
