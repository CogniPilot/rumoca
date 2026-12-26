// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Counter launch ABI adapted from NVIDIA Warp 1.20.1, deterministic.h.
// Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES. All rights reserved.

//! Deterministic reservations for the row IDs consumed by incremental Newton.

use crate::{
    Arg, CUdeviceptr, CUstream, CudaDriver, CudaGraphStage, CudaKernelStage, Result,
    warp_abi::contiguous,
};
use libloading::Library;
use rumoca_exec_cuda::CudaError;
use std::{ffi::c_void, path::Path};

const RECORDS_PER_THREAD: usize = 2;

#[repr(C)]
#[derive(Clone, Copy)]
struct Radix {
    keys: [CUdeviceptr; 2],
    indices: [CUdeviceptr; 2],
    count: u32,
    selector: u32,
}

#[repr(C)]
#[derive(Clone, Copy)]
struct Counters {
    keys: CUdeviceptr,
    indices: CUdeviceptr,
    values: CUdeviceptr,
    bases: CUdeviceptr,
    states: CUdeviceptr,
    inclusive: CUdeviceptr,
    prefixes: CUdeviceptr,
    totals: CUdeviceptr,
    worlds: i32,
    records: i32,
}

// Match RumocaRadixBuffers and RumocaCounterBuffers in the standalone C headers.
const _: () = assert!(size_of::<Radix>() == 40 && size_of::<Counters>() == 72);

type Stream = *mut c_void;
type Index = unsafe extern "C" fn(CUdeviceptr, i32, Stream) -> i32;
type Sort = unsafe extern "C" fn(CUdeviceptr, *mut usize, *mut Radix, Stream) -> i32;
type Stage = unsafe extern "C" fn(*const Counters, Stream) -> i32;
type Scan = unsafe extern "C" fn(CUdeviceptr, *mut usize, *const Counters, Stream) -> i32;
type Validate =
    unsafe extern "C" fn(CUdeviceptr, CUdeviceptr, i32, CUdeviceptr, i32, Stream) -> i32;
type Writeback =
    unsafe extern "C" fn(CUdeviceptr, i32, CUdeviceptr, CUdeviceptr, i32, Stream) -> i32;

pub(crate) struct Prefix {
    radix: Radix,
    counters: Counters,
    cursors: [CUdeviceptr; 2],
    destinations: CUdeviceptr,
    slots: CUdeviceptr,
    count: CUdeviceptr,
    quadratic: CUdeviceptr,
    fault: CUdeviceptr,
    threads: i32,
    sort_storage: (CUdeviceptr, usize),
    scan_storage: (CUdeviceptr, usize),
    sort: Library,
    counter: Library,
}

impl Prefix {
    pub(crate) fn prepare(
        device: &CudaDriver,
        radix: &Path,
        counter: &Path,
        worlds: usize,
        rows: usize,
        quadratic: CUdeviceptr,
    ) -> Result<Self> {
        let threads = worlds
            .checked_mul(rows)
            .ok_or("row thread count overflow")?;
        let capacity = threads
            .checked_mul(RECORDS_PER_THREAD)
            .ok_or("row record count overflow")?;
        if capacity == 0 || quadratic == 0 {
            return Err("row counters require a nonempty domain and target".into());
        }
        let records = i32::try_from(capacity)?;
        let bytes = |n: usize, size: usize| -> Result<CUdeviceptr> {
            Ok(device.alloc_bytes(
                n.checked_mul(size)
                    .ok_or("row counter allocation overflow")?,
            )?)
        };
        let words = |n| bytes(n, size_of::<i32>());
        let pairs = || bytes(capacity, size_of::<u64>());
        let mut buffers = Radix {
            keys: [pairs()?, pairs()?],
            indices: [words(capacity)?, words(capacity)?],
            count: records as u32,
            selector: 0,
        };
        let counters = Counters {
            keys: buffers.keys[0],
            indices: buffers.indices[0],
            values: words(capacity)?,
            bases: words(worlds)?,
            states: pairs()?,
            inclusive: pairs()?,
            prefixes: words(capacity)?,
            totals: words(worlds)?,
            worlds: i32::try_from(worlds)?,
            records,
        };
        let fault = words(1)?;
        device.copy_bytes_h2d(fault, &0_i32.to_le_bytes())?;
        // Keep the generated libraries loaded for the lifetime of the captured graph.
        let sort = unsafe { Library::new(radix.join("librumoca_radix.so"))? };
        let counter = unsafe { Library::new(counter.join("librumoca_counter.so"))? };
        let (sort_bytes, scan_bytes) = device.in_context(|| -> Result<_> {
            let stream = CUstream::null().as_raw();
            let radix = unsafe { sort.get::<Sort>(b"rumoca_sort_indices\0")? };
            let scan = unsafe { counter.get::<Scan>(b"rumoca_counter_scan\0")? };
            let (mut sort_bytes, mut scan_bytes) = (0, 0);
            check(
                unsafe { radix(0, &mut sort_bytes, &mut buffers, stream) },
                "query radix",
            )?;
            check(
                unsafe { scan(0, &mut scan_bytes, &counters, stream) },
                "query prefix scan",
            )?;
            Ok((sort_bytes, scan_bytes))
        })?;
        Ok(Self {
            radix: buffers,
            counters,
            cursors: [words(threads)?, words(threads)?],
            destinations: words(capacity)?,
            slots: words(capacity)?,
            count: words(1)?,
            quadratic,
            fault,
            threads: i32::try_from(threads)?,
            sort_storage: (device.alloc_bytes(sort_bytes.max(1))?, sort_bytes),
            scan_storage: (device.alloc_bytes(scan_bytes.max(1))?, scan_bytes),
            sort,
            counter,
        })
    }

    fn arguments(&self, phase: usize) -> [Arg; 9] {
        let c = self.counters;
        let Arg::Aggregate(target) = contiguous(self.quadratic, 4, &[c.worlds as usize]) else {
            unreachable!("array arguments use by-value descriptors")
        };
        let mut descriptor = [0_u64; 16];
        descriptor[..8].copy_from_slice(&[
            c.keys,
            c.values,
            self.destinations,
            c.prefixes,
            self.slots,
            self.cursors[phase],
            self.count,
            c.records as u64 | ((RECORDS_PER_THREAD as u64) << 32),
        ]);
        descriptor[8..15].copy_from_slice(&target);
        descriptor[15] = c.worlds as u64;
        // The five inactive adjoint scatters still occupy kernel parameter slots.
        let empty = || Arg::Aggregate(Box::new([0; 4]));
        [
            Arg::Unsigned(phase as u32),
            Arg::Unsigned(0),
            Arg::Address(self.fault),
            Arg::Aggregate(Box::new(descriptor)),
            empty(),
            empty(),
            empty(),
            empty(),
            empty(),
        ]
    }

    fn reset_stages(&self) -> [CudaGraphStage<'static>; 6] {
        // Preserve the first fault across iterations until the host checks the rollout.
        let bytes = self.counters.records as usize * size_of::<i32>();
        let cursor_bytes = self.threads as usize * size_of::<i32>();
        let fill = |destination, byte, bytes| CudaGraphStage::Fill {
            destination,
            byte,
            bytes,
            predecessors: &[],
        };
        [
            fill(self.count, 0, 4),
            fill(self.cursors[0], 0, cursor_bytes),
            fill(self.cursors[1], 0, cursor_bytes),
            fill(self.slots, 0xff, bytes),
            fill(self.counters.keys, 0xff, bytes * 2),
            fill(self.counters.values, 0, bytes),
        ]
    }

    fn snapshot(&self) -> CudaGraphStage<'static> {
        CudaGraphStage::Copy {
            source: self.quadratic,
            destination: self.counters.bases,
            bytes: self.counters.worlds as usize * size_of::<i32>(),
            predecessors: &[],
        }
    }

    /// Between passes, sort by destination and logical ordinal. Publish the
    /// exclusive prefix to the original reservation slot for the replay.
    fn enqueue(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        let stream = stream.as_raw();
        let mut radix = self.radix;
        let mut c = self.counters;
        let (sort_storage, mut sort_bytes) = self.sort_storage;
        let (scan_storage, mut scan_bytes) = self.scan_storage;
        // The two standalone C headers specify these layouts. Device storage
        // and libraries stay live while the graph replays the captured calls.
        device.in_context(|| unsafe {
            let index = self.counter.get::<Index>(b"rumoca_counter_index\0")?;
            let sort = self.sort.get::<Sort>(b"rumoca_sort_indices\0")?;
            let prepare = self.counter.get::<Stage>(b"rumoca_counter_prepare\0")?;
            let scan = self.counter.get::<Scan>(b"rumoca_counter_scan\0")?;
            let publish = self.counter.get::<Stage>(b"rumoca_counter_publish\0")?;
            check(
                index(c.indices, c.records, stream),
                "initialize record indices",
            )?;
            check(
                sort(sort_storage, &mut sort_bytes, &mut radix, stream),
                "sort records",
            )?;
            let selected = radix.selector as usize;
            c.keys = radix.keys[selected];
            c.indices = radix.indices[selected];
            check(prepare(&c, stream), "prepare prefix states")?;
            check(
                scan(scan_storage, &mut scan_bytes, &c, stream),
                "scan prefixes",
            )?;
            check(publish(&c, stream), "publish prefixes")
        })
    }

    fn finish(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        let c = self.counters;
        let [expected, observed] = self.cursors;
        let stream = stream.as_raw();
        // The base key buffer still contains every destination after sorting.
        // Writeback only touches counters that have at least one reservation.
        device.in_context(|| unsafe {
            let validate = self.counter.get::<Validate>(b"rumoca_counter_validate\0")?;
            let write = self
                .counter
                .get::<Writeback>(b"rumoca_counter_writeback\0")?;
            check(
                validate(expected, observed, self.threads, self.fault, 0, stream),
                "validate replay",
            )?;
            check(
                write(
                    c.keys,
                    c.records,
                    c.totals,
                    self.quadratic,
                    c.worlds,
                    stream,
                ),
                "write counter totals",
            )
        })
    }

    /// Keep the original dependencies and node index for every consumer of
    /// the row update. Both the native and pinned kernels use this schedule.
    pub(super) fn expand<T>(
        &self,
        device: &CudaDriver,
        stages: &[CudaGraphStage<'_>],
        index: usize,
        build: impl FnOnce(&[CudaGraphStage<'_>]) -> Result<T>,
    ) -> Result<T> {
        let Some(CudaGraphStage::Kernel(kernel)) = stages.get(index).copied() else {
            return Err("missing Newton row launch".into());
        };
        if kernel.arguments.len() != 25 {
            return Err("unexpected Newton row argument layout".into());
        }
        let pass = |phase| {
            let mut args = kernel.arguments.to_vec();
            args.extend(self.arguments(phase));
            args
        };
        let count = pass(0);
        let apply = pass(1);
        let capture = |err: Box<dyn std::error::Error>| CudaError::InvalidInput {
            operation: "capture Newton row reservations",
            message: err.to_string(),
        };
        let scan = |stream| self.enqueue(device, stream).map_err(capture);
        let finish = |stream| self.finish(device, stream).map_err(capture);
        let mut group = Vec::from(self.reset_stages());
        group.extend([
            CudaGraphStage::Kernel(CudaKernelStage {
                arguments: &count,
                predecessors: &[0, 1, 2, 3, 4, 5],
                ..kernel
            }),
            self.snapshot().with_predecessors(&[6]),
            CudaGraphStage::Capture {
                enqueue: &scan,
                predecessors: &[7],
            },
            CudaGraphStage::Kernel(CudaKernelStage {
                arguments: &apply,
                predecessors: &[8],
                ..kernel
            }),
            CudaGraphStage::Capture {
                enqueue: &finish,
                predecessors: &[9],
            },
        ]);
        let mut expanded = stages.to_vec();
        expanded[index] = CudaGraphStage::Group {
            stages: &group,
            predecessors: kernel.predecessors,
        };
        build(&expanded)
    }

    pub(super) fn check_fault(&self, device: &CudaDriver) -> Result<()> {
        let mut bytes = [0; 4];
        device.copy_bytes_d2h(&mut bytes, self.fault)?;
        match i32::from_le_bytes(bytes) {
            0 => Ok(()),
            1 => Err("Newton row reservation capacity exceeded".into()),
            2 => Err("Newton row reservation replay diverged".into()),
            code => Err(format!("unknown Newton row counter fault {code}").into()),
        }
    }
}

fn check(status: i32, operation: &str) -> Result<()> {
    if status != 0 {
        return Err(format!("Newton row {operation} returned CUDA runtime status {status}").into());
    }
    Ok(())
}
