// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the reference sorted path or a direct fold of finite contributions.

mod direct;
mod indexed;

use crate::Result;
use libloading::Library;
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraphStage};
use std::{ffi::c_void, path::Path};

#[repr(C)]
#[derive(Clone, Copy)]
struct RadixBuffers {
    keys: [CUdeviceptr; 2],
    values: [CUdeviceptr; 2],
    count: u32,
    selector: u32,
}

#[repr(C)]
#[derive(Clone, Copy)]
struct BinnedBuffers {
    keys: CUdeviceptr,
    values: CUdeviceptr,
    component_values: CUdeviceptr,
    unique: CUdeviceptr,
    aggregates: CUdeviceptr,
    runs: CUdeviceptr,
    destination: CUdeviceptr,
    records: i32,
    destinations: i32,
    components: i32,
}

type Sort = unsafe extern "C" fn(CUdeviceptr, *mut usize, *mut RadixBuffers, *mut c_void) -> i32;
type Reduce =
    unsafe extern "C" fn(CUdeviceptr, *mut usize, *const BinnedBuffers, i32, *mut c_void) -> i32;
type Publish = unsafe extern "C" fn(*const BinnedBuffers, i32, *mut c_void) -> i32;

struct Sorted {
    radix: RadixBuffers,
    binned: BinnedBuffers,
    sort: Library,
    reduce: Library,
    publish: Library,
    count: CUdeviceptr,
    sort_storage: (CUdeviceptr, usize),
    reduce_storage: (CUdeviceptr, usize),
}

impl Sorted {
    pub(crate) fn new(
        device: &CudaDriver,
        radix: &Path,
        binned: &Path,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let record_count = i32::try_from(records)?;
        let destination_count = i32::try_from(destinations)?;
        let allocate = |word| device.alloc_bytes(records.max(1) * word);
        let mut radix_buffers = RadixBuffers {
            keys: [initialize(device, records, 8, 0xff)?, allocate(8)?],
            values: [initialize(device, records, 4, 0)?, allocate(4)?],
            count: record_count as u32,
            selector: 0,
        };
        let binned_buffers = BinnedBuffers {
            keys: radix_buffers.keys[0],
            values: radix_buffers.values[0],
            component_values: 0,
            unique: allocate(4)?,
            aggregates: allocate(size_of::<[f32; 6]>())?,
            runs: device.alloc_bytes(4)?,
            destination,
            records: record_count,
            destinations: destination_count,
            components: 1,
        };
        // These wrappers are built by the standalone radix and binned targets.
        let (sort, reduce, publish) = unsafe {
            (
                Library::new(radix.join("librumoca_radix.so"))?,
                Library::new(binned.join("librumoca_binned_reduce.so"))?,
                Library::new(binned.join("librumoca_binned_apply.so"))?,
            )
        };
        let (sort_storage, reduce_storage) = device.in_context(|| -> Result<_> {
            let sort = unsafe { sort.get::<Sort>(b"rumoca_sort_values\0") }?;
            let reduce = unsafe { reduce.get::<Reduce>(b"rumoca_binned_reduce\0") }?;
            let mut sort_bytes = 0;
            let mut reduce_bytes = 0;
            check(
                unsafe {
                    sort(
                        0,
                        &mut sort_bytes,
                        &mut radix_buffers,
                        CUstream::null().as_raw(),
                    )
                },
                "query radix workspace",
            )?;
            check(
                unsafe {
                    reduce(
                        0,
                        &mut reduce_bytes,
                        &binned_buffers,
                        0,
                        CUstream::null().as_raw(),
                    )
                },
                "query binned workspace",
            )?;
            Ok((
                (device.alloc_bytes(sort_bytes.max(1))?, sort_bytes),
                (device.alloc_bytes(reduce_bytes.max(1))?, reduce_bytes),
            ))
        })?;
        Ok(Self {
            radix: radix_buffers,
            binned: binned_buffers,
            sort,
            reduce,
            publish,
            count: initialize(device, 1, size_of::<i32>(), 0)?,
            sort_storage,
            reduce_storage,
        })
    }

    /// Device addresses for the producer followed by its fixed record capacity.
    pub(crate) fn producer(&self) -> [u64; 4] {
        [
            self.radix.keys[0],
            self.radix.values[0],
            self.count,
            u64::from(self.radix.count),
        ]
    }

    pub(crate) fn enqueue(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        if self.radix.count == 0 {
            return Ok(());
        }
        let sort = unsafe { self.sort.get::<Sort>(b"rumoca_sort_values\0") }?;
        let reduce = unsafe { self.reduce.get::<Reduce>(b"rumoca_binned_reduce\0") }?;
        let publish = unsafe { self.publish.get::<Publish>(b"rumoca_binned_publish\0") }?;
        let stream = stream.as_raw();
        device.in_context(|| {
            let mut radix = self.radix;
            radix.selector = 0;
            let (sort_storage, mut sort_bytes) = self.sort_storage;
            check(
                unsafe { sort(sort_storage, &mut sort_bytes, &mut radix, stream) },
                "sort scatter records",
            )?;
            let selected = radix.selector as usize;
            let mut binned = self.binned;
            binned.keys = radix.keys[selected];
            binned.values = radix.values[selected];
            let (reduce_storage, mut reduce_bytes) = self.reduce_storage;
            check(
                unsafe { reduce(reduce_storage, &mut reduce_bytes, &binned, 0, stream) },
                "reduce scatter records",
            )?;
            check(
                unsafe { publish(&binned, 0, stream) },
                "publish scatter entries",
            )
        })
    }

    pub(crate) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        // The reduction ignores sentinel keys, so unused values need no initialization.
        [
            CudaGraphStage::Fill {
                destination: self.radix.keys[0],
                byte: 0xff,
                bytes: self.radix.count as usize * size_of::<u64>(),
                predecessors: &[],
            },
            CudaGraphStage::Fill {
                destination: self.count,
                byte: 0,
                bytes: size_of::<i32>(),
                predecessors: &[],
            },
        ]
    }
}

fn initialize(device: &CudaDriver, records: usize, width: usize, byte: u8) -> Result<CUdeviceptr> {
    let contents = vec![byte; records.max(1) * width];
    let address = device.alloc_bytes(contents.len())?;
    device.copy_bytes_h2d(address, &contents)?;
    Ok(address)
}

fn check(status: i32, operation: &str) -> Result<()> {
    if status != 0 {
        return Err(format!("{operation} returned CUDA runtime status {status}").into());
    }
    Ok(())
}

pub(crate) struct Scatter(Method);

enum Method {
    Sorted(Box<Sorted>),
    Direct(direct::Direct),
    Indexed(indexed::Indexed),
}

impl Scatter {
    pub(crate) fn diagnostic_slots(&self, count: usize) -> Result<usize> {
        match self.0 {
            Method::Direct(_) => Ok(count),
            Method::Indexed(_) => {
                Err("indexed scatter does not retain separate keys and values".into())
            }
            Method::Sorted(_) => Ok(self.producer()[3] as usize),
        }
    }

    pub(crate) fn indexed(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let indexed = indexed::Indexed::new(device, module, records, destination, destinations)?;
        Ok(Self(Method::Indexed(indexed)))
    }

    /// Unordered benchmark only. The seed must finish before the producer starts.
    pub(crate) fn atomic(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let indexed = indexed::Indexed::atomic(device, module, records, destination, destinations)?;
        Ok(Self(Method::Indexed(indexed)))
    }

    pub(crate) fn is_atomic(&self) -> bool {
        matches!(&self.0, Method::Indexed(indexed) if indexed.is_atomic())
    }

    pub(crate) fn new(
        device: &CudaDriver,
        radix: &Path,
        binned: &Path,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let sorted = Sorted::new(device, radix, binned, records, destination, destinations)?;
        Ok(Self(Method::Sorted(Box::new(sorted))))
    }

    pub(crate) fn direct(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let direct = direct::Direct::new(device, module, records, destination, destinations)?;
        Ok(Self(Method::Direct(direct)))
    }

    pub(crate) fn producer(&self) -> [u64; 4] {
        match &self.0 {
            Method::Sorted(s) => s.producer(),
            Method::Direct(s) => s.producer(),
            Method::Indexed(s) => s.producer(),
        }
    }

    pub(crate) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        match &self.0 {
            Method::Sorted(s) => s.reset_stages(),
            Method::Direct(s) => s.reset_stages(),
            Method::Indexed(s) => s.reset_stages(),
        }
    }

    pub(crate) fn enqueue(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        match &self.0 {
            Method::Sorted(s) => s.enqueue(device, stream),
            Method::Direct(s) => s.enqueue(device, stream),
            Method::Indexed(s) => s.enqueue(device, stream),
        }
    }
}
