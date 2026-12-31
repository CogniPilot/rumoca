// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check on a device that cached contacts follow the geometry they came from.

#![allow(unsafe_code)]

use crate::backlash::{
    bindings::{Array, Bindings, Result},
    broadphase::{MOVING, cache_launches},
};
use rumoca_exec_cuda::{CUstream, CudaDriver};
use std::path::Path;

fn storage(driver: &CudaDriver) -> Result<Bindings> {
    let mut b = Bindings {
        worlds: 1,
        model: Default::default(),
        data: Default::default(),
    };
    for (key, dtype, shape) in [
        ("geometry_cache", "i32", vec![4]),
        ("ncollision", "i32", vec![1]),
        ("nacon", "i32", vec![1]),
        ("geom_xpos", "f32", vec![1, MOVING, 3]),
        ("geom_xmat", "f32", vec![1, MOVING, 3, 3]),
    ] {
        let bytes = 4 * shape.iter().product::<usize>();
        let addr = driver.alloc_bytes(bytes)?;
        driver.copy_bytes_h2d(addr, &vec![0; bytes])?;
        b.data.insert(
            key.to_owned(),
            Array {
                addr,
                dtype: dtype.into(),
                shape,
            },
        );
    }
    Ok(b)
}

/// Geometry reuse must notice a change in any position or rotation word,
/// including the partial last thread group, and otherwise republish its counts.
pub(crate) fn check(cubin: &Path) -> Result<()> {
    let driver = CudaDriver::new()?;
    let module = driver.load_cubin(cubin)?;
    let b = storage(&driver)?;
    let (compare, publish) = cache_launches(&driver, module, &b)?;
    // SAFETY: all allocations and kernel arguments are owned for this graph's lifetime.
    let graph = unsafe { driver.build_graph(&[compare.stage(&[]), publish.stage(&[0])])? };
    let check = |value: i32, expected: i32| -> Result<()> {
        for field in ["ncollision", "nacon"] {
            driver.copy_bytes_h2d(b.data[field].addr, &value.to_ne_bytes())?;
        }
        // SAFETY: all transfers and graph nodes are ordered on the default stream.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.stream_synchronize(CUstream::null())?;
        for field in ["ncollision", "nacon"] {
            let mut actual = [0; 4];
            driver.copy_bytes_d2h(&mut actual, b.data[field].addr)?;
            assert_eq!(i32::from_ne_bytes(actual), expected);
        }
        Ok(())
    };
    check(7, 7)?;
    check(0, 7)?;
    driver.copy_bytes_h2d(b.data["geom_xpos"].addr + 4 * 19, &(-0_f32).to_ne_bytes())?;
    check(9, 9)?;
    check(0, 9)?;
    let last = (MOVING * 9 - 1) as u64;
    driver.copy_bytes_h2d(b.data["geom_xmat"].addr + 4 * last, &1u32.to_ne_bytes())?;
    check(11, 11)?;
    check(0, 11)
}
