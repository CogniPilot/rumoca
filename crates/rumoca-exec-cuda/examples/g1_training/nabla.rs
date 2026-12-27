// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the external library used by NablaEngine's pinned JAX adapter.
//! The ABI follows src/nablaengine/jax_ffi.py at ac6f419.

use super::{Args, INTERVAL, Result, read};
use libloading::Library;
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CudaDriver, CudaGraph, CudaGraphSection};
use std::ffi::c_void;

type Upload = unsafe extern "C" fn(*const f32, *mut c_void) -> i32;
type Bytes = unsafe extern "C" fn(i32) -> i64;
type Forward = unsafe extern "C" fn(
    *mut c_void,
    i32,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    i32,
    i32,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
    Ptr,
) -> i32;

fn success(result: i32) -> Result<()> {
    if result != 0 {
        return Err(format!("Nabla G1 CUDA error {result}").into());
    }
    Ok(())
}

fn workspace(bytes: Bytes, n: i32) -> Result<usize> {
    // SAFETY: The queried function is a synchronous size calculation,
    // with no access to any caller buffers.
    let [empty, one, total] = [0, 1, n].map(|w| unsafe { bytes(w) });
    let stride = one - (32 + 2) * 64 * 4;
    if empty != 32 * 64 * 4
        || stride < 5908 * 4
        || stride % 16 != 0
        || total != stride * i64::from(n) + (32 + 2 * i64::from(n)) * 64 * 4
    {
        return Err("unexpected Nabla split workspace".into());
    }
    Ok(total.try_into()?)
}

pub(super) fn capture<'d>(
    driver: &'d CudaDriver,
    args: &Args,
    inputs: &[Ptr; 6],
    outputs: &[Ptr; 4],
) -> Result<(CudaGraph<'d>, Library)> {
    let path = args.nabla.as_ref().ok_or("missing reference library")?;
    let constants = read(&args.reference.join("model/constants.bin"), 3230)?;
    let n = i32::try_from(args.worlds)?;
    // SAFETY: The benchmark takes the trusted shared object from the
    // pinned checkout. xtask compares its SHA-256 and constants with
    // those of the original external capture before launching the runner.
    let library = unsafe { Library::new(path) }?;
    // SAFETY: The pinned split engine exports this forward ABI. The handle
    // outlives graph destruction and the host upload is synchronized below.
    let (upload, bytes, forward) = unsafe {
        (
            *library.get::<Upload>(b"dk_kv0_n3_upload\0")?,
            *library.get::<Bytes>(b"dk_kv0_n3_work_bytes\0")?,
            *library.get::<Forward>(b"dk_kv0_n3_forward\0")?,
        )
    };
    let contacts = driver.alloc::<f32>(args.worlds as usize * 64 * 8)?;
    let work = driver.alloc_bytes(workspace(bytes, n)?)?;
    let [q, v, w, u, friction, com] = *inputs;
    let [pq, pv, pw, info] = *outputs;
    // SAFETY: All 3230 constants are valid until the upload completes.
    success(unsafe { upload(constants.as_ptr(), std::ptr::null_mut()) })?;
    driver.synchronize()?;
    // SAFETY: The G1 buffers have the dimensions checked by the caller.
    // All launches use the supplied capture stream. The mandatory final contact
    // table is present, and the optional adjoint tape is disabled.
    let graph = unsafe {
        driver.build_graph_with_capture(&[CudaGraphSection::Capture], |_, stream| {
            success(forward(
                stream.as_raw(),
                n,
                q,
                v,
                w,
                u,
                friction,
                com,
                10,
                INTERVAL as i32,
                pq,
                pv,
                pw,
                info,
                contacts,
                0,
                work,
            ))
        })?
    };
    Ok((graph, library))
}
