// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Device-only handoff for a controlled substitution in the external
//! training benchmark. The Rust runner and the standalone replay share
//! the same graph, operator module and matrix library.

#![allow(unsafe_code)]

mod blas;
mod graph;
pub mod live;
mod network;
pub mod ports;
mod storage;
mod train;

use live::Session;
use ports::{REGIONS, Region};
use rumoca_exec_cuda::CUdeviceptr as Ptr;
use std::{
    error::Error,
    ffi::{CStr, c_char, c_void},
    panic::{AssertUnwindSafe, catch_unwind},
    path::PathBuf,
    ptr, slice,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

fn boundary<T>(failure: T, run: impl FnOnce() -> Result<T>) -> T {
    match catch_unwind(AssertUnwindSafe(run)) {
        Ok(Ok(value)) => return value,
        Ok(Err(error)) => eprintln!("actor update failed: {error}"),
        Err(_) => eprintln!("actor update panicked"),
    }
    failure
}

/// Start a graph session with dimensions [rows, batch, steps, encoder
/// length, encoder widths..., decoder widths...].
///
/// # Safety
/// Both strings name trusted, matching native binaries. Pointers must
/// reference live terminated strings and `n` aligned dimension words.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_actor_open(
    cubin: *const c_char,
    blas: *const c_char,
    dims: *const u32,
    n: usize,
) -> *mut Session {
    boundary(ptr::null_mut(), || {
        if cubin.is_null() || blas.is_null() || dims.is_null() || n > 256 {
            return Err("invalid deployment inputs".into());
        }
        // SAFETY: the caller supplies readable host arguments for this call.
        let path = |s| -> Result<PathBuf> { Ok(unsafe { CStr::from_ptr(s) }.to_str()?.into()) };
        let shape = unsafe { slice::from_raw_parts(dims, n) };
        Ok(Box::into_raw(Box::new(Session::new(
            path(cubin)?,
            path(blas)?,
            shape,
        )?)))
    })
}

/// Submit an update on the supplied stream. Returns zero on success.
///
/// # Safety
/// The session is live and not being closed. The aligned slice supplies
/// `n` device regions in workspace order, retained through completion on
/// this stream. Inputs are densely laid out in the declared types, with
/// sampled rows in range and one-based signed permutation maps. Output
/// ranges are writable and disjoint. The context outlives the session.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_actor_submit(
    session: *const Session,
    stream: *mut c_void,
    regions: *const Region,
    n: usize,
) -> i32 {
    boundary(-1, || {
        if session.is_null() || stream.is_null() || regions.is_null() || n != REGIONS {
            return Err("invalid actor arguments".into());
        }
        // SAFETY: copy descriptors before the runtime can recycle them.
        let regions = unsafe { slice::from_raw_parts(regions, n) }.try_into()?;
        unsafe { &*session }.enqueue(stream as usize, regions)?;
        Ok(0)
    })
}

/// Drain all submissions. Return the submission count, or -1 on failure.
///
/// # Safety
/// The handle was returned by open and is closed exactly once, after
/// all submit calls have returned and before teardown of the context.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_actor_close(session: *mut Session) -> i64 {
    boundary(-1, || {
        if session.is_null() {
            return Err("missing session".into());
        }
        // SAFETY: exclusive ownership transfers back to this Rust library.
        let session = unsafe { Box::from_raw(session) };
        Ok(i64::try_from(session.finish()?)?)
    })
}
