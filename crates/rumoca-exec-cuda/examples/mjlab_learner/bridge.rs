// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared CUDA context for a controlled substitution of RSL-RL's PPO update.

#![allow(unsafe_code)]

#[allow(
    dead_code,
    reason = "The cdylib uses the same graph as the standalone replay and timing runners"
)]
#[path = "mod.rs"]
mod mjlab_learner;

use mjlab_learner::train::external::{PORTS, Region, Session, Setup};
use std::{
    ffi::{CStr, c_char, c_void},
    panic::{AssertUnwindSafe, catch_unwind},
    path::PathBuf,
    ptr, slice,
};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn boundary<T>(failure: T, work: impl FnOnce() -> Result<T>) -> T {
    match catch_unwind(AssertUnwindSafe(work)) {
        Ok(Ok(value)) => return value,
        Ok(Err(error)) => eprintln!("PPO update failed: {error}"),
        Err(_) => eprintln!("PPO worker panicked"),
    }
    failure
}

/// Capture an optimizer graph in the trainer's context.
///
/// # Safety
/// The terminated strings name trusted generated modules and cuBLASLt.
/// The aligned shape is [worlds, actor width, critic width, actions, step].
/// Keep the explicit stream and context alive until the worker is closed.
#[unsafe(no_mangle)]
pub(crate) unsafe extern "C" fn rumoca_mjlab_open(
    build: *const c_char,
    library: *const c_char,
    stream: *mut c_void,
    shape: *const [u32; 5],
    rate: f64,
) -> *mut Session {
    boundary(ptr::null_mut(), || {
        if build.is_null() || library.is_null() || shape.is_null() {
            return Err("invalid PPO setup arguments".into());
        }
        // SAFETY: the caller retains the host arguments through this call.
        let path = |s| -> Result<PathBuf> { Ok(unsafe { CStr::from_ptr(s) }.to_str()?.into()) };
        let setup = Setup {
            build: path(build)?,
            blas: path(library)?,
            stream: stream.addr(),
            shape: unsafe { *shape },
            rate,
        };
        // SAFETY: the caller retains the borrowed CUDA stream and context.
        Ok(Box::into_raw(Box::new(unsafe { Session::open(setup)? })))
    })
}

/// Run five epochs of four minibatches, returning LR, value, surrogate and entropy.
///
/// # Safety
/// The handle is live and exclusive. The caller provides a readable array of
/// device regions in the documented order, available on the borrowed stream.
/// All are dense and nonoverlapping. The first tensor is a zero-based u32
/// permutation, the rest are f32. Output tensors and four doubles are writable.
#[unsafe(no_mangle)]
pub(crate) unsafe extern "C" fn rumoca_mjlab_step(
    session: *const Session,
    inputs: *const Region,
    count: usize,
    metrics: *mut [f64; 4],
) -> i32 {
    boundary(-1, || {
        if session.is_null() || inputs.is_null() || metrics.is_null() || count != PORTS {
            return Err("invalid PPO step arguments".into());
        }
        // SAFETY: the host waits here while the stream consumes the regions.
        unsafe {
            *metrics = (&*session).step(slice::from_raw_parts(inputs, count))?;
        }
        Ok(0)
    })
}

/// # Safety
/// Pass a successful open result exactly once after the final step.
#[unsafe(no_mangle)]
pub(crate) unsafe extern "C" fn rumoca_mjlab_close(session: *mut Session) -> i32 {
    boundary(-1, || {
        if session.is_null() {
            return Err("missing PPO session".into());
        }
        // SAFETY: ownership transfers back to the allocating library.
        unsafe { Box::from_raw(session) }.close()?;
        Ok(0)
    })
}
