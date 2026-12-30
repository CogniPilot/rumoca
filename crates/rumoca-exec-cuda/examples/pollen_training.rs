// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the compiled plant and resident PPO in the Pollen task's CUDA context.

#![allow(unsafe_code)]
#![allow(
    dead_code,
    reason = "This entry point shares the standalone audit runner and its graph construction"
)]

include!("microduck_walking_contact.rs");

mod backlash;
mod mjlab_learner;
mod pollen_live;

use std::ffi::{CStr, c_char, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind};

fn guard(run: impl FnOnce() -> Result<()>) -> i32 {
    match catch_unwind(AssertUnwindSafe(run)) {
        Ok(Ok(())) => return 0,
        Ok(Err(error)) => eprintln!("Pollen training failed: {error}"),
        Err(_) => eprintln!("Pollen training panicked"),
    }
    -1
}

/// # Safety
/// The argument is a NUL-terminated JSON configuration naming trusted local
/// cubins. The caller retains its stream and CUDA context. The callback runs
/// synchronously on the calling thread and may borrow the disclosed device
/// buffers until it returns. Use the context's default stream for all work.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_pollen_train(
    config: *const c_char,
    stream: *mut c_void,
    callback: pollen_live::Callback,
) -> i32 {
    use clap::Parser;
    guard(|| {
        if config.is_null() {
            return Err("missing training options".into());
        }
        let options = serde_json::from_slice(unsafe { CStr::from_ptr(config) }.to_bytes())?;
        resident_limits::CONFIG
            .get_or_init(|| resident_limits::Config::parse_from(["pollen_training"]));
        // SAFETY: the caller keeps this context and stream live for the full call.
        unsafe {
            CudaDriver::with_external_context(stream, |driver| {
                pollen_live::run(driver, options, callback)
            })
        }
    })
}

/// # Safety
/// Only call from a live training step callback with the opaque pointer
/// supplied for that step. The caller fills the state and motor inputs on
/// the default stream before entry and consumes the results on that stream.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_pollen_tick(plant: *mut c_void, forward: u32) -> i32 {
    guard(|| {
        // SAFETY: Python can invoke this only while the stack frame owning
        // this handle is suspended inside the step callback.
        let plant =
            unsafe { plant.cast::<pollen_live::Plant<'_>>().as_mut() }.ok_or("missing plant")?;
        plant.tick(forward)
    })
}
