// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional stock Warp reference. Loaded only for a native comparison.

use super::{Fixture, upload};
use crate::standalone_cuda_check::{Device, Handle, Stream};
use crate::standalone_scatter_graph::library::Library;
use std::{
    ffi::{CString, OsStr, c_char},
    io,
};

const ADD: i32 = 0;
const BINARY32: i32 = 1;
const RUN_TO_RUN: i32 = 1;

type Reduce = unsafe extern "C" fn(u64, u64, i32, u64, i32, i32, i32, i32, i32, u64, usize);

pub(super) struct WarpReference {
    _library: Library,
    current_context: unsafe extern "C" fn() -> Handle,
    get_stream: unsafe extern "C" fn(Handle) -> Handle,
    set_stream: unsafe extern "C" fn(Handle, Handle, i32),
    workspace: unsafe extern "C" fn(i32, i32, i32, i32, i32) -> usize,
    reduce: Reduce,
}

impl WarpReference {
    pub(super) fn load(path: &OsStr) -> io::Result<Self> {
        let library = Library::new(path)?;
        // SAFETY: Signatures follow the exported C ABI of Warp 1.20.1. The
        // version check runs before the remaining symbols are used.
        macro_rules! symbol {
            ($name:expr) => {
                unsafe { std::mem::transmute::<Handle, _>(library.symbol($name)?) }
            };
        }
        let init: unsafe extern "C" fn(*const c_char) -> i32 = symbol!(c"wp_init");
        if unsafe { init(c"1.20.1".as_ptr()) } != 0 {
            return Err(io::Error::other(
                "Expected the Warp 1.20.1 native reference library",
            ));
        }
        Ok(Self {
            current_context: symbol!(c"wp_cuda_context_get_current"),
            get_stream: symbol!(c"wp_cuda_context_get_stream"),
            set_stream: symbol!(c"wp_cuda_context_set_stream"),
            workspace: symbol!(c"wp_deterministic_sort_reduce_workspace_size"),
            reduce: symbol!(c"wp_deterministic_sort_reduce_device"),
            _library: library,
        })
    }

    pub(super) fn replay(
        &self,
        input: &Fixture,
        stream: &Stream,
        dot: Option<&CString>,
    ) -> io::Result<Vec<f32>> {
        self.replay_configure(input, stream, dot, |_| Ok(()))
    }

    pub(super) fn replay_configure(
        &self,
        input: &Fixture,
        stream: &Stream,
        dot: Option<&CString>,
        configure: impl FnOnce(Handle) -> io::Result<()>,
    ) -> io::Result<Vec<f32>> {
        let record_count = i32::try_from(input.keys.len()).map_err(io::Error::other)?;
        let destination_count = i32::try_from(input.initial.len() / input.components as usize)
            .map_err(io::Error::other)?;
        let keys = upload(&input.keys)?;
        let values = upload(&input.values)?;
        let destinations = upload(&input.initial)?;
        // SAFETY: The CUDA runtime created a stream and allocated buffers in
        // this thread's current primary context. Warp uses the same context.
        let context = unsafe { (self.current_context)() };
        if context.is_null() {
            return Err(io::Error::other(
                "The Warp reference has no current CUDA context",
            ));
        }
        let (previous, bytes) = unsafe {
            let previous = (self.get_stream)(context);
            (self.set_stream)(context, stream.handle(), 0);
            let bytes = (self.workspace)(record_count, ADD, BINARY32, input.components, RUN_TO_RUN);
            (self.set_stream)(context, previous, 0);
            (previous, bytes)
        };
        if bytes == 0 {
            return Err(io::Error::other("Warp returned an empty binned workspace"));
        }
        let workspace = Device::<u8>::new(bytes)?;
        unsafe { (self.set_stream)(context, stream.handle(), 0) };
        let replay = stream.replay_configure(
            dot,
            |_| {
                unsafe {
                    (self.reduce)(
                        keys.ptr() as u64,
                        values.ptr() as u64,
                        record_count,
                        destinations.ptr() as u64,
                        destination_count,
                        ADD,
                        BINARY32,
                        input.components,
                        RUN_TO_RUN,
                        workspace.ptr() as u64,
                        bytes,
                    );
                }
                Ok(())
            },
            configure,
        );
        unsafe { (self.set_stream)(context, previous, 0) };
        replay?;
        let mut result = vec![0.0; input.initial.len()];
        destinations.download(&mut result)?;
        Ok(result)
    }
}
