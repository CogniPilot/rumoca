// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! CUDA runtime bindings and resource ownership shared by the standalone probes.

use std::{
    ffi::{CString, c_char, c_int, c_void},
    io,
    marker::PhantomData,
    mem::{size_of, size_of_val},
    ptr,
};

pub type Handle = *mut c_void;
type Destroy = unsafe extern "C" fn(Handle) -> c_int;

const HOST_TO_DEVICE: c_int = 1;
const DEVICE_TO_HOST: c_int = 2;
const GLOBAL_CAPTURE: c_int = 0;
const DOT_KERNEL_PARAMETERS: u32 = 1 << 2;

unsafe extern "C" {
    fn cudaMalloc(pointer: *mut Handle, bytes: usize) -> c_int;
    fn cudaFree(pointer: Handle) -> c_int;
    fn cudaMemcpy(to: Handle, from: *const c_void, bytes: usize, kind: c_int) -> c_int;
    fn cudaStreamCreate(stream: *mut Handle) -> c_int;
    fn cudaStreamDestroy(stream: Handle) -> c_int;
    fn cudaStreamSynchronize(stream: Handle) -> c_int;
    fn cudaStreamBeginCapture(stream: Handle, mode: c_int) -> c_int;
    fn cudaStreamEndCapture(stream: Handle, graph: *mut Handle) -> c_int;
    fn cudaGraphInstantiateWithFlags(executable: *mut Handle, graph: Handle, flags: u64) -> c_int;
    fn cudaGraphLaunch(executable: Handle, stream: Handle) -> c_int;
    fn cudaGraphDebugDotPrint(graph: Handle, path: *const c_char, flags: u32) -> c_int;
    fn cudaGraphDestroy(graph: Handle) -> c_int;
    fn cudaGraphExecDestroy(executable: Handle) -> c_int;
}

pub fn check(status: c_int, operation: &str) -> io::Result<()> {
    if status == 0 {
        Ok(())
    } else {
        Err(io::Error::other(format!(
            "{operation} failed with CUDA status {status}"
        )))
    }
}

struct Resource(Handle, Destroy);

impl Resource {
    fn new(
        destroy: Destroy,
        create: impl FnOnce(&mut Handle) -> c_int,
        description: &str,
    ) -> io::Result<Self> {
        let mut handle = ptr::null_mut();
        check(create(&mut handle), description)?;
        Ok(Self(handle, destroy))
    }
}

impl Drop for Resource {
    fn drop(&mut self) {
        unsafe { (self.1)(self.0) };
    }
}

pub struct Device<T>(Resource, usize, PhantomData<T>);

impl<T: Copy> Device<T> {
    pub fn new(count: usize) -> io::Result<Self> {
        let bytes = count
            .max(1)
            .checked_mul(size_of::<T>())
            .ok_or(io::Error::other("CUDA buffer length overflow"))?;
        let allocation = Resource::new(
            cudaFree,
            |data| unsafe { cudaMalloc(data, bytes) },
            "cudaMalloc",
        )?;
        Ok(Self(allocation, count, PhantomData))
    }

    pub fn ptr(&self) -> *mut T {
        self.0.0.cast()
    }

    pub fn upload(&self, values: &[T]) -> io::Result<()> {
        assert_eq!(values.len(), self.1);
        check(
            unsafe {
                cudaMemcpy(
                    self.ptr().cast(),
                    values.as_ptr().cast(),
                    size_of_val(values),
                    HOST_TO_DEVICE,
                )
            },
            "upload",
        )
    }

    pub fn download(&self, values: &mut [T]) -> io::Result<()> {
        assert_eq!(values.len(), self.1);
        check(
            unsafe {
                cudaMemcpy(
                    values.as_mut_ptr().cast(),
                    self.ptr().cast(),
                    size_of_val(values),
                    DEVICE_TO_HOST,
                )
            },
            "download",
        )
    }
}

pub struct Stream(Resource);

impl Stream {
    pub fn new() -> io::Result<Self> {
        Resource::new(
            cudaStreamDestroy,
            |stream| unsafe { cudaStreamCreate(stream) },
            "cudaStreamCreate",
        )
        .map(Self)
    }

    pub fn handle(&self) -> Handle {
        (self.0).0
    }

    pub fn synchronize(&self) -> io::Result<()> {
        check(
            unsafe { cudaStreamSynchronize(self.handle()) },
            "synchronize CUDA stream",
        )
    }

    pub fn replay(
        &self,
        dot: Option<&CString>,
        enqueue: impl FnOnce(Handle) -> io::Result<()>,
    ) -> io::Result<()> {
        self.replay_configure(dot, enqueue, |_| Ok(()))
    }

    pub fn replay_configure(
        &self,
        dot: Option<&CString>,
        enqueue: impl FnOnce(Handle) -> io::Result<()>,
        configure: impl FnOnce(Handle) -> io::Result<()>,
    ) -> io::Result<()> {
        let stream = self.handle();
        check(
            unsafe { cudaStreamBeginCapture(stream, GLOBAL_CAPTURE) },
            "begin CUDA graph capture",
        )?;
        let enqueue_result = enqueue(stream);
        let graph = Resource::new(
            cudaGraphDestroy,
            |graph| unsafe { cudaStreamEndCapture(stream, graph) },
            "end CUDA graph capture",
        );
        enqueue_result?;
        let graph = graph?;
        configure(graph.0)?;
        if let Some(path) = dot {
            check(
                unsafe { cudaGraphDebugDotPrint(graph.0, path.as_ptr(), DOT_KERNEL_PARAMETERS) },
                "print CUDA graph",
            )?;
        }
        let executable = Resource::new(
            cudaGraphExecDestroy,
            |executable| unsafe { cudaGraphInstantiateWithFlags(executable, graph.0, 0) },
            "instantiate CUDA graph",
        )?;
        check(
            unsafe { cudaGraphLaunch(executable.0, stream) },
            "launch CUDA graph",
        )?;
        self.synchronize()
    }
}

pub fn dot_path() -> io::Result<Option<CString>> {
    use std::os::unix::ffi::OsStrExt;

    std::env::args_os()
        .nth(1)
        .map(|path| CString::new(path.as_bytes()).map_err(io::Error::from))
        .transpose()
}
