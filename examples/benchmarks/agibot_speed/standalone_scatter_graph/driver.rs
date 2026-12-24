// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::library::{Handle, Library};
use std::{
    ffi::{CStr, CString, OsStr, c_char},
    io,
    os::unix::ffi::OsStrExt,
    path::Path,
    ptr,
};

type GetParamInfo = unsafe extern "C" fn(Handle, usize, *mut usize, *mut usize) -> i32;
type GetParamCount = unsafe extern "C" fn(Handle, *mut usize) -> i32;
type GetName = unsafe extern "C" fn(*mut *const c_char, Handle) -> i32;
type NamedFunction = unsafe extern "C" fn(*mut Handle, Handle, *const c_char) -> i32;

#[derive(Clone, Copy)]
#[repr(C)]
pub(super) struct KernelParams {
    pub func: Handle,
    pub grid: [u32; 3],
    pub block: [u32; 3],
    pub shared_bytes: u32,
    pub arguments: *mut Handle,
    pub extra: *mut Handle,
    pub kernel: Handle,
    pub context: Handle,
}

pub(super) struct Driver {
    _library: Library,
    load: unsafe extern "C" fn(*mut Handle, *const c_char) -> i32,
    unload: unsafe extern "C" fn(Handle) -> i32,
    function: NamedFunction,
    nodes: unsafe extern "C" fn(Handle, *mut Handle, *mut usize) -> i32,
    node_type: unsafe extern "C" fn(Handle, *mut i32) -> i32,
    kernel_params: unsafe extern "C" fn(Handle, *mut KernelParams) -> i32,
    set_params: unsafe extern "C" fn(Handle, *const KernelParams) -> i32,
    function_name: GetName,
    kernel_name: GetName,
    function_param_count: GetParamCount,
    kernel_param_count: GetParamCount,
    function_param_info: GetParamInfo,
    kernel_param_info: GetParamInfo,
}

pub(super) struct Module(Handle, unsafe extern "C" fn(Handle) -> i32);

impl Drop for Module {
    fn drop(&mut self) {
        unsafe { (self.1)(self.0) };
    }
}

fn check(code: i32, operation: &str) -> io::Result<()> {
    if code != 0 {
        return Err(io::Error::other(format!(
            "{operation} failed with CUDA status {code}"
        )));
    }
    Ok(())
}

impl Driver {
    pub(super) fn load() -> io::Result<Self> {
        let library = Library::new(OsStr::new("libcuda.so.1"))?;
        // SAFETY: These signatures follow the CUDA driver C ABI and the
        // library stays live for all use of the function pointers.
        macro_rules! symbol {
            ($name:expr) => {
                unsafe { std::mem::transmute::<Handle, _>(library.symbol($name)?) }
            };
        }
        Ok(Self {
            load: symbol!(c"cuModuleLoad"),
            unload: symbol!(c"cuModuleUnload"),
            function: symbol!(c"cuModuleGetFunction"),
            nodes: symbol!(c"cuGraphGetNodes"),
            node_type: symbol!(c"cuGraphNodeGetType"),
            kernel_params: symbol!(c"cuGraphKernelNodeGetParams_v2"),
            set_params: symbol!(c"cuGraphKernelNodeSetParams_v2"),
            function_name: symbol!(c"cuFuncGetName"),
            kernel_name: symbol!(c"cuKernelGetName"),
            function_param_count: symbol!(c"cuFuncGetParamCount"),
            kernel_param_count: symbol!(c"cuKernelGetParamCount"),
            function_param_info: symbol!(c"cuFuncGetParamInfo"),
            kernel_param_info: symbol!(c"cuKernelGetParamInfo"),
            _library: library,
        })
    }

    pub(super) fn module(&self, path: &Path) -> io::Result<Module> {
        let path = CString::new(path.as_os_str().as_bytes())?;
        let mut handle = ptr::null_mut();
        check(
            unsafe { (self.load)(&mut handle, path.as_ptr()) },
            "load CUDA module",
        )?;
        Ok(Module(handle, self.unload))
    }

    pub(super) fn function(&self, module: &Module, name: &str) -> io::Result<Handle> {
        let c_name = CString::new(name)?;
        let mut function = ptr::null_mut();
        check(
            unsafe { (self.function)(&mut function, module.0, c_name.as_ptr()) },
            name,
        )?;
        Ok(function)
    }

    pub(super) fn nodes(&self, graph: Handle) -> io::Result<Vec<Handle>> {
        let mut count = 0;
        check(
            unsafe { (self.nodes)(graph, ptr::null_mut(), &mut count) },
            "query CUDA graph nodes",
        )?;
        let mut nodes = vec![ptr::null_mut(); count];
        check(
            unsafe { (self.nodes)(graph, nodes.as_mut_ptr(), &mut count) },
            "read CUDA graph nodes",
        )?;
        nodes.truncate(count);
        Ok(nodes)
    }

    pub(super) fn params(&self, node: Handle) -> io::Result<Option<KernelParams>> {
        let mut kind = -1;
        check(
            unsafe { (self.node_type)(node, &mut kind) },
            "read CUDA node type",
        )?;
        if kind != 0 {
            return Ok(None);
        }
        let mut params = std::mem::MaybeUninit::<KernelParams>::zeroed();
        check(
            unsafe { (self.kernel_params)(node, params.as_mut_ptr()) },
            "read CUDA launch parameters",
        )?;
        Ok(Some(unsafe { params.assume_init() }))
    }

    pub(super) fn name(&self, params: &KernelParams) -> io::Result<&str> {
        let mut name = ptr::null();
        let status = unsafe {
            if !params.func.is_null() {
                (self.function_name)(&mut name, params.func)
            } else {
                (self.kernel_name)(&mut name, params.kernel)
            }
        };
        check(status, "read CUDA entry symbol")?;
        unsafe { CStr::from_ptr(name) }
            .to_str()
            .map_err(io::Error::other)
    }

    pub(super) fn validate_parameters(
        &self,
        params: &KernelParams,
        candidate: Handle,
    ) -> io::Result<()> {
        let (reference, count, info) = if !params.func.is_null() {
            (
                params.func,
                self.function_param_count,
                self.function_param_info,
            )
        } else {
            (
                params.kernel,
                self.kernel_param_count,
                self.kernel_param_info,
            )
        };
        let mut a = 0;
        let mut b = 0;
        check(
            unsafe { count(reference, &mut a) },
            "read captured parameter count",
        )?;
        check(
            unsafe { (self.function_param_count)(candidate, &mut b) },
            "read replacement parameter count",
        )?;
        if a != b {
            return Err(io::Error::other(format!(
                "Captured launch has {a} parameters and replacement has {b}"
            )));
        }
        for index in 0..a {
            let (mut left_offset, mut left_size, mut right_offset, mut right_size) = (0, 0, 0, 0);
            check(
                unsafe { info(reference, index, &mut left_offset, &mut left_size) },
                "read captured parameter ABI",
            )?;
            check(
                unsafe {
                    (self.function_param_info)(candidate, index, &mut right_offset, &mut right_size)
                },
                "read replacement parameter ABI",
            )?;
            if (left_offset, left_size) != (right_offset, right_size) {
                return Err(io::Error::other(format!(
                    "CUDA parameter {index} has a different offset or size"
                )));
            }
        }
        Ok(())
    }

    pub(super) fn set_params(&self, node: Handle, params: &KernelParams) -> io::Result<()> {
        check(
            unsafe { (self.set_params)(node, params) },
            "replace CUDA graph kernel",
        )
    }
}
