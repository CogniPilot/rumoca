// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use std::ffi::{CStr, CString, OsStr, c_char, c_int, c_void};
use std::io;
use std::os::unix::ffi::OsStrExt;

pub type Handle = *mut c_void;

unsafe extern "C" {
    fn dlopen(path: *const c_char, flags: c_int) -> Handle;
    fn dlsym(handle: Handle, symbol: *const c_char) -> Handle;
    fn dlerror() -> *const c_char;
    fn dlclose(handle: Handle) -> c_int;
}

pub struct Library(Handle);

impl Library {
    pub fn new(path: &OsStr) -> io::Result<Self> {
        let path = CString::new(path.as_bytes())?;
        // SAFETY: The path is NUL-terminated for dlopen.
        let handle = unsafe { dlopen(path.as_ptr(), 2) };
        if handle.is_null() {
            Err(Self::loading_error(&path))
        } else {
            Ok(Self(handle))
        }
    }

    pub fn symbol(&self, symbol: &CStr) -> io::Result<Handle> {
        // SAFETY: The library handle is live and the name is NUL-terminated.
        let function = unsafe { dlsym(self.0, symbol.as_ptr()) };
        if function.is_null() {
            Err(Self::loading_error(symbol))
        } else {
            Ok(function)
        }
    }

    fn loading_error(name: &CStr) -> io::Error {
        let pointer = unsafe { dlerror() };
        let error = if pointer.is_null() {
            "dynamic loader error".into()
        } else {
            // SAFETY: dlerror returns a NUL-terminated C string on this thread.
            unsafe { CStr::from_ptr(pointer) }.to_string_lossy()
        };
        io::Error::other(format!("{}: {error}", name.to_string_lossy()))
    }
}

impl Drop for Library {
    fn drop(&mut self) {
        // SAFETY: This instance owns a live dlopen handle.
        unsafe { dlclose(self.0) };
    }
}
