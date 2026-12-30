//! Compile and link the generated CUDA sources for the pinned inertia comparison.

#![allow(unsafe_code)]

use libloading::Library;
use std::{
    error::Error,
    ffi::{CStr, CString, OsString, c_char, c_void},
    fs,
    path::Path,
    ptr,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Raw = *mut c_void;
type Size = unsafe extern "C" fn(Raw, *mut usize) -> i32;
type Read = unsafe extern "C" fn(Raw, *mut u8) -> i32;
type Destroy = unsafe extern "C" fn(*mut Raw) -> i32;
type Compile = unsafe extern "C" fn(Raw, i32, *const *const c_char) -> i32;
type CreateProgram = unsafe extern "C" fn(
    *mut Raw,
    *const c_char,
    *const c_char,
    i32,
    *const *const c_char,
    *const *const c_char,
) -> i32;
type CreateLinker = unsafe extern "C" fn(*mut Raw, u32, *const *const c_char) -> i32;
type AddCode = unsafe extern "C" fn(Raw, i32, *const u8, usize, *const c_char) -> i32;
type Complete = unsafe extern "C" fn(Raw) -> i32;
type Version = unsafe extern "C" fn(*mut i32, *mut i32) -> i32;

struct Handle(Raw, Destroy);

impl Drop for Handle {
    fn drop(&mut self) {
        // The owning library remains loaded in the caller of compile or link.
        unsafe { (self.1)(&mut self.0) };
    }
}

fn checked(api: &str, code: i32) -> Result<()> {
    if code == 0 {
        Ok(())
    } else {
        Err(format!("{api} failed with status {code}").into())
    }
}

fn read_output(handle: &Handle, size: Size, read: Read) -> Result<Vec<u8>> {
    let mut bytes = 0;
    checked("CUDA output size", unsafe { size(handle.0, &mut bytes) })?;
    let mut output = vec![0; bytes];
    checked("CUDA output read", unsafe {
        read(handle.0, output.as_mut_ptr())
    })?;
    Ok(output)
}

fn compile(
    lib: &Library,
    path: &Path,
    publish_factors: bool,
    compact: bool,
    arch: &str,
) -> Result<Vec<u8>> {
    let mut major = 0;
    let mut minor = 0;
    let version = unsafe { lib.get::<Version>(b"nvrtcVersion\0")? };
    checked("nvrtcVersion", unsafe { version(&mut major, &mut minor) })?;
    if (major, minor) != (13, 4) {
        return Err(
            format!("The inertia comparison requires CUDA 13.4, found {major}.{minor}").into(),
        );
    }
    let create = unsafe { lib.get::<CreateProgram>(b"nvrtcCreateProgram\0")? };
    let compile = unsafe { lib.get::<Compile>(b"nvrtcCompileProgram\0")? };
    let destroy = unsafe { lib.get::<Destroy>(b"nvrtcDestroyProgram\0")? };
    let source = CString::new(fs::read(path)?)?;
    let name = CString::new(path.as_os_str().as_encoded_bytes())?;
    let mut program = ptr::null_mut();
    checked("nvrtcCreateProgram", unsafe {
        create(
            &mut program,
            source.as_ptr(),
            name.as_ptr(),
            0,
            ptr::null(),
            ptr::null(),
        )
    })?;
    let program = Handle(program, *destroy);
    let mut include = OsString::from("--include-path=");
    include.push(path.parent().ok_or("missing source directory")?);
    let flags = CString::new(include.as_encoded_bytes())?;
    let target = CString::new(format!("--gpu-architecture={arch}"))?;
    let mut options = vec![
        target.as_c_str(),
        c"--std=c++17",
        c"--Ofast-compile=0",
        c"--define-macro=NDEBUG",
        c"--fmad=true",
        c"--ftz=false",
        c"--device-as-default-execution-space",
        c"--extra-device-vectorization",
        c"--restrict",
        c"--diag-suppress=177,550",
        c"-dlto",
        c"--relocatable-device-code=true",
        flags.as_c_str(),
    ];
    if publish_factors {
        options.push(c"--define-macro=RMC_INERTIA_PUBLISH_FACTOR");
    }
    if compact {
        options.push(c"--define-macro=RMC_INERTIA_COMPACT");
    }
    let options: Vec<_> = options.into_iter().map(CStr::as_ptr).collect();
    let status = unsafe { compile(program.0, options.len() as i32, options.as_ptr()) };
    if status != 0 {
        let size = unsafe { lib.get::<Size>(b"nvrtcGetProgramLogSize\0")? };
        let read = unsafe { lib.get::<Read>(b"nvrtcGetProgramLog\0")? };
        let log = read_output(&program, *size, *read)?;
        return Err(format!(
            "NVRTC failed for {} with status {status}\n{}",
            path.display(),
            String::from_utf8_lossy(&log)
        )
        .into());
    }
    let size = unsafe { lib.get::<Size>(b"nvrtcGetLTOIRSize\0")? };
    let read = unsafe { lib.get::<Read>(b"nvrtcGetLTOIR\0")? };
    read_output(&program, *size, *read)
}

#[derive(Clone, Copy)]
enum LinkOutput {
    Cubin,
    Ptx,
}

fn link(lib: &Library, inputs: &[Vec<u8>], output: LinkOutput, arch: &str) -> Result<Vec<u8>> {
    let create = unsafe { lib.get::<CreateLinker>(b"__nvJitLinkCreate_13_4\0")? };
    let destroy = unsafe { lib.get::<Destroy>(b"__nvJitLinkDestroy_13_4\0")? };
    let add = unsafe { lib.get::<AddCode>(b"__nvJitLinkAddData_13_4\0")? };
    let complete = unsafe { lib.get::<Complete>(b"__nvJitLinkComplete_13_4\0")? };
    let target = CString::new(format!("-arch={arch}"))?;
    let mut options = vec![c"-dlto".as_ptr(), target.as_ptr()];
    if matches!(output, LinkOutput::Ptx) {
        options.push(c"-ptx".as_ptr());
    }
    let mut raw = ptr::null_mut();
    checked("nvJitLinkCreate", unsafe {
        create(&mut raw, options.len() as u32, options.as_ptr())
    })?;
    let linker = Handle(raw, *destroy);
    const LTO_IR: i32 = 3;
    for (index, code) in inputs.iter().enumerate() {
        let name = if index == 0 {
            c"nvrtc_output"
        } else {
            c"lto_online"
        };
        checked("nvJitLinkAddData", unsafe {
            add(linker.0, LTO_IR, code.as_ptr(), code.len(), name.as_ptr())
        })?;
    }
    let status = unsafe { complete(linker.0) };
    if status != 0 {
        let size = unsafe { lib.get::<Size>(b"__nvJitLinkGetErrorLogSize_13_4\0")? };
        let read = unsafe { lib.get::<Read>(b"__nvJitLinkGetErrorLog_13_4\0")? };
        let log = read_output(&linker, *size, *read)?;
        return Err(format!(
            "nvJitLink failed with status {status}\n{}",
            String::from_utf8_lossy(&log)
        )
        .into());
    }
    let (size_symbol, read_symbol): (&[u8], &[u8]) = match output {
        LinkOutput::Cubin => (
            b"__nvJitLinkGetLinkedCubinSize_13_4\0",
            b"__nvJitLinkGetLinkedCubin_13_4\0",
        ),
        LinkOutput::Ptx => (
            b"__nvJitLinkGetLinkedPtxSize_13_4\0",
            b"__nvJitLinkGetLinkedPtx_13_4\0",
        ),
    };
    let size = unsafe { lib.get::<Size>(size_symbol)? };
    let read = unsafe { lib.get::<Read>(read_symbol)? };
    let mut bytes = read_output(&linker, *size, *read)?;
    if matches!(output, LinkOutput::Ptx) && bytes.last() == Some(&0) {
        bytes.pop();
    }
    Ok(bytes)
}

fn open_library(toolkit: &Path, name: &str) -> Result<Library> {
    let path = toolkit.join(name);
    // Keep the toolkit libraries loaded until compilation and linking complete.
    unsafe { Library::new(&path) }
        .map_err(|error| format!("could not load {}: {error}", path.display()).into())
}

fn main() -> Result<()> {
    let args: Vec<_> = std::env::args_os().skip(1).collect();
    let (arch, args) = match args.as_slice() {
        [flag, target, rest @ ..] if flag == "--arch" => {
            (target.to_str().ok_or("invalid architecture")?, rest)
        }
        rest => ("sm_86", rest),
    };
    let (compact, args) = match args {
        [mode, args @ ..] if mode == "--compact-inertia" => (true, args),
        args => (false, args),
    };
    let (publish_factors, emit_linked_ptx, args) = match args {
        [mode, args @ ..] if mode == "--publish-factors" => (true, false, args),
        [mode, args @ ..] if mode == "--emit-linked-ptx" => (false, true, args),
        args => (false, false, args),
    };
    let [toolkit, output, launch, factor, substitution] = args else {
        return Err("usage: sonic_inertia_compile [--arch SM] [--compact-inertia] [--publish-factors | --emit-linked-ptx] <cuda-library-directory> <cubin> <launch.cu> <factor.cu> <substitution.cu>".into());
    };
    let cubin = Path::new(output);
    let ptx = emit_linked_ptx.then(|| cubin.with_extension("ptx"));
    if ptx.as_deref() == Some(cubin) {
        return Err("use a cubin path distinct from the linked PTX output".into());
    }
    let toolkit = Path::new(toolkit);
    let _builtins = open_library(toolkit, "libnvrtc-builtins.so.13.4")?;
    let nvrtc = open_library(toolkit, "libnvrtc.so.13")?;
    let linker = open_library(toolkit, "libnvJitLink.so.13")?;
    let inputs = [
        compile(&nvrtc, Path::new(launch), publish_factors, compact, arch)?,
        compile(&nvrtc, Path::new(factor), false, false, arch)?,
        compile(&nvrtc, Path::new(substitution), false, false, arch)?,
    ];
    fs::write(cubin, link(&linker, &inputs, LinkOutput::Cubin, arch)?)?;
    if let Some(ptx) = ptx {
        fs::write(ptx, link(&linker, &inputs, LinkOutput::Ptx, arch)?)?;
    }
    Ok(())
}
