// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the independently built scatter kernels to reference CUDA graph nodes.

#[path = "standalone_scatter_graph/driver.rs"]
mod driver;
#[path = "standalone_scatter_graph/entries.rs"]
mod entries;
#[path = "standalone_scatter_graph/library.rs"]
pub(crate) mod library;

use driver::{Driver, KernelParams, Module};
use entries::{Entry, entry};
use library::Handle;
use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
    ffi::{CStr, CString, OsStr, c_char},
    io,
    os::unix::ffi::OsStrExt,
    path::Path,
    process::Command,
    ptr, slice,
};

thread_local! {
    static LAST_ERROR: RefCell<CString> = RefCell::new(CString::default());
}

fn error(message: io::Error) {
    LAST_ERROR.with(|slot| {
        *slot.borrow_mut() =
            CString::new(message.to_string().replace('\0', "")).unwrap_or_default();
    });
}

struct BoundKernel {
    function: Handle,
    threads: u32,
}

pub struct ScatterGraph {
    kernels: BTreeMap<String, BoundKernel>,
    _modules: Vec<Module>,
    driver: Driver,
}

#[repr(C)]
#[derive(Default, Debug)]
pub struct ScatterCounts {
    pub radix: usize,
    pub reduce_init: usize,
    pub reduction: usize,
    pub publication: usize,
    pub record_index: usize,
    pub counter_scan_init: usize,
    pub counter_scan: usize,
    pub counter_prepare: usize,
    pub counter_publish: usize,
    pub counter_writeback: usize,
    pub counter_validate: usize,
    pub buffer_fill: usize,
    pub strided_scan_init: usize,
    pub strided_scan: usize,
}

impl ScatterCounts {
    fn record(&mut self, entry: &Entry<'_>) {
        let count = match entry.key {
            "binned init" => &mut self.reduce_init,
            "binned scalar" | "binned component" => &mut self.reduction,
            "apply_binned_float_scalar" | "apply_binned_float_component" => &mut self.publication,
            "init_record_indices_kernel" => &mut self.record_index,
            "counter scan init" => &mut self.counter_scan_init,
            "counter scan" => &mut self.counter_scan,
            "make_counter_prefix_states_kernel" => &mut self.counter_prepare,
            "scatter_counter_prefixes_kernel" => &mut self.counter_publish,
            "writeback_counter_totals_kernel" => &mut self.counter_writeback,
            "validate_counter_replay_kernel" => &mut self.counter_validate,
            "buffer fill i32" | "buffer fill i64" => &mut self.buffer_fill,
            "strided scan init" => &mut self.strided_scan_init,
            "strided exclusive scan" | "strided inclusive scan" => &mut self.strided_scan,
            _ => &mut self.radix,
        };
        *count += 1;
    }
}

fn symbol_names(readelf: &Path, cubin: &Path) -> io::Result<BTreeSet<String>> {
    let output = Command::new(readelf).arg("-Ws").arg(cubin).output()?;
    if !output.status.success() {
        return Err(io::Error::other(format!(
            "cannot read CUDA entries from {}",
            cubin.display()
        )));
    }
    let text = std::str::from_utf8(&output.stdout).map_err(io::Error::other)?;
    Ok(text
        .lines()
        .filter_map(|line| {
            let mut fields = line.split_whitespace();
            let zero = fields.nth(1)?.bytes().all(|byte| byte == b'0');
            let size = fields.next()?;
            (zero && size != "0" && fields.next()? == "FUNC")
                .then(|| fields.last())
                .flatten()
        })
        .map(str::to_owned)
        .collect())
}

impl ScatterGraph {
    pub(crate) fn load(paths: &[&Path], readelf: &Path) -> io::Result<Self> {
        let driver = Driver::load()?;
        let mut kernels = BTreeMap::new();
        let mut modules = Vec::new();
        for cubin in paths {
            let module = driver.module(cubin)?;
            for name in symbol_names(readelf, cubin)? {
                let Some(entry) = entry(&name) else { continue };
                let kernel = BoundKernel {
                    function: driver.function(&module, &name)?,
                    threads: entry.threads,
                };
                if kernels.insert(entry.key.to_owned(), kernel).is_some() {
                    return Err(io::Error::other(format!(
                        "duplicate scatter entry {}",
                        entry.key
                    )));
                }
            }
            modules.push(module);
        }
        for required in [
            "binned scalar",
            "binned component",
            "binned init",
            "apply_binned_float_scalar",
            "apply_binned_float_component",
            "init_record_indices_kernel",
            "counter scan",
            "counter scan init",
        ] {
            if !kernels.contains_key(required) {
                return Err(io::Error::other(format!(
                    "missing scatter entry {required}"
                )));
            }
        }
        let integer_buffers = [
            "buffer fill i32",
            "buffer fill i64",
            "strided scan init",
            "strided exclusive scan",
            "strided inclusive scan",
        ];
        let found = integer_buffers
            .iter()
            .filter(|&&entry| kernels.contains_key(entry))
            .count();
        if ![0, integer_buffers.len()].contains(&found) || kernels.len() != 20 + found {
            return Err(io::Error::other(format!(
                "incomplete scatter and Integer buffer inventory of {} entries",
                kernels.len()
            )));
        }
        Ok(Self {
            kernels,
            _modules: modules,
            driver,
        })
    }

    fn replacements(
        &self,
        graphs: &[Handle],
    ) -> io::Result<(ScatterCounts, Vec<(Handle, KernelParams)>)> {
        let mut counts = ScatterCounts::default();
        let mut updates = Vec::new();
        let mut seen = BTreeSet::new();
        for &graph in graphs {
            if graph.is_null() || !seen.insert(graph) {
                continue;
            }
            for node in self.driver.nodes(graph)? {
                let Some(mut params) = self.driver.params(node)? else {
                    continue;
                };
                let name = self.driver.name(&params)?;
                let Some(entry) = entry(name) else { continue };
                let Some(kernel) = self.kernels.get(entry.key) else {
                    continue;
                };
                if params.grid[1..] != [1, 1]
                    || params.block != [kernel.threads, 1, 1]
                    || params.shared_bytes != 0
                    || params.arguments.is_null()
                    || !params.extra.is_null()
                {
                    return Err(io::Error::other(format!(
                        "unexpected {} launch: grid {:?}, block {:?}, shared {}, expected block [{}, 1, 1]",
                        entry.key, params.grid, params.block, params.shared_bytes, kernel.threads
                    )));
                }
                self.driver
                    .validate_parameters(&params, kernel.function)
                    .map_err(|error| io::Error::other(format!("{}: {error}", entry.key)))?;
                params.func = kernel.function;
                params.kernel = ptr::null_mut();
                params.context = ptr::null_mut();
                updates.push((node, params));
                counts.record(&entry);
            }
        }
        if counts.publication == 0
            || counts.publication != counts.reduction
            || counts.reduction != counts.reduce_init
            || counts.strided_scan_init != counts.strided_scan
            || counts.radix == 0
        {
            return Err(io::Error::other(
                "expected complete binned sort, reduction and publication groups",
            ));
        }
        Ok((counts, updates))
    }

    pub(crate) fn replace(&self, graphs: &[Handle]) -> io::Result<ScatterCounts> {
        let (counts, updates) = self.replacements(graphs)?;
        for (node, params) in updates {
            self.driver.set_params(node, &params)?;
        }
        Ok(counts)
    }
}

/// # Safety
/// Arguments are non-null NUL-terminated filesystem paths. The calling thread
/// must have an active CUDA context.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_scatter_open(
    radix: *const c_char,
    counter: *const c_char,
    reduce: *const c_char,
    publish: *const c_char,
    readelf: *const c_char,
) -> *mut ScatterGraph {
    let [radix, counter, reduce, publish, readelf] = [radix, counter, reduce, publish, readelf]
        .map(|raw| Path::new(OsStr::from_bytes(unsafe { CStr::from_ptr(raw) }.to_bytes())));
    match ScatterGraph::load(&[radix, counter, reduce, publish], readelf) {
        Ok(deployment) => Box::into_raw(Box::new(deployment)),
        Err(message) => {
            error(message);
            ptr::null_mut()
        }
    }
}

/// # Safety
/// The caller must supply a live deployment, an array of mutable CUDA graph
/// handles, and writable storage for the counts. The deployment must outlive
/// the graph executables. Discard any graph whose update fails.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_scatter_replace(
    deployment: *const ScatterGraph,
    graphs: *const Handle,
    count: usize,
    result: *mut ScatterCounts,
) -> i32 {
    let deployment = unsafe { &*deployment };
    let graphs = unsafe { slice::from_raw_parts(graphs, count) };
    match deployment.replace(graphs) {
        Ok(counts) => {
            unsafe { result.write(counts) };
            0
        }
        Err(message) => {
            error(message);
            1
        }
    }
}

/// # Safety
/// The pointer must come from this library's open call and must be live.
/// All launches that use the deployment must have completed.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_scatter_close(deployment: *mut ScatterGraph) {
    unsafe { drop(Box::from_raw(deployment)) };
}

#[unsafe(no_mangle)]
pub extern "C" fn rumoca_scatter_last_error() -> *const c_char {
    LAST_ERROR.with(|message| message.borrow().as_ptr())
}
