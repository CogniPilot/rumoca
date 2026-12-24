//! Construct a resident graph from prepared CUDA kernel launches.

use std::{ffi::c_void, ptr};

use super::{CUdeviceptr, CUfunction, CudaDriver, cuda_check};
use crate::CudaError;
use crate::{CUfunctionRaw, CUresult, CUstream, CUstreamRaw};

type RawGraph = *mut c_void;
type RawNode = *mut c_void;
type RawExecutable = *mut c_void;
type Create = unsafe extern "C" fn(*mut RawGraph, u32) -> CUresult;
type Destroy = unsafe extern "C" fn(RawGraph) -> CUresult;
type AddKernel = unsafe extern "C" fn(
    *mut RawNode,
    RawGraph,
    *const RawNode,
    usize,
    *const KernelParams,
) -> CUresult;
type AddEmpty = unsafe extern "C" fn(*mut RawNode, RawGraph, *const RawNode, usize) -> CUresult;
type Instantiate = unsafe extern "C" fn(*mut RawExecutable, RawGraph, u64) -> CUresult;
type Launch = unsafe extern "C" fn(RawExecutable, CUstreamRaw) -> CUresult;
type DestroyExecutable = unsafe extern "C" fn(RawExecutable) -> CUresult;

#[repr(C)]
struct KernelParams {
    function: CUfunctionRaw,
    grid: [u32; 3],
    block: [u32; 3],
    shared_bytes: u32,
    arguments: *mut *mut c_void,
    extra: *mut *mut c_void,
    kernel: *mut c_void,
    context: *mut c_void,
}

struct GraphApi {
    create: Create,
    destroy: Destroy,
    add_kernel: AddKernel,
    add_empty: AddEmpty,
    instantiate: Instantiate,
    launch: Launch,
    destroy_executable: DestroyExecutable,
}

impl GraphApi {
    fn load(driver: &CudaDriver) -> Result<Self, CudaError> {
        macro_rules! graph_symbol {
            ($name:literal) => {{
                // Driver retains the library for the lifetime of each graph.
                *unsafe { driver._lib.get(concat!($name, "\0").as_bytes()) }
                    .map_err(|error| CudaError::MissingSymbol(format!("{}: {error}", $name)))?
            }};
        }
        Ok(Self {
            create: graph_symbol!("cuGraphCreate"),
            destroy: graph_symbol!("cuGraphDestroy"),
            add_kernel: graph_symbol!("cuGraphAddKernelNode_v2"),
            add_empty: graph_symbol!("cuGraphAddEmptyNode"),
            instantiate: graph_symbol!("cuGraphInstantiateWithFlags"),
            launch: graph_symbol!("cuGraphLaunch"),
            destroy_executable: graph_symbol!("cuGraphExecDestroy"),
        })
    }
}

struct GraphDefinition(RawGraph, Destroy);

impl Drop for GraphDefinition {
    fn drop(&mut self) {
        // The definition is scoped to the current driver's context.
        unsafe { (self.1)(self.0) };
    }
}

/// Value transported according to the generated CUDA kernel ABI.
pub enum CudaKernelArgument {
    Address(CUdeviceptr),
    Unsigned(u32),
    Size(usize),
}

impl CudaKernelArgument {
    pub(super) fn pointer(&self) -> *mut c_void {
        match self {
            Self::Address(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Unsigned(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Size(value) => ptr::from_ref(value).cast_mut().cast(),
        }
    }
}

/// A bound kernel invocation and its predecessor indices in the prepared order.
pub struct CudaKernelStage<'stage> {
    pub function: CUfunction,
    pub grid: [u32; 3],
    pub block: [u32; 3],
    pub shared_bytes: u32,
    pub arguments: &'stage [CudaKernelArgument],
    pub predecessors: &'stage [usize],
}

/// A CUDA graph executable for a composition with fixed resident buffers.
pub struct CudaGraph<'device> {
    driver: &'device CudaDriver,
    executable: RawExecutable,
    launch: Launch,
    destroy: DestroyExecutable,
}

impl CudaDriver {
    /// Build a resident graph from the prepared kernel order and dependencies.
    ///
    /// # Safety
    ///
    /// Each kernel and buffer must belong to this context. The arguments must
    /// match the generated ABI. Modules and all device buffers must stay alive
    /// through graph execution, with all accesses ordered by the caller.
    /// Dependencies must cover each producer whose output the stage reads.
    pub unsafe fn build_kernel_graph(
        &self,
        stages: &[CudaKernelStage<'_>],
    ) -> Result<CudaGraph<'_>, CudaError> {
        let api = GraphApi::load(self)?;
        self.in_context(|| {
            let mut handle = ptr::null_mut();
            cuda_check(unsafe { (api.create)(&mut handle, 0) }, "cuGraphCreate")?;
            let definition = GraphDefinition(handle, api.destroy);
            let mut nodes = Vec::with_capacity(stages.len());
            for stage in stages {
                let node = add_stage(&api, handle, stage, &nodes)?;
                nodes.push(node);
            }
            let mut executable = ptr::null_mut();
            cuda_check(
                unsafe { (api.instantiate)(&mut executable, definition.0, 0) },
                "cuGraphInstantiateWithFlags",
            )?;
            Ok(CudaGraph {
                driver: self,
                executable,
                launch: api.launch,
                destroy: api.destroy_executable,
            })
        })
    }
}

fn add_stage(
    api: &GraphApi,
    graph: RawGraph,
    stage: &CudaKernelStage<'_>,
    nodes: &[RawNode],
) -> Result<RawNode, CudaError> {
    let parents = stage
        .predecessors
        .iter()
        .map(|&index| {
            nodes
                .get(index)
                .copied()
                .ok_or_else(|| CudaError::InvalidInput {
                    operation: "build_kernel_graph",
                    message: format!("graph stage depends on unavailable predecessor {index}"),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let mut node = ptr::null_mut();
    if stage.grid[0] == 0 {
        cuda_check(
            unsafe { (api.add_empty)(&mut node, graph, parents.as_ptr(), parents.len()) },
            "cuGraphAddEmptyNode",
        )?;
        return Ok(node);
    }
    let mut arguments: Vec<_> = stage
        .arguments
        .iter()
        .map(CudaKernelArgument::pointer)
        .collect();
    let params = KernelParams {
        function: stage.function.0,
        grid: stage.grid,
        block: stage.block,
        shared_bytes: stage.shared_bytes,
        arguments: arguments.as_mut_ptr(),
        extra: ptr::null_mut(),
        kernel: ptr::null_mut(),
        context: ptr::null_mut(),
    };
    // CUDA copies each kernel parameter value on successful node creation.
    cuda_check(
        unsafe { (api.add_kernel)(&mut node, graph, parents.as_ptr(), parents.len(), &params) },
        "cuGraphAddKernelNode",
    )?;
    Ok(node)
}

impl CudaGraph<'_> {
    /// Enqueue another execution on resident buffers.
    ///
    /// # Safety
    ///
    /// The stream must belong to the graph's CUDA context. The caller must
    /// coordinate accesses to resident buffers and finish before freeing them.
    pub unsafe fn enqueue(&self, stream: CUstream) -> Result<(), CudaError> {
        self.driver.in_context(|| {
            cuda_check(
                unsafe { (self.launch)(self.executable, stream.0) },
                "cuGraphLaunch",
            )
        })
    }
}

impl Drop for CudaGraph<'_> {
    fn drop(&mut self) {
        let _ = self.driver.in_context::<_, CudaError>(|| {
            cuda_check(
                unsafe { (self.destroy)(self.executable) },
                "cuGraphExecDestroy",
            )
        });
    }
}
