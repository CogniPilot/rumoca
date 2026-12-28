//! Construct a resident graph from prepared CUDA kernel launches.

mod buffers;
mod conditional;

pub use buffers::CudaBufferGraph;
pub use conditional::{CudaGraphSection, CudaWhileGraph, CudaWhileSection};
use std::{ffi::c_void, ptr};

use super::{CUcontext, CUdeviceptr, CUfunction, CudaDriver, cuda_check};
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
type AddCopy = unsafe extern "C" fn(
    *mut RawNode,
    RawGraph,
    *const RawNode,
    usize,
    *const CopyParams,
    CUcontext,
) -> CUresult;
type AddFill = unsafe extern "C" fn(
    *mut RawNode,
    RawGraph,
    *const RawNode,
    usize,
    *const FillParams,
    CUcontext,
) -> CUresult;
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

// CUDA_MEMCPY3D is two identically laid out endpoints followed by the extent.
#[repr(C)]
#[derive(Default)]
struct CopyEndpoint {
    origin: [usize; 4],
    memory_type: i32,
    host: *mut c_void,
    device: CUdeviceptr,
    array: *mut c_void,
    reserved: *mut c_void,
    pitch: usize,
    height: usize,
}

#[repr(C)]
struct CopyParams {
    source: CopyEndpoint,
    destination: CopyEndpoint,
    extent: [usize; 3],
}

#[repr(C)]
struct FillParams {
    destination: CUdeviceptr,
    pitch: usize,
    value: u32,
    element_bytes: u32,
    width: usize,
    height: usize,
}

struct GraphApi {
    create: Create,
    destroy: Destroy,
    add_kernel: AddKernel,
    add_empty: AddEmpty,
    add_copy: AddCopy,
    add_fill: AddFill,
    instantiate: Instantiate,
    launch: Launch,
    destroy_executable: DestroyExecutable,
}

impl GraphApi {
    fn definition<'d>(&self, driver: &'d CudaDriver) -> Result<GraphDefinition<'d>, CudaError> {
        let mut handle = ptr::null_mut();
        cuda_check(unsafe { (self.create)(&mut handle, 0) }, "cuGraphCreate")?;
        Ok(GraphDefinition {
            handle,
            destroy: self.destroy,
            driver,
        })
    }

    fn executable<'d>(
        &self,
        driver: &'d CudaDriver,
        definition: &GraphDefinition<'_>,
    ) -> Result<CudaGraph<'d>, CudaError> {
        let mut executable = ptr::null_mut();
        cuda_check(
            unsafe { (self.instantiate)(&mut executable, definition.handle, 0) },
            "cuGraphInstantiateWithFlags",
        )?;
        Ok(CudaGraph {
            driver,
            executable,
            launch: self.launch,
            destroy: self.destroy_executable,
        })
    }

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
            add_copy: graph_symbol!("cuGraphAddMemcpyNode"),
            add_fill: graph_symbol!("cuGraphAddMemsetNode"),
            instantiate: graph_symbol!("cuGraphInstantiateWithFlags"),
            launch: graph_symbol!("cuGraphLaunch"),
            destroy_executable: graph_symbol!("cuGraphExecDestroy"),
        })
    }
}

struct GraphDefinition<'d> {
    handle: RawGraph,
    destroy: Destroy,
    driver: &'d CudaDriver,
}

impl Drop for GraphDefinition<'_> {
    fn drop(&mut self) {
        // A rebindable executable can retain its definition beyond capture.
        let _ = self.driver.in_context::<_, CudaError>(|| {
            cuda_check(unsafe { (self.destroy)(self.handle) }, "cuGraphDestroy")
        });
    }
}

/// Value transported according to the generated CUDA kernel ABI.
#[derive(Clone)]
pub enum CudaKernelArgument {
    Address(CUdeviceptr),
    Unsigned(u32),
    Unsigned64(u64),
    Size(usize),
    Float32(f32),
    Float64(f64),
    Boolean(bool),
    /// Native words for a by-value kernel argument with eight-byte alignment.
    /// The caller must supply the complete layout expected by the kernel.
    Aggregate(Box<[u64]>),
}

impl CudaKernelArgument {
    pub(super) fn pointer(&self) -> *mut c_void {
        match self {
            Self::Address(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Unsigned(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Unsigned64(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Size(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Float32(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Float64(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Boolean(value) => ptr::from_ref(value).cast_mut().cast(),
            Self::Aggregate(words) => words.as_ptr().cast_mut().cast(),
        }
    }
}

impl CudaDriver {
    /// Submit a single launch with the same argument storage used for a captured graph.
    ///
    /// # Safety
    /// The arguments must match the kernel ABI. The caller must keep the module,
    /// context, stream and all referenced device allocations live through completion.
    pub unsafe fn enqueue_arguments(
        &self,
        function: CUfunction,
        grid: [u32; 3],
        block: [u32; 3],
        stream: CUstream,
        arguments: &[CudaKernelArgument],
        operation: &'static str,
    ) -> Result<(), CudaError> {
        let mut pointers: Vec<_> = arguments.iter().map(CudaKernelArgument::pointer).collect();
        // SAFETY: CUDA takes a snapshot of each argument on launch. The caller
        // guarantees the argument layout and the lifetime of the device data.
        unsafe { self.enqueue_kernel(function, grid, block, stream, &mut pointers, operation) }
    }
}

/// A bound kernel invocation and its predecessor indices in the prepared order.
#[derive(Clone, Copy)]
pub struct CudaKernelStage<'stage> {
    pub function: CUfunction,
    pub grid: [u32; 3],
    pub block: [u32; 3],
    pub shared_bytes: u32,
    pub arguments: &'stage [CudaKernelArgument],
    pub predecessors: &'stage [usize],
}

/// One ordered GPU operation in a resident deployment.
#[derive(Clone, Copy)]
pub enum CudaGraphStage<'stage> {
    Kernel(CudaKernelStage<'stage>),
    Copy {
        source: CUdeviceptr,
        destination: CUdeviceptr,
        bytes: usize,
        predecessors: &'stage [usize],
    },
    Fill {
        destination: CUdeviceptr,
        byte: u8,
        bytes: usize,
        predecessors: &'stage [usize],
    },
    /// Capture a library operation directly into this graph or loop body.
    /// The callback runs once during construction. Enqueue at least one
    /// operation on the supplied stream and join any auxiliary work back
    /// onto it before returning. Successors wait for the entire capture.
    Capture {
        enqueue: &'stage dyn Fn(CUstream) -> Result<(), CudaError>,
        predecessors: &'stage [usize],
    },
    /// Inline a nonempty sequence of stages with local predecessor indices.
    /// Roots inherit the group's incoming edges. Successors wait for all
    /// leaves. Groups may nest and may appear in a loop, but cannot contain loops.
    Group {
        stages: &'stage [CudaGraphStage<'stage>],
        predecessors: &'stage [usize],
    },
    /// Run the body at least once on each graph launch. Its predecessor
    /// indices are local to the body. Multiple loops may appear in sequence.
    /// A loop cannot be nested because CUDA resets its handle only on launch.
    ///
    /// After every body stage completes, the driver invokes `repeat` with a
    /// CUDA conditional handle prepended to its arguments. The kernel must
    /// set that handle to zero to exit or nonzero to repeat. Its own
    /// predecessor list must be empty.
    While {
        body: &'stage [CudaGraphStage<'stage>],
        repeat: CudaKernelStage<'stage>,
        predecessors: &'stage [usize],
    },
}

impl<'stage> CudaGraphStage<'stage> {
    /// The local dependencies of this operation in its enclosing section.
    pub fn predecessors(&self) -> &'stage [usize] {
        match self {
            Self::Kernel(kernel) => kernel.predecessors,
            Self::Copy { predecessors, .. }
            | Self::Fill { predecessors, .. }
            | Self::Capture { predecessors, .. }
            | Self::Group { predecessors, .. }
            | Self::While { predecessors, .. } => predecessors,
        }
    }

    /// Rebind outer dependencies without changing edges inside groups or loops.
    #[must_use]
    pub fn with_predecessors(&self, predecessors: &'stage [usize]) -> Self {
        let mut stage = *self;
        let edges = match &mut stage {
            Self::Kernel(kernel) => &mut kernel.predecessors,
            Self::Copy { predecessors, .. }
            | Self::Fill { predecessors, .. }
            | Self::Capture { predecessors, .. }
            | Self::Group { predecessors, .. }
            | Self::While { predecessors, .. } => predecessors,
        };
        *edges = predecessors;
        stage
    }
}

/// A CUDA graph executable for a composition with fixed resident buffers.
pub struct CudaGraph<'device> {
    pub(super) driver: &'device CudaDriver,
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
        let stages: Vec<_> = stages.iter().copied().map(CudaGraphStage::Kernel).collect();
        unsafe { self.build_graph(&stages) }
    }

    /// Build a resident graph of kernel launches, device-to-device copies and fills.
    ///
    /// # Safety
    ///
    /// Each module, kernel and allocation belongs to this context and must
    /// remain alive until all launches finish. Arguments must match the kernel
    /// ABI. Copy regions must be valid and disjoint. Dependencies must order
    /// each stage before every consumer of its results. Each loop's repeat
    /// kernel must set the supplied handle and guarantee finite execution.
    /// Capture callbacks must submit capturable operations on the given
    /// stream and keep all libraries and buffers alive through execution.
    pub unsafe fn build_graph(
        &self,
        stages: &[CudaGraphStage<'_>],
    ) -> Result<CudaGraph<'_>, CudaError> {
        unsafe { self.build_graph_sections(&[stages]) }
    }

    /// Build a resident graph whose sections execute in order.
    ///
    /// # Safety
    ///
    /// The requirements of `build_graph` apply with local predecessor
    /// indices in each section. Each section starts after every stage in
    /// the preceding nonempty section.
    pub unsafe fn build_graph_sections(
        &self,
        sections: &[&[CudaGraphStage<'_>]],
    ) -> Result<CudaGraph<'_>, CudaError> {
        let api = GraphApi::load(self)?;
        self.in_context(|| {
            let definition = api.definition(self)?;
            let mut roots = Vec::new();
            for stages in sections.iter().filter(|stages| !stages.is_empty()) {
                roots = append_stages(self, &api, definition.handle, stages, &roots)?;
            }
            api.executable(self, &definition)
        })
    }
}

fn append_stages(
    driver: &CudaDriver,
    api: &GraphApi,
    graph: RawGraph,
    stages: &[CudaGraphStage<'_>],
    roots: &[RawNode],
) -> Result<Vec<RawNode>, CudaError> {
    let mut nodes = Vec::with_capacity(stages.len());
    let mut leaves = vec![true; stages.len()];
    for stage in stages {
        nodes.push(add_stage_with_roots(
            driver, api, graph, stage, &nodes, roots,
        )?);
        // The stage was just validated against the earlier nodes. Waiting
        // for each leaf also waits for every one of its predecessors.
        for &parent in stage.predecessors() {
            leaves[parent] = false;
        }
    }
    Ok(nodes
        .into_iter()
        .zip(leaves)
        .filter_map(|(node, leaf)| leaf.then_some(node))
        .collect())
}

fn add_stage_with_roots(
    driver: &CudaDriver,
    api: &GraphApi,
    graph: RawGraph,
    stage: &CudaGraphStage<'_>,
    nodes: &[RawNode],
    roots: &[RawNode],
) -> Result<RawNode, CudaError> {
    let parents = stage
        .predecessors()
        .iter()
        .map(|&index| {
            nodes
                .get(index)
                .copied()
                .ok_or_else(|| CudaError::InvalidInput {
                    operation: "build_graph",
                    message: format!("graph stage depends on unavailable predecessor {index}"),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let parents = if parents.is_empty() { roots } else { &parents };
    match stage {
        CudaGraphStage::Kernel(kernel) => add_kernel(api, graph, kernel, parents),
        &CudaGraphStage::Copy {
            source,
            destination,
            bytes,
            ..
        } => add_copy(
            driver.ctx,
            api,
            graph,
            parents,
            [source, destination],
            bytes,
        ),
        &CudaGraphStage::Fill {
            destination,
            byte,
            bytes,
            ..
        } => add_fill(driver.ctx, api, graph, parents, destination, byte, bytes),
        &CudaGraphStage::Capture { enqueue, .. } => {
            conditional::append_capture(driver, api, graph, parents, enqueue)
        }
        &CudaGraphStage::Group { stages, .. } => {
            conditional::check_group(stages)?;
            let leaves = append_stages(driver, api, graph, stages, parents)?;
            match leaves.as_slice() {
                [node] => Ok(*node),
                _ => add_empty(api, graph, &leaves),
            }
        }
        &CudaGraphStage::While { body, repeat, .. } => {
            conditional::append_loop(driver, api, graph, parents, body, repeat)
        }
    }
}

fn add_fill(
    context: CUcontext,
    api: &GraphApi,
    graph: RawGraph,
    parents: &[RawNode],
    destination: CUdeviceptr,
    byte: u8,
    bytes: usize,
) -> Result<RawNode, CudaError> {
    let params = FillParams {
        destination,
        pitch: 0,
        value: u32::from(byte),
        element_bytes: 1,
        width: bytes,
        height: 1,
    };
    let mut node = ptr::null_mut();
    cuda_check(
        unsafe {
            (api.add_fill)(
                &mut node,
                graph,
                parents.as_ptr(),
                parents.len(),
                &params,
                context,
            )
        },
        "cuGraphAddMemsetNode",
    )?;
    Ok(node)
}

fn add_copy(
    context: CUcontext,
    api: &GraphApi,
    graph: RawGraph,
    parents: &[RawNode],
    devices: [CUdeviceptr; 2],
    bytes: usize,
) -> Result<RawNode, CudaError> {
    const DEVICE_MEMORY: i32 = 2;
    let endpoint = |device| CopyEndpoint {
        memory_type: DEVICE_MEMORY,
        device,
        pitch: bytes,
        ..CopyEndpoint::default()
    };
    let params = CopyParams {
        source: endpoint(devices[0]),
        destination: endpoint(devices[1]),
        extent: [bytes, 1, 1],
    };
    let mut node = ptr::null_mut();
    cuda_check(
        unsafe {
            (api.add_copy)(
                &mut node,
                graph,
                parents.as_ptr(),
                parents.len(),
                &params,
                context,
            )
        },
        "cuGraphAddMemcpyNode",
    )?;
    Ok(node)
}

fn add_empty(api: &GraphApi, graph: RawGraph, parents: &[RawNode]) -> Result<RawNode, CudaError> {
    let mut node = ptr::null_mut();
    cuda_check(
        unsafe { (api.add_empty)(&mut node, graph, parents.as_ptr(), parents.len()) },
        "cuGraphAddEmptyNode",
    )?;
    Ok(node)
}

impl CudaKernelStage<'_> {
    fn params(&self, arguments: &mut [*mut c_void]) -> KernelParams {
        KernelParams {
            function: self.function.0,
            grid: self.grid,
            block: self.block,
            shared_bytes: self.shared_bytes,
            arguments: arguments.as_mut_ptr(),
            extra: ptr::null_mut(),
            kernel: ptr::null_mut(),
            context: ptr::null_mut(),
        }
    }
}

fn add_kernel(
    api: &GraphApi,
    graph: RawGraph,
    stage: &CudaKernelStage<'_>,
    parents: &[RawNode],
) -> Result<RawNode, CudaError> {
    if stage.grid[0] == 0 {
        return add_empty(api, graph, parents);
    }
    let mut node = ptr::null_mut();
    let mut arguments: Vec<_> = stage
        .arguments
        .iter()
        .map(CudaKernelArgument::pointer)
        .collect();
    let params = stage.params(&mut arguments);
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
        self.driver
            .in_context(|| unsafe { self.enqueue_current(stream) })
    }

    unsafe fn enqueue_current(&self, stream: CUstream) -> Result<(), CudaError> {
        let launch = || unsafe { self.launch_in_context(stream) };
        if let Some(active) = self.driver.calibration.borrow_mut().as_mut() {
            return active.record(self.executable as usize, stream, launch);
        }
        launch()
    }

    // Same safety contract as enqueue, with this graph's context already current.
    pub(super) unsafe fn launch_in_context(&self, stream: CUstream) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.launch)(self.executable, stream.0) },
            "cuGraphLaunch",
        )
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
