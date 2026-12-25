//! Native CUDA graph loop with a stream-captured segment in the body.

use super::{
    CudaGraph, CudaGraphStage, CudaKernelArgument, CudaKernelStage, GraphApi, GraphDefinition,
    RawGraph, RawNode, add_empty, add_kernel, append_stages, cuda_check,
};
use crate::{CUcontext, CUresult, CUstream, CUstreamRaw, CudaDriver, CudaError};
use std::{ffi::c_void, ptr, slice};

type CreateHandle = unsafe extern "C" fn(*mut u64, RawGraph, CUcontext, u32, u32) -> CUresult;
type AddNode = unsafe extern "C" fn(
    *mut RawNode,
    RawGraph,
    *const RawNode,
    *const c_void,
    usize,
    *mut NodeParams,
) -> CUresult;
type BeginCapture = unsafe extern "C" fn(
    CUstreamRaw,
    RawGraph,
    *const RawNode,
    *const c_void,
    usize,
    i32,
) -> CUresult;
type GetCapture = unsafe extern "C" fn(
    CUstreamRaw,
    *mut i32,
    *mut u64,
    *mut RawGraph,
    *mut *const RawNode,
    *mut *const c_void,
    *mut usize,
) -> CUresult;
type EndCapture = unsafe extern "C" fn(CUstreamRaw, *mut RawGraph) -> CUresult;

#[repr(C)]
struct WhileParams {
    handle: u64,
    kind: i32,
    size: u32,
    graphs: *mut RawGraph,
    context: CUcontext,
}

// The remaining union space and reserved fields in CUgraphNodeParams are zero.
#[repr(C)]
struct NodeParams {
    kind: i32,
    reserved0: [i32; 3],
    conditional: WhileParams,
    reserved1: [i64; 25],
    reserved2: i64,
}

struct ConditionalApi {
    handle: CreateHandle,
    node: AddNode,
    begin: BeginCapture,
    info: GetCapture,
    end: EndCapture,
}

impl ConditionalApi {
    fn load(driver: &CudaDriver) -> Result<Self, CudaError> {
        macro_rules! symbol {
            ($name:literal) => {
                *unsafe { driver._lib.get(concat!($name, "\0").as_bytes()) }
                    .map_err(|error| CudaError::MissingSymbol(format!("{}: {error}", $name)))?
            };
        }
        Ok(Self {
            handle: symbol!("cuGraphConditionalHandleCreate"),
            node: symbol!("cuGraphAddNode_v2"),
            begin: symbol!("cuStreamBeginCaptureToGraph"),
            info: symbol!("cuStreamGetCaptureInfo_v3"),
            end: symbol!("cuStreamEndCapture"),
        })
    }

    fn new_handle(
        &self,
        graph: RawGraph,
        context: CUcontext,
        initial: Option<u32>,
    ) -> Result<u64, CudaError> {
        const CU_GRAPH_COND_ASSIGN_DEFAULT: u32 = 1;
        let flags = if initial.is_some() {
            CU_GRAPH_COND_ASSIGN_DEFAULT
        } else {
            0
        };
        let mut handle = 0;
        cuda_check(
            unsafe {
                (self.handle)(
                    &mut handle,
                    graph,
                    context,
                    initial.unwrap_or_default(),
                    flags,
                )
            },
            "cuGraphConditionalHandleCreate",
        )?;
        Ok(handle)
    }

    fn body(
        &self,
        graph: RawGraph,
        context: CUcontext,
        handle: u64,
        parents: &[RawNode],
    ) -> Result<(RawNode, RawGraph), CudaError> {
        let mut node = ptr::null_mut();
        let mut params = NodeParams {
            kind: 13, // CU_GRAPH_NODE_TYPE_CONDITIONAL
            reserved0: [0; 3],
            conditional: WhileParams {
                handle,
                kind: 1, // CU_GRAPH_COND_TYPE_WHILE
                size: 1,
                graphs: ptr::null_mut(),
                context,
            },
            reserved1: [0; 25],
            reserved2: 0,
        };
        cuda_check(
            unsafe {
                (self.node)(
                    &mut node,
                    graph,
                    parents.as_ptr(),
                    ptr::null(),
                    parents.len(),
                    &mut params,
                )
            },
            "cuGraphAddNode_v2 (while)",
        )?;
        Ok((node, unsafe { *params.conditional.graphs }))
    }

    fn frontier(&self, stream: CUstream) -> Result<Vec<RawNode>, CudaError> {
        let mut status = 0;
        let mut dependencies = ptr::null();
        let mut len = 0;
        cuda_check(
            unsafe {
                (self.info)(
                    stream.0,
                    &mut status,
                    ptr::null_mut(),
                    ptr::null_mut(),
                    &mut dependencies,
                    ptr::null_mut(),
                    &mut len,
                )
            },
            "cuStreamGetCaptureInfo_v3",
        )?;
        if status != 1 || len == 0 {
            return Err(CudaError::InvalidInput {
                operation: "capture_graph_section",
                message: "capture must enqueue at least one stage on the provided stream".into(),
            });
        }
        // CUDA owns the dependency array until the next operation on the stream.
        Ok(unsafe { slice::from_raw_parts(dependencies, len) }.to_vec())
    }
}

pub(super) fn check_group(stages: &[CudaGraphStage<'_>]) -> Result<(), CudaError> {
    if stages.is_empty() {
        return Err(CudaError::InvalidInput {
            operation: "build_graph",
            message: "a graph group must contain at least one stage".into(),
        });
    }
    check_body(stages)
}

// A nested default-on-launch handle would remain false after the first inner exit.
fn check_body(stages: &[CudaGraphStage<'_>]) -> Result<(), CudaError> {
    for stage in stages {
        match stage {
            CudaGraphStage::Group { stages, .. } => check_group(stages)?,
            CudaGraphStage::While { .. } => {
                return Err(CudaError::InvalidInput {
                    operation: "build_graph",
                    message: "a while stage cannot appear inside a group or conditional loop body"
                        .into(),
                });
            }
            _ => {}
        }
    }
    Ok(())
}

fn check_loop(stages: &[CudaGraphStage<'_>], repeat: CudaKernelStage<'_>) -> Result<(), CudaError> {
    check_body(stages)?;
    if stages.is_empty()
        || repeat.grid.contains(&0)
        || repeat.block.contains(&0)
        || !repeat.predecessors.is_empty()
    {
        return Err(CudaError::InvalidInput {
            operation: "build_graph",
            message: "while requires a nonempty body and a runnable repeat kernel with no explicit predecessors".into(),
        });
    }
    Ok(())
}

pub(super) fn append_loop(
    driver: &CudaDriver,
    api: &GraphApi,
    graph: RawGraph,
    parents: &[RawNode],
    stages: &[CudaGraphStage<'_>],
    repeat: CudaKernelStage<'_>,
) -> Result<RawNode, CudaError> {
    check_loop(stages, repeat)?;
    let conditional = ConditionalApi::load(driver)?;
    let handle = conditional.new_handle(graph, driver.ctx, Some(1))?;
    let (node, body) = conditional.body(graph, driver.ctx, handle, parents)?;
    let frontier = append_stages(driver, api, body, stages, &[])?;
    condition(api, body, repeat, handle, &frontier)?;
    Ok(node)
}

/// A dependency-ordered graph section. Stage indices are local to a section.
pub enum CudaGraphSection<'stage> {
    Stages(&'stage [CudaGraphStage<'stage>]),
    Capture,
    /// Start both branches at the incoming dependencies and join them at
    /// the next section. Capture ordinals visit the left branch first.
    /// Branches may share inputs but must own disjoint writes.
    Parallel(&'stage [Self], &'stage [Self]),
}

fn check_body_sections(sections: &[CudaGraphSection<'_>]) -> Result<(), CudaError> {
    for section in sections {
        match section {
            CudaGraphSection::Stages(nodes) => check_body(nodes)?,
            CudaGraphSection::Capture => {}
            CudaGraphSection::Parallel(left, right) => {
                check_body_sections(left)?;
                check_body_sections(right)?;
            }
        }
    }
    Ok(())
}

/// A section of the conditional body.
pub type CudaWhileSection<'stage> = CudaGraphSection<'stage>;

/// The two condition kernels receive a graph handle as their first argument.
pub struct CudaWhileGraph<'stage> {
    pub enter: CudaKernelStage<'stage>,
    pub body: &'stage [CudaWhileSection<'stage>],
    pub repeat: CudaKernelStage<'stage>,
    pub exit: CudaKernelStage<'stage>,
}

impl CudaDriver {
    /// Build a graph with explicit stages and stream-captured operations in order.
    ///
    /// # Safety
    /// The context, storage, ABI and execution requirements of `build_graph`
    /// apply to every stage. Capture callbacks receive their ordinal and must
    /// enqueue only capturable operations on the supplied stream. Keep those
    /// operations' buffers, libraries, and modules live through execution.
    pub unsafe fn build_graph_with_capture<E: From<CudaError>>(
        &self,
        sections: &[CudaGraphSection<'_>],
        capture: impl FnMut(usize, CUstream) -> Result<(), E>,
    ) -> Result<CudaGraph<'_>, E> {
        let api = GraphApi::load(self)?;
        let capture_api = ConditionalApi::load(self)?;
        self.in_context(|| {
            let mut graph = ptr::null_mut();
            cuda_check(unsafe { (api.create)(&mut graph, 0) }, "cuGraphCreate")?;
            let definition = GraphDefinition(graph, api.destroy);
            append_sections(self, &api, &capture_api, graph, sections, capture)?;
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

    /// Prepare a single submission containing setup, a conditional loop and its tail.
    /// Setup and loop capture ordinals each start at zero. Setup runs exactly
    /// once per launch, including when the loop condition is initially false.
    ///
    /// # Safety
    /// The requirements of `build_graph_with_capture` apply to the setup.
    /// For the loop and tail, `build_graph` requirements apply with local
    /// predecessor indices. Condition kernels must set the supplied CUDA handle
    /// and guarantee finite execution. Loop captures receive their ordinal and
    /// must enqueue only capturable device operations on the supplied stream.
    /// Keep all buffers, libraries and loaded modules live through execution.
    pub unsafe fn build_while_graph_with_sections<E: From<CudaError>>(
        &self,
        setup: &[CudaGraphSection<'_>],
        stages: &CudaWhileGraph<'_>,
        tail: &[CudaGraphStage<'_>],
        capture_setup: impl FnMut(usize, CUstream) -> Result<(), E>,
        capture: impl FnMut(usize, CUstream) -> Result<(), E>,
    ) -> Result<CudaGraph<'_>, E> {
        check_body_sections(stages.body)?;
        let api = GraphApi::load(self)?;
        let conditional = ConditionalApi::load(self)?;
        self.in_context(|| {
            let mut graph = ptr::null_mut();
            cuda_check(unsafe { (api.create)(&mut graph, 0) }, "cuGraphCreate")?;
            let definition = GraphDefinition(graph, api.destroy);
            let handle = conditional.new_handle(graph, self.ctx, None)?;
            let roots = append_sections(self, &api, &conditional, graph, setup, capture_setup)?;
            let enter = condition(&api, graph, stages.enter, handle, &roots)?;
            let (node, body) = conditional.body(graph, self.ctx, handle, &[enter])?;
            let frontier = append_sections(self, &api, &conditional, body, stages.body, capture)?;
            condition(&api, body, stages.repeat, handle, &frontier)?;
            let exit = add_kernel(&api, graph, &stages.exit, &[node])?;
            append_stages(self, &api, graph, tail, &[exit])?;
            let mut executable = ptr::null_mut();
            cuda_check(
                unsafe { (api.instantiate)(&mut executable, definition.0, 0) },
                "cuGraphInstantiateWithFlags (while)",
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

fn append_sections<E: From<CudaError>>(
    driver: &CudaDriver,
    api: &GraphApi,
    conditional: &ConditionalApi,
    graph: RawGraph,
    sections: &[CudaGraphSection<'_>],
    mut capture: impl FnMut(usize, CUstream) -> Result<(), E>,
) -> Result<Vec<RawNode>, E> {
    let mut ordinal = 0;
    walk_sections(sections, Vec::new(), &mut |nodes, parents| {
        if let Some(nodes) = nodes {
            return Ok(append_stages(driver, api, graph, nodes, parents)?);
        }
        let captured = capture_section(driver, conditional, graph, parents, |stream| {
            capture(ordinal, stream)
        })?;
        ordinal += 1;
        Ok(captured)
    })
}

// CUDA owns the nodes. A frontier describes dependencies, never host-side waits.
fn walk_sections<E>(
    sections: &[CudaGraphSection<'_>],
    mut frontier: Vec<RawNode>,
    append: &mut impl FnMut(Option<&[CudaGraphStage<'_>]>, &[RawNode]) -> Result<Vec<RawNode>, E>,
) -> Result<Vec<RawNode>, E> {
    for section in sections {
        match section {
            CudaGraphSection::Stages(stages) if !stages.is_empty() => {
                frontier = append(Some(stages), &frontier)?;
            }
            CudaGraphSection::Stages(_) => {}
            CudaGraphSection::Capture => frontier = append(None, &frontier)?,
            CudaGraphSection::Parallel(left, right) => {
                let mut a = walk_sections(left, frontier.clone(), append)?;
                let b = walk_sections(right, frontier.clone(), append)?;
                if a == frontier {
                    frontier = b;
                } else if b != frontier {
                    a.extend(b);
                    frontier = a;
                } else {
                    frontier = a;
                }
            }
        }
    }
    Ok(frontier)
}

pub(super) fn append_capture(
    driver: &CudaDriver,
    api: &GraphApi,
    graph: RawGraph,
    parents: &[RawNode],
    enqueue: &dyn Fn(CUstream) -> Result<(), CudaError>,
) -> Result<RawNode, CudaError> {
    let capture_api = ConditionalApi::load(driver)?;
    let frontier = capture_section(driver, &capture_api, graph, parents, enqueue)?;
    capture_completion(parents, &frontier, |nodes| add_empty(api, graph, nodes))
}

fn capture_completion(
    parents: &[RawNode],
    frontier: &[RawNode],
    join: impl FnOnce(&[RawNode]) -> Result<RawNode, CudaError>,
) -> Result<RawNode, CudaError> {
    // A stream with no new work may still report its initial dependencies.
    if frontier.iter().all(|node| parents.contains(node)) {
        return Err(CudaError::InvalidInput {
            operation: "build_graph",
            message: "capture did not enqueue work on the provided stream".into(),
        });
    }
    // A stage has one index in its enclosing graph even when the library
    // returns multiple dependencies on the capture stream.
    match frontier {
        [node] => Ok(*node),
        nodes => join(nodes),
    }
}

fn capture_section<E: From<CudaError>>(
    driver: &CudaDriver,
    api: &ConditionalApi,
    graph: RawGraph,
    dependencies: &[RawNode],
    capture: impl FnOnce(CUstream) -> Result<(), E>,
) -> Result<Vec<RawNode>, E> {
    let stream = driver.stream_create()?;
    let result = (|| -> Result<Vec<RawNode>, E> {
        const RELAXED: i32 = 2;
        cuda_check(
            unsafe {
                (api.begin)(
                    stream.0,
                    graph,
                    dependencies.as_ptr(),
                    ptr::null(),
                    dependencies.len(),
                    RELAXED,
                )
            },
            "cuStreamBeginCaptureToGraph",
        )?;
        let captured = capture(stream).and_then(|()| Ok(api.frontier(stream)?));
        let mut returned = ptr::null_mut();
        let ended = cuda_check(
            unsafe { (api.end)(stream.0, &mut returned) },
            "cuStreamEndCapture",
        );
        let captured = captured?;
        ended?;
        Ok(captured)
    })();
    let destroyed = driver.stream_destroy(stream);
    let captured = result?;
    destroyed?;
    Ok(captured)
}

fn condition(
    api: &GraphApi,
    graph: RawGraph,
    stage: CudaKernelStage<'_>,
    handle: u64,
    parents: &[RawNode],
) -> Result<RawNode, CudaError> {
    let mut arguments = vec![CudaKernelArgument::Unsigned64(handle)];
    arguments.extend_from_slice(stage.arguments);
    add_kernel(
        api,
        graph,
        &CudaKernelStage {
            arguments: &arguments,
            ..stage
        },
        parents,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn repeat() -> CudaKernelStage<'static> {
        CudaKernelStage {
            function: crate::CUfunction(ptr::null_mut()),
            grid: [1; 3],
            block: [1; 3],
            shared_bytes: 0,
            arguments: &[CudaKernelArgument::Address(16)],
            predecessors: &[],
        }
    }

    #[test]
    fn captures_join_after_both_paths_and_skip_empty_branches() {
        use CudaGraphSection::{Capture, Parallel, Stages};
        let nodes = [CudaGraphStage::Kernel(repeat())];
        let sections = [
            Stages(&nodes),
            Parallel(&[Stages(&nodes), Capture], &[Capture, Stages(&nodes)]),
            Parallel(&[Stages(&[])], &[Capture]),
            Stages(&nodes),
        ];
        let mut steps = Vec::new();
        let result = walk_sections(&sections, Vec::new(), &mut |stages, parents| {
            let parents = parents.iter().map(|p| p.addr()).collect::<Vec<_>>();
            steps.push((stages.is_none(), parents));
            Ok::<_, ()>(vec![ptr::without_provenance_mut(steps.len())])
        })
        .unwrap();
        assert_eq!(result[0].addr(), 7);
        assert_eq!(
            steps,
            [
                (false, vec![]),
                (false, vec![1]),
                (true, vec![2]),
                (true, vec![1]),
                (false, vec![4]),
                (true, vec![3, 5]),
                (false, vec![6]),
            ]
        );
    }

    #[test]
    fn capture_waits_for_all_recorded_operations() {
        let [parent, a, b, joined] = [1, 2, 3, 4].map(ptr::without_provenance_mut);
        let single = capture_completion(&[parent], &[a], |_| unreachable!()).unwrap();
        assert_eq!(single, a);
        let last = capture_completion(&[parent], &[a, b], |nodes| {
            assert_eq!(nodes, &[a, b]);
            Ok(joined)
        })
        .unwrap();
        assert_eq!(last, joined);
        assert!(capture_completion(&[parent], &[parent], |_| unreachable!()).is_err());
        assert!(capture_completion(&[], &[], |_| unreachable!()).is_err());
    }

    #[test]
    fn nested_groups_keep_their_local_edges_when_rebound() {
        let root = CudaGraphStage::Kernel(repeat());
        let inner = [root, root.with_predecessors(&[0])];
        let outer = [
            root,
            CudaGraphStage::Group {
                stages: &inner,
                predecessors: &[0],
            },
            root.with_predecessors(&[1]),
        ];
        let group = CudaGraphStage::Group {
            stages: &outer,
            predecessors: &[],
        };
        let moved = group.with_predecessors(&[3, 5]);
        assert!(group.predecessors().is_empty());
        assert_eq!(moved.predecessors(), &[3, 5]);
        assert!(check_loop(&[group], repeat()).is_ok());
        let CudaGraphStage::Group { stages, .. } = moved else {
            unreachable!()
        };
        assert!(stages[0].predecessors().is_empty());
        assert_eq!(stages[1].predecessors(), &[0]);
        assert_eq!(stages[2].predecessors(), &[1]);
        let CudaGraphStage::Group { stages: nested, .. } = stages[1] else {
            unreachable!()
        };
        assert!(nested[0].predecessors().is_empty());
        assert_eq!(nested[1].predecessors(), &[0]);
    }

    #[test]
    fn groups_reject_empty_children_and_hidden_loops() {
        let body = [CudaGraphStage::Kernel(repeat())];
        let invalid = [
            CudaGraphStage::Group {
                stages: &[],
                predecessors: &[],
            },
            CudaGraphStage::While {
                body: &body,
                repeat: repeat(),
                predecessors: &[],
            },
        ];
        for stage in invalid {
            let group = [CudaGraphStage::Group {
                stages: std::slice::from_ref(&stage),
                predecessors: &[],
            }];
            assert!(check_group(&group).is_err());
            assert!(check_loop(&group, repeat()).is_err());
            assert!(check_body_sections(&[CudaGraphSection::Stages(&group)]).is_err());
        }
    }

    #[test]
    fn consecutive_loops_preserve_local_dependencies() {
        let body = [
            CudaGraphStage::Fill {
                destination: 8,
                byte: 0,
                bytes: 4,
                predecessors: &[],
            },
            CudaGraphStage::Copy {
                source: 8,
                destination: 16,
                bytes: 4,
                predecessors: &[0],
            },
            CudaGraphStage::Capture {
                enqueue: &|_| unreachable!("capture only runs while constructing a CUDA graph"),
                predecessors: &[1],
            },
        ];
        let first = CudaGraphStage::While {
            body: &body,
            repeat: repeat(),
            predecessors: &[],
        };
        let second = first.with_predecessors(&[0]);
        assert!(first.predecessors().is_empty());
        assert_eq!(second.predecessors(), &[0]);
        for stage in [first, second] {
            let CudaGraphStage::While { body, repeat, .. } = stage else {
                unreachable!()
            };
            assert!(check_loop(body, repeat).is_ok());
            assert!(body[0].predecessors().is_empty());
            assert_eq!(body[1].predecessors(), &[0]);
            assert_eq!(body[2].predecessors(), &[1]);
        }
        assert!(check_loop(&[first], repeat()).is_err());
        assert!(
            check_body_sections(&[CudaGraphSection::Parallel(
                &[],
                &[CudaGraphSection::Stages(&[first])],
            )])
            .is_err()
        );
    }

    #[test]
    fn loop_rejects_missing_work_and_disabled_condition() {
        let body = [CudaGraphStage::Kernel(repeat())];
        assert!(check_loop(&[], repeat()).is_err());
        let mut check = repeat();
        check.grid[0] = 0;
        assert!(check_loop(&body, check).is_err());
        check = repeat();
        check.predecessors = &[0];
        assert!(check_loop(&body, check).is_err());
    }
}
