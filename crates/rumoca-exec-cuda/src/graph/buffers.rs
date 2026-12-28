// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Change caller-owned buffers while keeping the graph and its device scratch.

use super::{
    CUdeviceptr, CUfunction, CUresult, CUstream, CudaDriver, CudaError, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage, GraphApi, GraphDefinition, KernelParams,
    RawExecutable, RawNode, add_stage_with_roots, cuda_check,
};
use std::ffi::c_void;

type SetParams = unsafe extern "C" fn(RawExecutable, RawNode, *const KernelParams) -> CUresult;

fn invalid(message: &'static str) -> CudaError {
    CudaError::InvalidInput {
        operation: "CUDA buffer graph",
        message: message.into(),
    }
}

fn check_addresses(addresses: &[CUdeviceptr], count: usize) -> Result<(), CudaError> {
    if count == 0 || addresses.len() != count || addresses.contains(&0) {
        return Err(invalid("expected one non-null address per buffer"));
    }
    Ok(())
}

// Resolve placeholders once. Integer values and pointers embedded in arbitrary
// aggregates do not participate, even when their bits happen to match.
fn bindings(
    stages: &[CudaKernelStage<'_>],
    addresses: &[CUdeviceptr],
) -> Result<Vec<Vec<(usize, usize)>>, CudaError> {
    check_addresses(addresses, addresses.len())?;
    let mut used = vec![false; addresses.len()];
    let mut bindings = Vec::with_capacity(stages.len());
    for stage in stages {
        let mut slots = Vec::new();
        let arguments = if stage.grid[0] == 0 {
            &[]
        } else {
            stage.arguments
        };
        for (index, arg) in arguments.iter().enumerate() {
            if let Arg::Address(ptr) = arg
                && let Some(slot) = addresses.iter().position(|addr| addr == ptr)
            {
                used[slot] = true;
                slots.push((index, slot));
            }
        }
        bindings.push(slots);
    }
    if used.contains(&false) {
        return Err(invalid("unused or duplicate buffer placeholder"));
    }
    Ok(bindings)
}

struct Update {
    node: RawNode,
    function: CUfunction,
    grid: [u32; 3],
    block: [u32; 3],
    shared_bytes: u32,
    arguments: Vec<Arg>,
    slots: Vec<(usize, usize)>,
}

impl Update {
    fn bind(
        &mut self,
        buffers: &[CUdeviceptr],
        pointers: &mut Vec<*mut c_void>,
        set: SetParams,
        exec: RawExecutable,
    ) -> Result<(), CudaError> {
        for &(index, slot) in &self.slots {
            self.arguments[index] = Arg::Address(buffers[slot]);
        }
        let stage = CudaKernelStage {
            function: self.function,
            grid: self.grid,
            block: self.block,
            shared_bytes: self.shared_bytes,
            arguments: &self.arguments,
            predecessors: &[],
        };
        pointers.extend(stage.arguments.iter().map(Arg::pointer));
        let params = stage.params(pointers);
        // SAFETY: the original node and module are retained. CUDA copies the
        // values during this call and preserves already submitted launches.
        let result = unsafe { set(exec, self.node, &params) };
        pointers.clear();
        cuda_check(result, "cuGraphExecKernelNodeSetParams")
    }
}

/// An executable kernel graph with designated address arguments. Its
/// topology, launches, other arguments and device allocations stay fixed.
pub struct CudaBufferGraph<'d> {
    graph: CudaGraph<'d>,
    // The update API needs the original nodes throughout the executable's life.
    _definition: GraphDefinition<'d>,
    set: SetParams,
    count: usize,
    updates: Vec<Update>,
    pointers: Vec<*mut c_void>,
}

fn build_nodes(
    driver: &CudaDriver,
    api: &GraphApi,
    definition: &GraphDefinition<'_>,
    stages: &[CudaKernelStage<'_>],
    bindings: Vec<Vec<(usize, usize)>>,
) -> Result<Vec<Update>, CudaError> {
    let mut nodes = Vec::with_capacity(stages.len());
    let mut updates = Vec::new();
    for (&stage, slots) in stages.iter().zip(bindings) {
        let op = CudaGraphStage::Kernel(stage);
        let node = add_stage_with_roots(driver, api, definition.handle, &op, &nodes, &[])?;
        nodes.push(node);
        if !slots.is_empty() {
            updates.push(Update {
                node,
                function: stage.function,
                grid: stage.grid,
                block: stage.block,
                shared_bytes: stage.shared_bytes,
                arguments: stage.arguments.to_vec(),
                slots,
            });
        }
    }
    Ok(updates)
}

impl CudaDriver {
    /// Identify each external buffer by its initial address. Every direct
    /// address argument with that value will refer to the same binding.
    ///
    /// # Safety
    /// The requirements of [Self::build_kernel_graph] apply. The placeholders
    /// must be distinct, non-null and used only as direct address arguments.
    /// No stage may rely on an implicit offset or an alias of such a buffer.
    pub unsafe fn build_buffer_graph(
        &self,
        stages: &[CudaKernelStage<'_>],
        addresses: &[CUdeviceptr],
    ) -> Result<CudaBufferGraph<'_>, CudaError> {
        let bindings = bindings(stages, addresses)?;
        let api = GraphApi::load(self)?;
        // SAFETY: the driver's library outlives the graph. The v2 symbol uses
        // the same kernel parameter layout as cuGraphAddKernelNode_v2.
        let set = *unsafe {
            self._lib
                .get::<SetParams>(b"cuGraphExecKernelNodeSetParams_v2\0")
        }
        .map_err(|e| CudaError::MissingSymbol(e.to_string()))?;
        self.in_context(|| {
            let definition = api.definition(self)?;
            let updates = build_nodes(self, &api, &definition, stages, bindings)?;
            let capacity = updates.iter().map(|u| u.arguments.len()).max().unwrap_or(0);
            Ok(CudaBufferGraph {
                graph: api.executable(self, &definition)?,
                _definition: definition,
                set,
                count: addresses.len(),
                updates,
                pointers: Vec::with_capacity(capacity),
            })
        })
    }
}

impl CudaBufferGraph<'_> {
    /// Substitute the given buffers in placeholder order for this submission.
    ///
    /// # Safety
    /// The stream, allocations and modules must satisfy [CudaGraph::enqueue].
    /// Each replacement has the original argument's shape, type, alignment,
    /// ownership and access rights and stays live until this launch completes.
    pub unsafe fn enqueue(
        &mut self,
        stream: CUstream,
        buffers: &[CUdeviceptr],
    ) -> Result<(), CudaError> {
        check_addresses(buffers, self.count)?;
        self.graph.driver.in_context(|| {
            // Refresh every binding before launch, including after a failed update.
            for node in &mut self.updates {
                node.bind(buffers, &mut self.pointers, self.set, self.graph.executable)?;
            }
            // SAFETY: this graph's context is current, and all updates succeeded.
            unsafe { self.graph.enqueue_current(stream) }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{Arg, CUfunction, CudaKernelStage, bindings, check_addresses};
    use std::ptr;

    fn stage(arguments: &[Arg]) -> CudaKernelStage<'_> {
        CudaKernelStage {
            function: CUfunction(ptr::null_mut()),
            arguments,
            grid: [1; 3],
            block: [32, 1, 1],
            shared_bytes: 0,
            predecessors: &[],
        }
    }

    #[test]
    fn bind_all_direct_uses_but_preserve_same_valued_constants_and_private_storage() {
        let input = [
            Arg::Address(64),
            Arg::Address(128),
            Arg::Address(64),
            Arg::Unsigned64(64),
            Arg::Aggregate(vec![64].into_boxed_slice()),
            Arg::Address(256),
        ];
        let consumer = [Arg::Address(128), Arg::Address(0), Arg::Address(64)];
        assert_eq!(
            bindings(&[stage(&input), stage(&consumer)], &[128, 64]).unwrap(),
            [vec![(0, 1), (1, 0), (2, 1)], vec![(0, 0), (2, 1)]]
        );
    }

    #[test]
    fn reject_null_duplicate_unused_and_empty_node_placeholders() {
        let args = [Arg::Address(32), Arg::Address(0)];
        for slots in [&[][..], &[0], &[32, 32], &[16], &[32, 16]] {
            assert!(bindings(&[stage(&args)], slots).is_err());
        }
        let mut disabled = stage(&args);
        disabled.grid[0] = 0;
        assert!(bindings(&[disabled], &[32]).is_err());
        assert_eq!(
            bindings(&[disabled, stage(&args)], &[32]).unwrap(),
            [vec![], vec![(0, 0)]]
        );
    }

    #[test]
    fn reject_partial_replacement_before_changing_any_node() {
        assert!(check_addresses(&[128], 2).is_err());
        assert!(check_addresses(&[128, 0], 2).is_err());
        assert!(check_addresses(&[128, 256, 512], 2).is_err());
        assert!(check_addresses(&[128, 256], 2).is_ok());
    }
}
