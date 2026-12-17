# Numeric FMI 3 co-simulation on CUDA

This example runs Rumoca's generated FMI 3 co-simulation step on an NVIDIA GPU. Each CUDA thread advances one independent, initialized component. The numerical integrator, event localization, discrete iteration and scheduled clocks all come from the emitted FMI source. The host initializes instances. The default launch transfers inputs and outputs through the host, and the resident launch uses device buffers. A batch shares its communication start time and step size. Each lane has independent inputs and state.

## Build

Use a CUDA-capable LLVM/Clang toolchain, Node.js and a CUDA toolkit with libdevice and ptxas. LLVM/Clang 21.1.8 and CUDA 12.9 were tested on an RTX 3090. From the repository root:

```sh
example=examples/codegen/cuda-fmi3
rumoca compile "$example/TimedCrossing.mo" -m TimedCrossing --target fmi3 -o /tmp/cuda-timed
export CLANG=/path/to/clang
export LLVM_BIN=/path/to/llvm/bin
export CUDA_LIBDEVICE=/path/to/cuda/nvvm/libdevice/libdevice.10.bc
export PTXAS=/path/to/cuda/bin/ptxas
export CUDA_ARCH=sm_86
export FMI_INCLUDE="$PWD/crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
node "$example/build.mjs" /tmp/cuda-timed/TimedCrossing /tmp/cuda-timed/gpu
```

The output directory contains an architecture-specific `ensemble.cubin` and an `ensemble.json` with its SHA-256, FMI instantiation token, workspace metadata and the precision of retained typed function calls (`callRealBits`). The built-in target uses 64 bits. Select 32 bits at FMI export time using the [target precision setting](../../../crates/rumoca-phase-codegen/src/templates/fmi3/README.md#internal-arithmetic-precision).

## Ordered lane stages

A Binary32 export with `device_arithmetic = "nvptx-f32"` lists checked stages in
`sources/rmc_ordered_lane_stages.json` when the Solve pass proves an ordered
Map and reduction. Build the stage identified by its owner and operation.
The adapter requires source manifest version 2 and records it as
`orderedLaneStageVersion` in `ensemble.json`.

```sh
node "$example/build.mjs" EXTRACTED_FMU OUTPUT_DIRECTORY --ordered-lane=OWNER:OPERATION
```

Launch the kernel from `ensemble.json` with one block per world and
`threadsPerBlock` threads. Its arguments, in order, are a device array of
capture pointers, flattened Float32 results, signed 32-bit statuses,
unsigned 32-bit fault ordinals, a device workspace, and the unsigned 32-bit
world count. Supply each world's exact typed Map captures in manifest order.
Allocate one result row of `columns` floats per world, one status and one
fault ordinal per world, and `workspaceBytesPerWorker` bytes per thread in
the active blocks. The manifest's `cType` names the physical capture type.
Integer captures use signed 64-bit storage and encode domain bounds as
decimal strings so JSON readers can preserve every bit. The domain's
`lower` and `step` fields use decimal strings for the same reason. Align the
workspace to 64 bytes. Keep captures, results,
statuses, ordinals and workspace in disjoint storage.

If a worker faults, its status and original zero-based domain ordinal are
reported and that world's result row is untouched. Successful stages publish
the checked ordered column sums and the fault ordinal is `UINT32_MAX`. This
entry runs the selected stage from its prepared captures, separate from the
co-simulation step.

## Packed gather stages

A Binary32 NVPTX export includes `sources/rmc_packed_gather_stages.json` for
call contexts whose literal addresses and ordered fused operations Solve has
checked. Choose a stage by its `owner` and `context`.

```sh
node "$example/build.mjs" EXTRACTED_FMU OUTPUT_DIRECTORY --packed-gather=OWNER:CONTEXT
```

The adapter records the selected entry under `packedGather` in
`ensemble.json`. Its arguments are device pointers to the Binary32 packed
matrix, Binary32 input vector, one-byte skip flags and Binary32 output,
followed by the unsigned 32-bit world count. The packed matrix, input vector
and output have strides `matrixCells`, `vectorCells` and `vectorCells`
respectively. Bind disjoint output storage. Use `threadsPerBlock` and round
the product of worlds and vector cells up to the next block. The native
`rumoca-exec-mlir` launch binding checks this geometry once and enqueues
the same resident buffers. A skipped world keeps its existing output.

## Hardware clock test

```sh
src=/tmp/cuda-timed/TimedCrossing/sources
manifest=/tmp/cuda-timed/gpu/ensemble.json
mapfile -t host_flags < <(node -e 'for (const name of require(process.argv[1]).hostDefines) console.log("-D" + name)' "$manifest")
cc -O2 -ffp-contract=off -DNDEBUG "${host_flags[@]}" -I"$src" -I"$FMI_INCLUDE" -I"$CUDA_HOME/include" \
  "$example/check-timed.c" "$src"/*.c -lcuda -lm -o /tmp/cuda-timed/check
token=$(sed -n 's/.*instantiationToken="\([^"]*\)".*/\1/p' /tmp/cuda-timed/TimedCrossing/modelDescription.xml)
workspace=$(node -p 'require("/tmp/cuda-timed/gpu/ensemble.json").workspaceBytes')
/tmp/cuda-timed/check /tmp/cuda-timed/gpu/ensemble.cubin "$token" "$workspace"
```

Both lanes solve a 12-node resistive network whose voltages equal the input rate. The host and GPU retain its coupled factors across steps. The test compares two rates against the native CPU implementation and independent expected values. Both lanes process four clock ticks over 40 ms, with distinct state crossings at 11 ms and 5.5 ms.

For models with coupled affine equations the CUDA build embeds persistent solver factors in each instance. Its numeric deployment omits the per-instance projection fallback counters. Compile all host source units and the copy driver with the flags in the manifest’s `hostDefines` array. The GPU builder inspects Clang’s resolved field types and rejects host-owned pointers, including pointer typedefs nested in records. A generated workspace pointer is cleared before transfer and rebound to device storage for each step. Run `node --test examples/codegen/cuda-fmi3/check-layout.mjs` to exercise these checks.

## Driver contract

Compile the host from exactly the same generated source, architecture width and instantiation token as the CUBIN. Read `rmc_fmi3_token` (null-terminated UTF-8), `rmc_fmi3_instance_bytes` and `rmc_fmi3_workspace_bytes` (uint64) with `cuModuleGetGlobal`. Reject any mismatch before copying instances.

1. Initialize each numeric component on the host with null callbacks and environment, transfer its complete inline `ModelInstance` to consecutive device storage and allocate one integer status per lane. Reserve the reported number of workspace bytes per lane immediately after those headers. Clear the host workspace pointer before the copy. The device entry binds that lane's slice for each step.
2. Allocate device workspace for the active lanes. Publish the device pointer in `rmc_scratch` and a per-lane stride in bytes in `rmc_stride`. Use the manifest's `workspaceBytes` when available. It includes the 256-byte header and the largest sum of arena frames along any reachable call path. Align the stride to 256 bytes and zero each lane's header. If the compiler cannot bound the call graph, provision the stride separately and use the arena's overflow check. Use `maxFrame` to inspect the largest single-function frame.
3. Reserve enough CUDA device stack and heap using `cuCtxSetLimit` before launch. Events use the standard device heap for temporary iteration history. Size provision must cover concurrent lanes. The full diver needed a 24,576-byte stack limit and a larger heap than the default at 64 lanes.
4. Launch `rmc_fmi3_step(instances, currentTime, dt, statuses, laneCount)` with a one-dimensional grid and block. The grid may include padding threads. Allocate instances, statuses and arena storage for the active lanes only. Check CUDA execution and every FMI status before consuming a batch. Copy back the numeric instances to use the usual FMI getters. Reinitialize the batch after a failed step.

This implementation supports numeric components with inline state and null diagnostic callbacks. Host-owned storage, external services, strings and binaries require a serialization or device binding. Diagnostic formatting can trap on GPU. Numerical event clocks and both sides of the FMI transfer require model-specific regression tests. Each lane runs its own scalar solver. Throughput and latency depend heavily on model size, batch size, code generation and hardware.

The numeric CUDA build only accepts lanes with null host diagnostic callbacks. Nested assertions follow the generated predicate bindings and invoke the internal model observer directly, preserving assertion evaluation and failure status. The host build that supplies instances uses `hostDefines` for the matching layout. A partial call graph, an unresolved call, or recursion leaves `workspaceBytes` out of the manifest. The bound covers the lane arena. CUDA native stack and device heap use the driver's limits.

Arena aggregates can share an offset when their full-object LLVM lifetime markers prove they are never live together along the function's control flow. The lowering checks that every memory access occurs within the object's lifetime and keeps separate storage for addresses whose uses it cannot verify. The resulting frames contribute to the same workspace bound as separate allocations.

Run `node --test examples/codegen/cuda-fmi3/check-workspace.mjs examples/codegen/cuda-fmi3/check-arena.mjs` to check arena sharing and call-path bounds. If an older FMU build omits the workspace field, run the small timed hardware fixture with the default stride by leaving out its third argument.

When the linked call graph bounds every reachable frame, the builder can
assign a fixed offset per function. A shared function starts beyond the
largest caller prefix, so its frame cannot overlap a live ancestor. The
device still checks the stride before accessing the frame. If the proof is
unavailable, the dynamic arena remains in use. Both layouts use the same
manifest bound, lane header and host ABI.

The CUDA module stores the published workspace pointer and stride in
constant memory for uniform reads by the kernel. Bind both symbols before
launch and let launches using those values finish before rebinding them.
Scratch arrays and dynamic stack cursors live in global memory.

Use `--grouped-workspace` with a per-thread CUDA entry to try placing
neighboring lanes' scratch objects closer together. The build checks the
linked call graph and assigns one physical mapping for all functions that
reuse logical offsets. A grouped manifest includes `workspaceLanes`.
Bind this 64-bit device symbol to the number of lane strides in the
allocated workspace before launch. The last block uses only the lanes
covered by that allocation. The workspace bound in bytes per lane stays
the same.

## Device-resident policy buffers

Pass `--resident-buffers` in place of the default launch or `--block-copies` to build `rmc_fmi3_step_resident_v1(instances, currentTime, dt, statuses, laneCount, buffers)`. Use a one-dimensional grid and block with one thread per instance and at least `laneCount` threads in total. The initial upload and arena setup follow the driver contract above. Initialize each device status to `fmi3OK`.

Upload a `RmcFmi3CudaBuffers` descriptor from [resident.h](resident.h). It contains optional Float64 and Boolean input and output groups. Each group shares one device reference list across the batch and has a device values buffer with one row per instance. The stride and value count are in elements of the group's FMI type. The value count includes the flattened lengths of array references. Set both counts to zero for an unused group. Allocate the complete rows on the device and keep the descriptor, reference lists, input values, output values, statuses and instances in disjoint device ranges.

The kernel applies the generated FMI setters, advances the existing solver, and calls the generated getters. Queue a policy kernel on the same stream to read the observations and write the next actions. State and port buffers can stay on the GPU between calls. The caller supplies the shared communication time for each launch. Check the status per lane before using its observation. A status more severe than `fmi3Warning` disables that lane on subsequent launches. After a failed step or port access, reinitialize its instance and status before resuming it. An unsuccessful read may leave an earlier output group populated.

Resident and packet entries bind each component's checked workspace through
its input writes, step, and output reads. FMI getters can refresh values
before reading them. The entry clears the workspace pointer before returning
the transferable instance.

Run the hardware clock test against the resident build to check two queued steps, device-side observation feedback, Boolean ports, array flattening, padded rows and rejection of a bad stride. Compare wall and kernel time on the intended workload to measure the value of removing the host transfers.

Use `--packet-buffers` when the input or output references vary by lane.
The manifest selects `rmc_fmi3_packet_threads_v1(instances, currentTime, dt,
statuses, laneCount, lanes, runs, references, reals, flags)`. Launch a
one-dimensional grid with one thread per instance and optional padding.
Use the exported `rmc_cuda_packet.h` [packet layout](packet.h) to supply one lane entry and two ranges
of runs per world. Each run selects a reference range and a flattened value
range in the Float64 or Boolean buffer. The importer allocates and bounds
the arrays, keeps writes to different lanes disjoint, and may share
read-only references. An empty range has a zero run count.

The kernel applies each lane's input runs in order, calls its generated
FMI step, then fills its output runs. Check each status before reading
observations or advancing again. Reinitialize a lane after an unsuccessful
step. The hardware clock test also exercises this entry with separate lane
descriptors, device feedback, Boolean ports and an invalid input length.

Add `--retain-packet-status` to `--packet-buffers` for sequences of steps
on one CUDA stream. The manifest then names `rmc_fmi3_packet_sequence_v1`
with the same arguments. Initialize a single device status array to
`fmi3OK` and reuse it across launches. Each lane retains its most severe
status across the sequence. A status above `fmi3Warning` disables that lane
before later launches can write its inputs or outputs. Healthy lanes
continue advancing. Synchronize before consuming end-of-sequence outputs
and check the status array. Reinitialize a failed lane and its status
before using it again.

Pass each actual FMI communication point to the kernel, even when the host
queues multiple launches together. For a global arena, clear the first
eight bytes of each lane's workspace before each launch on the same stream.
The hardware clock test also checks preservation of warnings and errors
with this entry.

### Reuse workspace across worlds

Build with `--packet-workers` to select `rmc_fmi3_packet_workers_v1` with
the same arguments and packet layout. A CUDA worker advances worlds
`worker`, `worker + workers`, and so on, where `workers = gridDim.x * blockDim.x`.
Launch a one-dimensional grid with any positive worker count. A worker
may handle multiple worlds during the communication step. All state,
status and writable packet ranges belong to their logical world. A world
must not read a packet value written by another world in the same launch.

The global arena manifest records `workspaceSlots: "cuda-workers"`.
Allocate and zero `min(laneCount, workers)` arena headers, with
`workspaceBytes` per slot when the compiler provides the bound. Keep each
world's full persistent instance, status and packet buffers. Size the
device heap for concurrent workers. Use enough blocks to occupy the GPU
and measure throughput and memory at the intended batch size. Avoid
very long kernels when the GPU also drives a display. The hardware clock
test runs both independent worlds on one worker and checks that an invalid
grid reports an FMI error without advancing either world.

## CUDA-local workspace

Pass `--local-scratch` to the build to leave temporary
allocations to the CUDA compiler. The manifest records
`workspaceStorage: "cuda-local"`. The driver skips the per-instance arena.
CUDA can size the stack from the generated kernel's frames. The driver can
raise `CU_LIMIT_STACK_SIZE` when needed. Check the ptxas stack and spill report, total memory usage and
throughput at the intended batch size. Run the hardware clock test with no
workspace argument to exercise this build.

## Bulk copy verification

For large arrays in global memory, pass `--block-copies` to `build.mjs` using an FMU exported with the block entry. Launch the resulting `rmc_fmi3_step_block` kernel on a one-dimensional grid with one block per instance and exactly 33 threads per block. One warp copies buffers for the solver running on the final thread. The manifest records this launch shape. An incorrect block size returns an FMI error for each addressed instance. Benchmark this option on the intended model and device.

The CUDA build widens large nonvolatile copies when the source and destination addresses permit aligned accesses. LLVM still lowers short copies, volatile operations and overlapping moves. Test unaligned offsets, byte tails and the equal-pointer case with the host C compiler:

```sh
cd examples/codegen/cuda-fmi3
cc -O2 -ffreestanding -fsanitize=undefined bulk-copy.c check-bulk-copy.c -o /tmp/check-cuda-copy
/tmp/check-cuda-copy
```
