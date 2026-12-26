# Standalone CUDA deployment for AgiBot and MicroDuck

Finish the pinned SONIC 089 AgiBot and MicroDuck deployments through one
Modelica → Solve IR → CUDA path. Rust owns preparation, launch, replay, and
benchmark orchestration. Modelica owns physics, geometry, state transitions,
and task equations. The parity target uses the pinned reference launch
schedule and precision. The candidate compiles and runs in an environment
without Python, Warp, or MuJoCo. The reference comparison runs separately.

For the production path, connect the SONIC policy and robot in Modelica.
Solve IR owns the checked operations and dependency order, and
`rumoca-phase-codegen` renders the scheduled kernels through its built-in
CUDA target. The target manifest selects deployment policy. The runtime
binds the checkpoint tensors once
as shared read-only device data and allocates history and activations per
world. The reference replay adapters bind captured Warp buffers for parity
checks.

The release gate covers physics, machine code, and matched training throughput
on both robots. The SONIC 089 inertia solve can qualify through bitwise
physics agreement and repeatably lower latency than the stock cuSolverDx
kernel on the same RTX 3090 workload. After the release gate passes, add a
faster target and keep the parity target available for diagnostics and
regression testing.

## Verified starting point

Tested on the RTX 3090 with MuJoCo Warp 4.1.0, Warp 1.20.1, CUDA 13.4.92,
and CCCL 3.4.3.

| Scope | Current evidence |
| --- | --- |
| Standalone deterministic scatter | Rust builds and runs radix sort, integer counter prefixes, binned reduction, and publication through the Modelica CUDA target. The binned probe matched 15,000 Binary32 outputs against the stock native library. The radix and counter checks include matching machine code, with a checked relocation difference for the counter diagnostic. Binned reduction and publication still differ at the instruction level. |
| Integer buffers | The standalone target runs aligned 32-bit and 64-bit fills and strided Integer scans. All five entry sections match the pinned Warp machine code. The captured AgiBot rollout replaced 16 fills and two scan pairs. MicroDuck replaced 18 fills and one scan pair. Both retained bitwise rollout and PPO results. |
| Rust-owned graph | `rumoca-exec-cuda` loads cubins and binds device buffers and graph dependencies. A compiler-issued Map composition matched 32,896 results bitwise against the generated CPU reference across two replays over 257 worlds. |
| AgiBot free-motion prefix | `cargo xtask verify cuda-sonic-free-prefix` renders Modelica device functions through the CUDA target's Jinja templates and assembles cubins with NVCC. The eight-stage kinematics and mass assembly replay matched 23,216,640 Binary32 values from MuJoCo Warp across 320 worlds and 24 snapshots. The 26-stage replay through smooth force assembly matched 37,470,720 values on the same workload. |
| AgiBot Euler integration | The direct graph runs 31 generated kernels and one native device copy. After the initial upload, position, velocity, and time stay on the GPU across all 24 steps. The graph computes through smooth force assembly and uses frozen stock solver accelerations for integration. Across 320 worlds it matched 44,917,440 values bitwise. The 20 audited force and Euler entries matched stock grid, block, and dynamic shared-memory sizes. Each audited entry's instruction bytes differed. |
| AgiBot inertia solves | The 34-node direct graph matched 45,854,400 values across 320 worlds and 24 steps. The standalone Modelica-generated solves matched all 936,960 acceleration values, 57,154,560 written factor values, and both 640-case failed-pivot suites. The same cubin was faster than stock Warp in all 20 paired replays, with a median paired latency reduction of 4.096 µs (0.81%) for the two launches. The direct graph still receives the final constraint acceleration and the Newton solver's carried mass-acceleration vector from the reference. |
| AgiBot Newton initialization | The native Modelica-generated setup matched 17,187 values bitwise across 48 archived systems. The comparison covers initial acceleration, packed inertia multiplication, sparse Jacobian residual, and the contact fixture's initial row forces and states. The final constraint acceleration and carried mass-acceleration still come from the reference in the full prefix replay. |
| AgiBot geometry frames | The direct CUDA graph computes each of the 66 collision geometries' poses from resident body poses and the model's local geometry transforms. At four worlds it matched 617,532 Binary32 values over 24 snapshots and 35 graph stages, including 44,352 geometry position and orientation words. |
| Standalone AgiBot broadphase | The native launch matches Warp's 128-thread block and 22 parameter descriptors. The Modelica broadphase matched 2,292 candidate records at four worlds, 276,423 at 320, and 442,242 at 512. At 512 worlds the capped grid of 5,904 blocks exercised the stride loop, and the resident prefix matched 79,044,096 other values bitwise over 24 steps. Both cubins use alignment-checked 128-bit quaternion loads and an empty thread stack. The native entry uses 55 registers and 14,464 instruction bytes. Warp uses 56 registers and 14,208 instruction bytes. The first difference is at `0x92`. NVRTC 13.4.92 reproduced all captured stock text bytes with `--fmad=true`. The paired replay checks 170 cutoff decisions, including independently oriented boxes with nonzero local centers. The same-pose comparison measures about 30 µs per reset and launch for both kernels at 512 worlds. The queue comparison preserves multiplicities and compares sorted records because atomic publication order can vary. |
| AgiBot collision rollout | At 320 worlds over 24 physics steps, matched 48,998,424 checked values, 2,945,328 constraint fields, and 1,117,038 sorted contact fields bitwise. Both paired PPO runs matched actor and critic weights. The captured graphs matched 361 launch descriptors and 754 dependency edges. |
| MicroDuck walking and PPO | At 1,024 worlds over 192 policy steps and 768 physics substeps, matched 1,806,918,645 values bitwise. Also matched six PPO updates and 147,456 policy transitions per engine. The captured walking graphs matched 294 launch descriptors and 627 dependency edges. |

The same-process captures above retain the original CUDA function handle for
20 of 361 AgiBot launches and 98 of 294 MicroDuck launches. Five rebound
AgiBot launches reuse their original entry names. The next inventory must
establish the provenance of each loaded module and entry. Both of those
rollouts depend on a Warp-built graph and use stock kernels for portions
of collision, constraints, and conditional control. Separate Rust graph
benchmarks now measure short standalone training updates on both robots.
See [AgiBot verification](../../../../examples/benchmarks/agibot_speed/README.md#standalone-gpu-training)
and [MicroDuck verification](../../../../examples/benchmarks/microduck_training/README.md).

`Sonic.PolicyStep` compiles to Base Modelica and emits CUDA through the
built-in `cuda-ode` target. The CUDA start kernel now consumes the checked
repeat and literal runs, shrinking the full source from 73,379,129 to
1,288,428 bytes. The repeat and literal paths preserved the original bits
and respected the lane strides in a two-lane RTX 3090 replay. The full
policy cubin returned all 29 expected actions in a single-lane test with
zero matrices and a supplied decoder bias. An FMI 3 probe verified that
setting array parameters during initialization changes the resulting action.
The [published SONIC 089 A3-fast checkpoint](https://huggingface.co/sonic-for-a3/sonic/commit/a4e3b648d49d9eed0b226d8aa5399bbcf1749f2a)
also ran on the RTX 3090. On a single reset observation, the Binary64 CUDA
policy differed from the Binary32 ONNX Runtime policy by at most 5.37e-7
across 29 action channels. The checkpoint's encoder matrices are already
output-major. Its decoder matrices must be transposed before binding to the
Modelica weight arrays. Both paths use the same 24 tensors.
The full policy FMU export hit a 150-second watchdog. The CUDA policy borrows
the weight tensors directly. Reserving only its linked call frame reduces the
emitted workspace stride from 115,429,064 to 92,624 bytes per lane. Four lanes
passed with distinct decoder biases. The released checkpoint produced the
same Binary32 observations and action values before and after the change. The CUDA
parameter column still holds 14,417,215 doubles per world. The next deployment
step needs one shared weight allocation, per-world storage for the changing
inputs, and a verified CUDA rollout. For the 2,048-feature
`SonicNetwork.DenseRow` probe, the target emits a compact multiply in the
typed function and expands the active refresh into individual scalar
operations. The active lane refresh scalarizes the checked call while
preparing its executable view. For direct Solve matrix products, the CUDA
lane renderer now uses proven contiguous operands and an ordered loop. A
2-by-1,024 Modelica probe went from 571,084 to 33,614 generated CUDA bytes.
NVCC 13.4.92 produced the cubin in 8.4 seconds after the previous source
hit a 45-second watchdog. Its eight checked RTX 3090 results matched bitwise
across four lanes, including negative zero and cancellation-sensitive sums.
The typed column-product printer currently starts with positive zero,
which differs from the typed evaluator for a dot product of negative
zeros. Check that case before retaining the checkpoint call on the device.
The checkpoint also needs a shared tensor binding across worlds.

The deployment unit for SONIC 089 is a Modelica model that connects the
checkpoint policy, observation history, actuator targets, and AgiBot physics.
The CUDA target consumes the connected Solve graph. Bind checkpoint tensors
once per device batch, evaluate the policy every 20 ms, and apply the held
action across four 5 ms physics steps. Carry the state and history on the GPU
between decisions. The Sim velocity-tracking PPO run measures a different
policy and gives a baseline for the host overhead.

A debugger sample of the full policy CUDA build stopped in scalar coordinate
projection during source incidence construction, before CUDA rendering.
Exposing all network stages as Modelica tensor equations, including the
reference packing, still took more than 100 seconds without emitting CUDA.
Keeping the rotations and packing in one Modelica function let the source
incidence pass finish. The next sample stopped in Solve refresh analysis,
expanding the checkpoint's parameter reads into a scalar set. The refresh
proof now checks the compact read intervals against the static parameter
inventory. During implicit Jacobian-vector product construction, a debugger
sample found the automatic differentiation pass expanding typed function
arguments into scalar register lists. It now packs an interleaved input into
two contiguous planes with one checked transpose. The full policy then reached
runtime-value construction, which requires initial values for input slots.
The checkpoint and action scales are now settable Modelica parameters. The
reference-packing probe matched all 640 entries and the standalone SONIC
quantizer checks passed.

The standalone Newton initialization replay matched 16,035 values on 24
deterministic collision snapshots and 9,408 values on 24 deterministic
free-motion snapshots. Its seven launches cover initial acceleration, the
mass product, the Jacobian residual, row force and state, generalized
constraint force, gradient, and gradient norm. The checks compare all 61 live
gradient coordinates in Warp's 64-element storage. The cubin uses PTX
generated by NVCC 13.4.92 and assembled with `ptxas -O0` for the numerical
replay. The force gather assigns a worker per degree of freedom. Stock Warp
scatters per sparse block column, so launch and machine-code parity for this
stage remain open.

The same CUDA graph now passes its live gradient to the generated Modelica
Newton clock. The `--search` option of `cargo xtask verify cuda-sonic-newton-init`
checks the upper factor, search direction, squared norm, and decrement against
the captures. The isolated replay, using the captured initial Hessian,
matched 67,467 collision values and 60,840 free-motion values bitwise. The
`--resident-hessian` path consumes the live row-state output and checks its
upper entries against that capture before checking the resulting search.
The initial per-entry gather generated an 18 MiB owner header. Its assembly
was stopped after `ptxas` reached about 30 GiB of resident memory. Its
optimized PTX declared 5,424 bytes of entry-local storage, with more local
storage in called functions. In the captured sm86 cubins, Warp's seed uses
48 registers and a zero-byte frame.
Its deterministic grouped scatter uses 56 registers and an eight-byte frame.
These figures compare candidate PTX allocation with assembled Warp frames.

The per-entry gather scanned the sparse support of every group for both
coordinates, then reduced contributions in a private array. On 24 collision
snapshots it visited 1,335,046 entry/group combinations and read 16,327,285
column indices. The captured Warp schedule assigns a warp to a group and
enumerates 60,259 supported triangular pairs in the same snapshots. Those
are logical counts, independent of memory coalescing and cache behavior.
The replacement standalone replay assigns eight threads to a seed row and
one warp to a sparse group. Its generated arithmetic owner header is about
30 KiB. The native deterministic scatter pipeline sorts, reduces, and
publishes its records on the same stream before search. The standalone
kernels match the pinned Warp 4.1 cubin's CUDA argument offsets, sizes,
and ordinals for the seed (11 arguments, 544 bytes) and grouped scatter
(25 arguments, 1,104 bytes). The replay uses 448 group slots per world,
128 threads per block, and the reference record capacity for 23 support
columns. Record keys contain the destination and launch thread ID.

On the RTX 3090, the replay matched 55,296 Hessian words in each of the
24-snapshot collision and free-motion captures. Each count includes 5,376
lower-triangle cells cleared by the seed. A sentinel check covers the lower
cells outside that footprint. The full initial search replay matched
122,763 collision words and 116,136 free-motion words bitwise, including the
upper factor, direction, squared norm, and decrement. The Hessian archive
supplies expected values to the comparator.

| sm86 kernel | Rumoca instruction bytes | Warp instruction bytes | First different byte | Rumoca registers | Warp registers |
| --- | ---: | ---: | ---: | ---: | ---: |
| Seed | 11,392 | 11,392 | none | 48 | 48 |
| Grouped scatter | 12,544 | 16,896 | `0x42` | 40 | 56 |

Both seed entries have zero-byte frames. The seed matches with NVCC and
NVRTC 13.4.92. The match required the reference's signed index wrapping,
64-bit byte strides, paired loop iterations and separate predicates for
the guarded loads and selections. The generated Modelica operator still
computes each seed value. Index wrapping and wider strides alone took the
earlier 12,928-byte seed to 11,008 bytes and left a mismatch.

Both grouped entries have eight-byte frames and one local-memory
instruction site. Changing to NVRTC or enabling FMA contraction in NVCC
changed 42 or 40 grouped instruction bytes respectively. The wrapped-only
group was 14,720 bytes, the wide-only group was 16,384 bytes and the
combined group was 18,944 bytes. All three controls emit different
instructions from the stock 16,896-byte group. These are static code
comparisons.

The replay reads the device counter after execution. The collision capture
emits 50,851 records, or 1.64% of the 3,096,576 slots sorted. The free-motion
capture emits 5,300 records, or 0.17%. Pinned Warp also sorts the
sentinel-filled capacity during CUDA graph capture. Outside capture it
reads the counter and sorts the valid prefix. This is an optimization
opportunity in the graph deployment once parity is verified. The
standalone Newton loop results are below.

The same device search vector now feeds both sparse ray products for the
first line search. The RTX 3090 replay matched 2,928 mass product values and
4,561 active Jacobian product values bitwise against the pinned Warp 4.1
kernels in separate comparison graphs. Inactive Jacobian rows retained
their sentinels. The CUDA parameter bank matches at 360 bytes for the mass
product and 688 bytes for the Jacobian product. Their instruction streams
first differ at `0x1d4` and `0xfd`, respectively.

The first standalone line search consumes the live ray products, Newton
direction and decrement, acceleration and residual buffers, and ordered
inertia trace. The RTX 3090 replay matched all 48 inertia scales and 10,609
values across seven line-search output fields bitwise. The collision and
free-motion snapshots included 18 accepted bracket steps. The launch uses
one 32-thread block per world and 80 bytes
of dynamic shared memory per block. The 44 arguments match at 2,336 bytes.
The generated instruction section is 43,776 bytes and the pinned reference
is 54,144 bytes, with a difference at the first byte. The generated kernel
uses 117 registers, a 56-byte stack frame, and no static shared memory
on sm86. The reference uses 104 registers, an eight-byte frame, and
128 bytes of static shared memory. Subsequent Newton iterations still need
standalone execution.

The next standalone stage updates the scalar constraint forces and regions
from the line search's device residual. It publishes separate counts for
all state changes and for transitions into or out of the quadratic region.
The RTX 3090 replay checked 9,440 values across the same 48 snapshots,
including 222 quadratic transitions. Row forces, states, and counters
matched bitwise. Changed row IDs matched after sorting each world's list
because ordinary Warp and the generated kernel reserve list slots with
atomics. The launch ABI matches all 25 arguments at 1,264 bytes. The
generated kernel specializes for pyramidal constraints and uses 47
registers per thread, compared with 56 in the pinned reference. The
instruction sections differ at byte `0x4d`. The counters and changed row
IDs are the inputs for the next gradient and Hessian updates.

The live state-change count now selects whether to rescale the retained
gradient or rebuild the generalized force, gradient, and squared norm.
The deterministic RTX 3090 capture compares the first update before the
next factorization. All 6,096 values matched bitwise across 30 systems that
retained the direction and 18 that rebuilt it. The reset kernel matches
all eight launch arguments at 416 bytes. Its instruction section differs
from Warp at byte `0x12d` and uses 22 registers per thread versus 21. A
CUDA 13.4.92 NVRTC build emitted the same instruction bytes as NVCC. A
control that copied the reference's source-level branch and store order
matched the reference section size of 5,120 bytes but still differed in
instructions.

The incremental Hessian uses the live quadratic transition list and
updated row regions. Each reference warp visits one changed-row slot, and
its lanes emit signed Jacobian products into the deterministic reduction.
Across 24 collision and 24 free-motion snapshots, all 110,592 matrix
entries and 48 transition counters matched bitwise before the next solve.
The collision snapshots emitted 15,391 contributions. The free-motion
snapshots emitted zero and retained the previous matrix bitwise. The
launch uses 256 threads per block and 448 changed-row slots per world in
this capture. The 18-argument layout matches at 712 bytes. The generated
entry uses 56 registers versus 38 and its instruction section differs at
byte `0x22`. Selecting the existing checked `word` Integer deployment
left the generated instruction section unchanged. A diagnostic using a
32-bit triangular-coordinate decode reduced the section from 13,952 to
10,240 bytes and the register count from 56 to 46. Warp still emits
8,192 bytes. The generated kernel continues to use the Modelica decoder.
The standalone second search reads the updated Hessian, gradient, and
transition counters from device memory. It preserves the previous factor
and direction in 30 systems and refactorizes in 18. The factor, direction,
squared direction, and Newton decrement matched all 102,864 checked values
bitwise. Eight cached-factor cases recorded from later iterations
exercised the same generated search entry and matched another 17,144
values bitwise. The replay submits these cases separately so it can verify
cached substitution even when the first update has no such cases. The
generated factorization uses scalar clock lanes with 255 registers and a
164,704-byte stack frame per thread. Warp uses one cooperating 32-thread
block per world with 128 registers per thread and 7,504 bytes of dynamic
shared memory per block. The second solve has numerical parity on these
captures. Launch and machine-code parity for Cholesky remain open.

The first convergence check now runs from the live line search, updated
gradient norm, and second Cholesky decrement. On the 48 deterministic
snapshots, the device mask retired 30 worlds and left 18 collision worlds
in the solve. Iteration counters, overflow flags, the remaining-world
count, and force recovery matched 3,074 values bitwise against the pinned
kernels. The retired worlds also matched 1,830 acceleration and 1,830
constraint-force values against the final Warp step. A separate probe
started one continuing world immediately before its iteration limit and
matched the retirement and overflow behavior.

The convergence and force-recovery argument layouts match at 648 and 360
bytes. Their instruction sections have the same sizes as the reference,
8,960 and 3,712 bytes, and first differ at bytes `0xa2` and `0x7d2`.
Force recovery avoids scratch reads in worlds with no active rows and
loads scale and gradient before mass and smooth force. This reduced
the number of differing force instruction bytes from 1,240 to 16 on
SM86 with CUDA 13.4.92. Applying the minus sign to the gradient inside
Modelica's explicit fused multiply-add reduced that to six bytes in
three instructions. The load, fused operation and store still differ
in register assignment or sign encoding. The audit matched the CUDA
parameter layouts for all 24 audited Newton entries. Eleven SM86 instruction
sections match byte for byte.
These are solver initialization, empty-world retirement, gradient
initialization, the force seed, gradient update, mass ray, Jacobian ray,
inertia scale, initial Jacobian residual, row counter reset and Hessian seed.
The ray matches cover the reference sparse traversal, including signed
coordinates and row bounds. The optional packed gather is measured separately.

Three more sections differ only in the constant-bank addresses used to
call `vprintf`. The audit resolves the callee and format string in both
cubins and still counts those bytes as differences. Warm start differs in
one signed comparison instruction (`>= 1` versus `> 0`). Nine other
sections, including force recovery, still have instruction differences.

The live graph resets the Newton status on the device before evaluating
the initial residual and mass product. It publishes the transposed force,
retires worlds with no rows, initializes the gradient, then builds the
Hessian and solves for the search direction. The initial mass product
and subsequent ray products use the same generated sparse mass kernel.
The two Jacobian products share the sparse traversal. For the initial
residual the generated Modelica function subtracts the reference
acceleration. The first constraint evaluation computes force and state
without recording changes. Its 33-argument layout matches Warp, although
its instructions differ. On each of the collision and free-motion
captures, independent graphs matched 32,280 words for the inertia scale,
Jacobian residual, force and state, including inactive row padding.
A separate setup probe compares 12,244 bytes with Warp across 24 worlds
with zero, one or two rows. Applying the skip twice checks that a retired
world cannot decrement the remaining count twice. This probe ends before
the solve. The full AgiBot rollout still requires permanent friction rows.

With 24 worlds, ordered row reservations and the reference sparse gathers,
Nsight Systems recorded 96 consecutive setups across warmup and replay.
All 14 principal kernels had the same launch order, grid and block
dimensions as the pinned Warp setup, on one stream. This comparison
excludes auxiliary scatter publication, copies and loop control.
Both updates matched 334,080 physics and status values, 9,072 controller
values and 2,880 policy and optimizer words per update.

The trace also contained 586 Newton iterations inside conditional loops.
The separate pinned Warp trace contained 286 such iterations. Across both
traces the line search started after both ray kernels finished, and the
stable Cholesky kernel started after the Hessian delta and gradient scatter
finished. The principal grid and block dimensions agreed. Independent
branches started in different orders, and CUDA assigned different streams.
These checks establish the observed dependencies. Instruction identity
and performance require separate measurements.

The deterministic row diagnostic uses Warp's 34-argument layout. The
two-pass kernel reserves changed rows by world and thread ordinal with
an intervening device sort and prefix scan. It matched all 255 changed
row IDs in publication order on the collision capture and produced no
changes on the free capture. The ordinary 25-argument diagnostic sorts
the IDs on the host for a set comparison. The conditional Newton graph
now forks after the row update and joins the Hessian and gradient branches
before Cholesky, following MuJoCo Warp 4.1.0's solver schedule.

The 24-world collision and free snapshots matched 11,186 and 6,768
complete-solve values bitwise. A separate probe of `NewtonStages.recover`
matched 1,464 force components, including positive zeros for 12 inactive
worlds. In the other 12 worlds the product (1 + δ)(1 − δ) rounds to one
in binary32. The fused subtraction preserves the signed δ² residual.
This check detects accidental splitting even when the recorded trajectory
has no examples that distinguish the two operations.

With dynamics enabled, the Rust fixture builder walks each DOF's
ancestors to derive the packed mass rows, symmetric tile indices and
ordered matrix-vector gathers. All seven arrays must agree with the
capture before use. The 61-DOF layout has 654 coefficients, 1,247
product terms and 3,721 tile positions. The DOF parents still come
from the model capture. Old isolated solver captures that omit those
parents continue to supply the layout directly.

The standalone replay now advances all continuing worlds to convergence
with Rumoca-generated kernels. On the RTX 3090, all 24 collision worlds
retired by iteration nine and all 24 free-motion worlds retired after one
iteration. Final acceleration, generalized constraint force, iteration
count, mass–acceleration product, and constraint row force and state
matched 17,954 active values bitwise against the deterministic Warp
capture with both the host-driven loop and its device-side replacement.
The standalone continuation now reads the remaining-world counter on
the GPU through a CUDA graph while node. The graph also runs force
recovery on exit. One cold CUDA-event measurement of the continuation
and recovery took 49.368 s for the collision capture and 0.041 ms for
free motion, which skipped the loop body. Full-step rollout and training
throughput remain unmeasured for this path.

One matched Nsight Systems capture per implementation placed the
collision continuation at 49.574 s with the device condition and 49.668 s
with the host condition. The device interval had zero device-to-host
copies. The host interval had nine four-byte copies. The device trace
spent 31.052 s in the deterministic gradient norm and 18.273 s in the
generalized constraint force rebuild. Together they accounted for over
99% of the continuation.
The eight Cholesky clock launches used 228 ms. The two dominant kernels
both use 255 registers per thread. The pinned build's assembler reports
7,888 and 9,744 bytes of cumulative stack and 49.5 and 54.6 seconds of
assembly time for those entries, respectively. Both call generated
whole-array Modelica reductions. Warp distributes those calculations
across lanes and uses its deterministic accumulation pipeline.

The deterministic gradient scatter replay now emits each Binary32
square from the same DOF lane as the gradient and uses the standalone
radix, binned reduction, and publication stages. Both gradient entry
parameter layouts match at 15 arguments and 560 bytes. The generated
instruction sections still differ from the pinned entries. Direct GPU
replay matched all 4,026 record keys and Binary32 square payloads
against the two pinned producer kernels across the 48 captured worlds.
The final solves retained bitwise parity. On the same
24-world collision capture, Nsight measured 19.283 s for continuation
and recovery. The gradient producer and its sort, reduction, and
publication kernels used 0.421 ms of active kernel time across eight
iterations. The generalized constraint force rebuild still used
19.026 s in that capture.

The standalone transpose now seeds friction and scatters the fused
column contributions using one 448-thread block and 7,168 bytes of
dynamic shared memory per world, matching the pinned launch. The seed
and transpose parameter layouts match at 416 and 816 bytes. The
transpose matched 16,294 record keys and Binary32 payloads against
the pinned kernel. The full replay still matched all 17,954 final
values. The instruction sections differ, and the candidate has not
matched Warp's side-stream schedule.

On the same collision capture, Nsight measured 256.141 ms for
continuation and recovery with both scatter replacements. The
eight post-line Cholesky clock launches consumed 231.589 ms. The
force-seed and transpose producers together consumed 0.066 ms.
The result measures continuation of the captured Newton solves.

The earlier bitwise-matching Warp-hosted Modelica probe provides a second
comparison at the reference group schedule. Its packed-vector grouped entry
uses 72 registers, a 288-byte stack frame, and 45 local load/store instruction
sites. The stock deterministic grouped entry uses 56 registers, an eight-byte
frame, and one such site. The generated entry first initializes and packs
four-element vectors for left Jacobian values, right Jacobian values, row
weights, and active-row flags. Both the stock entry and the later scalar
Modelica variant accumulate each active row directly into a scalar. The
scalar variant also uses 56 registers, an eight-byte frame, and one local
load/store site. The 16,896-byte executable sections have identical opcodes
at all 950 disassembled instruction positions. There are 370 byte differences
across 286 instruction words. The printed instruction operands match after
normalizing constant-buffer offsets. The Warp-hosted scalar wrapper omits six
array descriptors used only by the elliptic branch. Retain the scalar
accumulation and the reference ABI in the standalone device graph.

The checked-order AgiBot collision graph at four worlds matched the stock
Warp 4.1 replay over 24 substeps. Its median paired speedup was 1.035× over
20 timed pairs. In one separately profiled substep, deterministic reduce-by-key
and radix-sort onesweep used 3.80 ms of 6.20 ms of active kernel time. The two
Rumoca inertia solves used 0.43 ms in that sample. Keep this trace as an
optimization lead after standalone parity. The four-world MJLab 4.2 reference
uses a separate 20 ms policy step over four 5 ms physics substeps and measured
603 policy transitions/s. Use the same cadence and the shared Sim training
system's plant interface for the standalone training comparison.

The RTX 3090 PPO reference at 8,192 worlds measured 63,463 transitions/s
median over three warmed MJLab 4.2 samples. Each sample collected 393,216
transitions and completed two updates. The paired pinned Warp 4.1 graphs at
four worlds used the same 512/256/128 network widths, 24 policy decisions per
update, five learning epochs, four minibatches, and matching initial
conditions. The median rates were 100.32 transitions/s for stock Warp and
103.24 for the graph with Rumoca substitutions. Actor and critic weights
matched bitwise in all three pairs. The two rates within the Warp 4.1 pair
isolate those substitutions. The 8,192-world result establishes the MJLab
PPO reference for the future standalone comparison.

A short follow-up on the RTX 3090 used three warmed samples of 196,608
transitions each, with 8,192 worlds and 24 decisions per world. Both rates
include rollout and a PPO update. Sim reached 12,368 transitions/s with Warp
4.2 physics and WASM PPO. Direct MJLab reached 75,464 transitions/s with
GPU PPO. The actor and critic widths and optimizer schedules differ between
the runners. These medians measure the current hosted training path against
MJLab and leave matched native Modelica CUDA training throughput open.

An earlier 8,192-world Sim run with the batched WASM learner measured
25,431 transitions/s over three warmed updates. Its direct MJLab comparison
measured 63,069 transitions/s. The Sim learner made 2,048 gradient calls per
update in that experiment and 16,384 in the follow-up. For samples at the
two Sim medians, the PPO update grew from 1.19 to 5.15 seconds, browser wait
for the runner grew from 5.04 to 8.05 seconds, and the runner's measured GPU
physics interval stayed near 2.0 seconds. These measurements use different
learner batching and host timings.

The AgiBot inertia solve meets the numerical and speed criteria. Its
deployment audit captures the remaining differences in per-lane ownership
and data movement.
The stock cubin is reproducible from its captured link inputs, and its
entry and reachable code match the separately assembled PTX. The native
experiment matches the kernel argument layout, shared-memory sizes, and
acceleration words. Its instruction bytes and paired graph timings still
differ. Wrapper substitution with both solver bodies held fixed isolated
the largest timing difference to the packed-matrix gather. The CUDA
compiler's allocation depends on how the schedule describes the lifetime
of each per-lane fragment and the tail bounds checks. Keep those details
alongside register ownership, shuffle sources, and floating-point
contraction when carrying the schedule into Solve IR. [Inertia replay and counters](../../../../examples/benchmarks/agibot_speed/README.md#direct-cuda-force-inertia-and-euler-replay)

The generated CUDA launcher reproduces the full reference
entry and its reachable CUDA helpers when linked to the two pinned
reference solver bodies. Specializing the vector transfers to two
fragments changes the stack allocation from 1,056 to 1,048 bytes and
breaks that match. Keeping the reference transfers and replacing only
substitution first changes byte `0xc0`. Replacing only factorization
first changes byte `0x12`.
The earlier factor-publication check compared unwritten buffers. Use the
explicit publication diagnostic and distinct buffer prefills to verify
the factor words and special-value encodings. The factorization template
initializes inactive fragment slots at the first
pivot. That restores all 15 reference local stores in the generated
factorization. The factorization entry's 32-lane bound restores the
reference transfer loops and lower-triangle clear in linked PTX. Carry
this lane bound from the launch contract into CUDA lowering so the
compiler can use it across the factorization and its caller. The
factor-entry control still spills one additional register pair near
the end of the indexed gather, extending the stack frame by eight
bytes. Expressing the penultimate gather bound in lane coordinates
restores the reference's 1,056-byte frame and passes the full numerical
replay. Initializing the top tail slot before its conditional load
also restores the reference frame with the original signed gather.
This build matches the archived accelerations and the gather index
instruction. The next instruction, at byte `0xc0`, differs in how
CUDA schedules the uniform lookup stride.
The paired graph result qualifies the cuSolverDx exception. Keep the
acceleration, factor, and failed-pivot checks in the inertia regression
gate. [Standalone inertia comparison](../../../../examples/benchmarks/agibot_speed/README.md#direct-cuda-force-inertia-and-euler-replay)

The 8,192-world Sim profile ran 24 policy decisions per lane at 20 ms
with the stock Warp 4.2 preview backend. It completed 196,608 transitions
and one browser WASM PPO update in 57.3 s after setup and warmup. Advance
requests took 41.8 s, including 2.11 s of physics stream intervals.
The runner spent 8.74 s serializing observations, 4.73 s packing their
Python objects, and 3.21 s decoding actions. Its device readback took
15 ms. The request and response bodies on the Node-to-runner connection
totaled 280 MB. The PPO update spent 6.63 s on episode input bindings and
2.55 s in 16,384 gradient reads. A short Nsight capture confirmed 347 ms
of CUDA kernels and 1.48 ms of PCIe copies across four Sim decisions.
The separate profiled MJLab 4.2 run used the same lane count and cadence.
It spent 2.05 s in physics stream intervals and 0.30 s on GPU PPO in a
2.53 s collection and update. The PPO implementations differ, so these
profiles identify host overhead rather than qualifying native training
parity.

A later local comparison ran three updates per variant at the same lane
count and decision cadence with binary WebSocket transport and the same
batched WASM learner. The Sim rate rose from 23,475 to 24,625 transitions/s
after reusing observation layouts, generating one noise vector per paired
sample, and validating each transition once per update. Mean host actor
time fell from 1.77 s to 1.13 s per rollout. The new run spent 5.23 s in
physics requests per rollout, of which 2.02 s was measured on the GPU.
The browser and runner exchanged about 104 MB per rollout. This leaves
the per-decision host handoff as the largest remaining measured cost.
Replay of 108 requests matched bitwise with fixed observations, including
actions after the first PPO update. Independently simulated runs can
produce different observations, so the replay isolates the host changes.

The resident controller replay joins Modelica observations, the hosted
policy, and Modelica motor effort in a three-launch CUDA graph. At 8,192
worlds on the RTX 3090, the isolated actor took about 0.11 ms and the
combined graph took about 0.24 ms per decision. All 237,568 linear
actions and motor efforts matched the host-action control bitwise. The
isolated tanh path was within three ULP of the host calculation. The
replay covers the controller connection using the existing velocity-task
actor. The full physics and PPO graph needs its own throughput measurement.
[Resident policy replay](../../../../examples/benchmarks/agibot_speed/README.md#resident-policy-and-actuator-replay)

The Rust replay also inserts the generated state gather and motor scatter
into the native rigid-body graph. At 320 worlds across 24 substeps, all
1,605,120 bridge cells, 276,423 broadphase candidate records, and
49,402,560 physics-stage values matched bitwise. This replay supplies
archived efforts and constraint-solver inputs. A live
comparison with MJLab's default Warp 4.2 configuration reproduced a
3.73e-8 position difference after one substep between two stock runs with
matching initial commands. Use the captured Warp snapshots for bitwise
stage checks and qualify a reproducible live workload separately.

The native Newton replay now derives the packed mass matrix, bias, passive
forces, and motor efforts from the resident pose. The generated stages feed
Newton initialization on the same device buffers, and the Euler tail updates
the pose and warm start in place. On the RTX 3090, the free-motion and seeded
collision captures each matched 118,560 dynamics outputs and 21,768 Euler
outputs bitwise over 24 snapshots against Warp 4.1. The replay uses captured
sparse constraint rows and exercises the Euler integrator. MJLab's timed
training workload uses Warp 4.2 and `implicitfast`.
[Native Newton replay](../../../../examples/benchmarks/agibot_speed/README.md#resident-dynamics-through-euler)

The collision replay can also recompute the contact row velocities and
scalar row parameters. The CUDA graph runs an eight-lane partial sum,
captures the deterministic radix and binned reduction, and passes those
results to the contact row update before Newton. In the seeded collision
capture, 17,568 contact values matched Warp 4.1 bitwise, and the solver
and Euler checks still matched. The graph receives the contact records,
Jacobians, and allocation from the reference fixture.
[Resident rigid contact rows](../../../../examples/benchmarks/agibot_speed/README.md#resident-rigid-contact-rows)

The next native stage generates the rigid contact Jacobian from live subtree
centers and motion axes. It writes 26,352 contact coefficients and their
column indices bit for bit in the seeded collision replay. These buffers
feed the velocity reduction and every Newton consumer. The fixture still
supplies collision records, sparse row allocation, and the non-contact
rows. The compact snapshot launch and its output ABI differ from the pinned
Warp contact-Jacobian entry. The native kernel used 40 registers per thread
and zero local bytes per thread in the traced replay. The corresponding
Warp cubin reports 80 registers per thread. These measurements describe
different launch contracts.
[Resident rigid contact Jacobian](../../../../examples/benchmarks/agibot_speed/README.md#resident-rigid-contact-jacobian)

The native graph can derive rigid contact row widths, sparse offsets,
active row counts, and JTDAJ group tables from the recorded contacts. The
collision verifier matches the allocation of 2,196 rows and runs the same
Jacobian, Newton, and Euler checks downstream. The allocator begins from
captured non-contact rows and uses the recorded contact order. Its direct
ordered pack differs from Warp's reservation and permutation sequence.
[Resident rigid contact allocation](../../../../examples/benchmarks/agibot_speed/README.md#resident-rigid-contact-allocation)

The native graph now publishes plane-capsule contact geometry from the live
body pose and NXN candidate queue. The seeded collision replay matches all
866 candidate records and 7,137 geometry values from 549 contacts. The
generated count, distances, positions and frames feed the allocator and
Jacobian in the same CUDA graph. The verifier retains the captured record
order and material parameters. The endpoint calculation uses explicit fused
operations to reproduce the Warp Binary32 result.
[Resident collision geometry](../../../../examples/benchmarks/agibot_speed/README.md#resident-collision-geometry)

The contact publication replay removes the captured slot and material inputs
for the plane-capsule path. The device produces the ordered records and
feeds them to contact allocation, Jacobian assembly, and row updates.
Stock, varied-material, and contact-disabled fixtures match through
Newton and Euler. The serial publication scan took 73.7 µs in a single
24-snapshot trace. Warp's atomic publication and sort remain the deployment
reference. The standalone graph now adds convex contacts and produces
the equality, joint-limit, and DOF friction rows on the device. An
independent 24-world self-contact replay checked 2,134 contacts and
221,184 output words over 24 consecutive steps.
[Resident contact publication](../../../../examples/benchmarks/agibot_speed/README.md#resident-contact-publication)

## Delivery sequence

### PR 1 — Record the reference deployment and candidate provenance

- Pin the exact robot geometry, initial state, actuator mapping, task,
  numerical settings, batch sizes, policy checkpoint and seeds, GPU
  architecture, driver, and toolchain. Use the SONIC 089 model on both sides of
  the AgiBot comparison.
- Export the reference's entry and cubin hashes, reachable calls, parameter
  ABI, grid and block dimensions, conditional and child-graph edges, buffer
  layouts, and captured stage inputs and outputs. Include the temporary setup
  and diagnostic kernels.
- For each graph entry, record its originating module, owning Modelica
  function when available, and the remaining work to generate or check it.
  Track the closeout inventory for both robots. Preserve upstream attribution
  on derived implementations and CogniPilot attribution on Rumoca work.

**Exit test** — Reproduce both pinned baseline captures. Account for every
launch and every graph edge, including entries whose names stay the same.

### PR 2 — Construct and run the graph in Rust

- Extend the prepared schedule to describe launch partitions, typed live
  buffers, parameter ABI, scratch lifetimes, aliases, dependencies, and
  conditional regions. Derive these facts from Solve IR and specify the
  reference block sizes, precision, and tuning policy in `target.toml`.
- Make the Rust runner allocate the buffers and build the graph directly
  from prepared artifacts. Reuse the verified standalone scatter modules.
  Put reset, initialization, state export, and observation on the normal
  model entry points. Reuse the same runner for both robot models.
- Bring up the matched AgiBot free-motion step first, including kinematics,
  mass and inertia, actuation, and integration. Keep the graph and stage
  buffers resident across the 24-step sequence.

**Exit test** — The candidate free-motion executable starts in a clean
environment without the reference libraries. It matches the frozen reference
at each stage and across the full rollout, with launch topology and argument
layouts checked.

### PR 3 — Complete the Modelica collision and constraint inputs

- Bring the matched geometry, pair masks, shape parameters, and body mappings
  into the Modelica packages. Retain source provenance and validate asset
  units and frames against the frozen reference data.
- Close the remaining broad-phase scan and compaction, convex dispatch,
  manifold handling, contact grouping, remapping, and sparse row packing.
  Carry the stable tie rules, ordering keys, capacity limits, and ownership
  through the checked schedule.
- Exercise ground contact, self-contact, grazes, empty contacts, and overflows.
  Include the different contact capacities used by AgiBot and MicroDuck.

**Exit test** — On identical inputs, compare pair IDs, contact counts and order,
witnesses, live row counts, sparse indices and values, and overflow status.
Run the generated stages inside the native Rust graph.

### PR 4 — Close solver, control, and machine-code parity

- Carry factorization, residual and force updates, warm starts, line search,
  solver convergence, and the conditional control launches into the prepared
  graph. Move any remaining fills, scans, sparse copies, and diagnostic
  launches onto the same deployment contract.
- Close the Binary32 and Binary64 binned reduction and publication instruction
  differences. Preserve floating-point operation order, widening, narrowing,
  and contraction as checked compiler facts. Require one matching generated
  implementation for each pinned stage.
- Compare the loaded cubin entries and their reachable device functions
  against the frozen reference. Verify relocation differences by resolving the
  target symbol and data. Record a qualifying numerical and timing result
  for the SONIC 089 inertia exception. Resolve other instruction differences.

**Exit test** — Both robots complete standalone contact rollouts. Save the
bitwise comparisons of contacts, constraints, forces, and state alongside the
launch, ABI, and machine-code checks. Every reachable entry has a provenance
record and evidence for the pinned parity contract.

### PR 5 — Complete standalone training and the throughput gate

The short hosted-policy test compares a native Rust graph with stock
MuJoCo Warp 4.1.0 on the same RTX 3090. Each timed sample includes
24 worlds, six decisions, four substeps per decision and five full-batch
PPO epochs. Both arms use identical Modelica controller and learner
kernels. The reference runs in a separate process. The native graph
matches deterministic ALL on the checked state, observations, actions,
rewards, terminal flags and all 2,880 final parameter and Adam words.
The additional default NONE timing uses unordered reductions and has
no bitwise comparison. Use that column for the speed target.

| Robot and schedule | Rumoca transitions/s | Warp ALL | Warp NONE | Rumoca / NONE |
| --- | ---: | ---: | ---: | ---: |
| AgiBot, full Hessian scatter | 270.11 | 254.54 | 4,963.20 | 0.0544× |
| MicroDuck, staged dense Newton | 2,856.57 | 1,838.28 | 6,952.58 | 0.4109× |

These are five-sample medians for a single repeated, short update with
a linear policy. The test resets weights and optimizer state outside
each sample. Later tests below carry optimizer state across updates
and vary the batch size. The published networks and end-to-end MJLab
throughput remain separate gates.

Against deterministic ALL these rates are 1.0612× for AgiBot and
1.5539× for MicroDuck. The staged MicroDuck solver raised throughput
from 506.12 transitions/s on the serial deployment. A separate Nsight
trace counted 25 graph submissions and 217 line searches in each arm.
Both used 24 blocks of 32 threads for line search. Rumoca used 69
registers and zero bytes of dynamic shared memory per block versus
90 registers and 80 bytes in Warp. The compact 64-row native schedule
avoids replaying Warp's counter records across 1,500 padded rows.
The numerical checks do not imply identical machine code.

#### First deterministic optimizations

The baseline above is preserved at `2fa4d4441`. The following measurements
use the same 24-world protocol. Each comparison times the Warp reference
again. All rates count policy transitions, including five PPO epochs in
the elapsed time. Ratios use the within-run medians, since GPU load varies.

| Robot | Rumoca ms/update | Warp ALL ms/update | Rumoca transitions/s | Warp ALL transitions/s | Rumoca / ALL |
| --- | ---: | ---: | ---: | ---: | ---: |
| AgiBot | 129.202 | 621.680 | 1,114.53 | 231.63 | 4.8117× |
| MicroDuck | 19.219 | 84.977 | 7,492.59 | 1,694.58 | 4.4215× |

* AgiBot used `--scatter-capacity 4096 8192 1024`. The three pooled
  buffers hold 98,304 initial Hessian, 196,608 incremental Hessian and
  24,576 transpose records. The producer order within the sorted keys,
  binned arithmetic and solver limits are unchanged. Tests with smaller
  pools triggered each overflow check and completed at full capacity.
  The timed run needed no retry. A separate Nsight trace showed the
  same 55 submissions and 12,752 native kernels. Keyed reduction and
  radix onesweep fell from about 85% to 45% of native kernel time.
* MicroDuck assigned each world separate blocks for spatial frames,
  inertia and forces, and constraint assembly. Those stages previously
  took 46% of kernel time. Reading the packed mass lookup tables directly
  removed the 2,512-byte thread stack from the mass products. The 21
  gradient contributions now fit in one warp with the shared Modelica
  binned operators. Nsight counted 2,818 native kernels, down from 4,236,
  with the same 25 submissions, 217 line searches and five Adam updates.
  Both longer recorded-target checks matched all 113,205 active rows.

The scatter calibration below measures live record counts on device before
choosing a sort size. Keep the reference contact order and rounding at box corners.
MicroDuck's initial Hessian, gradient norm and ray each took roughly 12%
of native kernel time in the new profile.

#### AgiBot across PPO updates

On the same RTX 3090 the compact deterministic AgiBot deployment ran
five consecutive PPO updates per sample with `--training-updates 5`.
Each update collected 144 fresh transitions over six decisions in 24
worlds, then trained for five full-batch epochs. The policy, critic and
Adam state remained on the GPU across all five updates. The timed region
includes four resets to the same initial robot pose with fresh noise.

The median of five samples for 720 transitions was 586.340 ms for Rumoca
and 2,827.776 ms for deterministic Warp ALL. This gives 1,227.96 versus
254.62 policy transitions/s, or **4.8228×**. The untimed comparison
matched 1,310,400 physics and status words, 45,360 controller values and
14,400 parameter and Adam words bitwise. Timed samples checked the last
state and optimizer after synchronization. A separate three-update
Nsight capture counted 167 submissions, two device resets, 15 Adam
launches and zero phase mismatches in each arm. The native graph used
39,166 kernels and Warp used 69,312. This measures the hosted linear
policy on short episodes. Long walking episodes, the published policy
and large-batch MJLab training remain open comparisons.

#### Per-world AgiBot gradient reduction

`--warp-gradient` assigns each world 32 threads. Lanes 0 through 28 each
process two axes, and the last three lanes process one. They reuse
MicroDuck's generated binned sum and rounding operators. This removes
the fixed-width gradient sort while retaining keyed reduction for the
sparse Hessian and force transpose.

| Five-update schedule | Median ms | Policy transitions/s |
| --- | ---: | ---: |
| Stock MuJoCo Warp 4.1.0, deterministic ALL | 2,823.703 | 254.98 |
| Rumoca keyed gradient, replay of the same archive | 571.794 | 1,259.19 |
| Rumoca local gradient, paired with Warp | 535.907 | 1,343.52 |

The local path gained 6.7% over the keyed replay and achieved **5.2690×**
the paired deterministic throughput. The extra 357,120 initial and final
gradient components and squared norms matched bitwise across the five
updates. They were recorded outside timing. The existing trajectory,
controller and optimizer checks also passed.

In a three-update Nsight run, both engines made 72 initial and 442
subsequent gradient launches. The local kernel used 24 blocks of 32
threads and 82 registers per thread. Stock Warp used six blocks of
256 threads and 24 registers per thread. The native kernel count dropped
from 39,166 to 36,226. Both engines submitted 167 graphs and performed
only device-to-device copies in the measured interval.

An isolated MicroDuck rerun checked the shared reduction with one PPO
update per sample. Across five samples the medians were 18.681 ms for
Rumoca and 76.327 ms for deterministic Warp ALL, or 7,708.26 and 1,886.63
policy transitions/s (**4.0857×**). All 23,848 contact and constraint
rows and 2,880 actor, critic and Adam values matched bitwise.

#### Scaling the deterministic hosted policy

The RTX 3090 paired test at 320 worlds used two consecutive updates,
six decisions per world per update, four substeps per decision and five
full-batch PPO epochs per update. The 3,840 transitions include both
rollouts and PPO, with actor, critic and Adam state carried across the
episode reset. These are medians of three unprofiled samples using
`--scatter-capacity 4096 8192 1024 --warp-gradient`.

| Engine | Time per sample (ms) | Policy transitions/s |
| --- | ---: | ---: |
| Rumoca | 1,105.054 | 3,474.94 |
| MuJoCo Warp 4.1.0 deterministic ALL | 16,872.485 | 227.59 |

The **15.2685×** throughput ratio is specific to this linear policy and
deterministic reference. Warmup matched 8,893,440 physics and status
values, 241,920 controller values and 5,760 PPO words bitwise. A separate
129-world check covered a partial block. A 24-world MicroDuck rerun with
the same learner and one update per sample measured 6,995.68 versus
1,691.41 policy transitions/s across three samples (**4.1360×**).

An independent Nsight Systems trace found 111 submissions on each side,
no transfers off device during timing and ten Adam launches per engine.
Both launched 48 initial Hessian grids of 4,400 blocks of 128 threads and
344 incremental grids of 2,920 blocks of 256 threads. Register counts
differed. CUB reduce-by-key and radix one-sweep kernels accounted for
80.09% of native kernel time and 94.31% of reference kernel time.

#### Calibrated scatter and convex storage

On the 320-world, two-update workload above, `--fit-scatter` measured
950,400 initial Hessian, 1,536,742 incremental Hessian and 164,184
transpose records at their respective peaks. The fitted budgets were
2,970, 4,803 and 514 records per world. The median native sample fell
from 1,105.054 to 836.171 ms. Nsight recorded 111 submissions and no
calibration probes or off-device copies in the measured run. The peaks
depend on the trajectory, so overflow checks remain active.

For AgiBot convex collision, Solve determines the storage required by a
Modelica call including nested calls. Each GPU worker reuses its own
335,368-byte frame across candidate pairs. The graph allocator fits whole
64-thread blocks into a configurable budget. A 21 MiB budget exercised
the grid stride with one block on the reference and directed box cases.
All 91 published contacts matched. A 20 MiB budget failed before launch.
The linked entry's frame dropped from 68,080 to 2,192 bytes per thread.
The independent 4,096-byte limit on the compiled entry catches a return
to oversized local frames. It does not bound all CUDA context memory.

#### Training with default and deterministic Warp reductions

These RTX 3090 measurements used MuJoCo Warp 4.1.0 and Warp 1.20.1.
Each entry is the median of five warmed samples from submission through
synchronization. A sample collects six decisions per world over 24
physics ticks and runs one update of five full-batch PPO epochs. Both
engines use the same Modelica linear actor, critic and learner. The unit
is **policy transitions per second**, including PPO time. Compilation,
graph capture, scatter calibration and reference checks are outside the
interval. These short samples do not measure learning progress or the
stock MJLab neural network.

| Model | Worlds | Rumoca | Warp ALL | Warp NONE (default) | Rumoca / ALL | Rumoca / default |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| AgiBot 089 | 369 | 4,751.63 | 250.26 | 36,593.25 | 18.9865× | 0.1299× |
| MicroDuck | 8,192 | 161,447.78 | 13,425.10 | 187,888.72 | 12.0258× | 0.8593× |

The bitwise comparison uses deterministic ALL. It covered 5,127,624
physics and status values and 139,482 controller values on AgiBot,
8,145,176 constraint rows on MicroDuck, and all 2,880 actor, critic and
Adam words on each robot. Default Warp permits different reduction order
and trajectories. Its column measures throughput only.

* AgiBot used `--rollout-worlds 369 --training-updates 1 --rollout-samples 5
  --scatter-capacity 4096 8192 1024 --warp-gradient --fit-scatter
  --compare-warp-default`. The deterministic Hessian sort workspace
  required 2,065,992,447 bytes. Warp's signed 32-bit byte-array dimension
  limited this paired fixture to 369 worlds on this device.
* MicroDuck used `--walking-worlds 8192 --timing-samples 5
  --reuse-physics-graphs --default-warp-control`. This is the fixture's
  configured ceiling. A separate 24-world Nsight trace verified the
  shared step and forward graphs. Warp submitted 60 graphs and Rumoca
  submitted 25. Both ran five Adam epochs with zero phase errors and
  zero off-device copies.

Neither batch establishes the hardware maximum for default Warp.
Sampling process memory every 100 ms gave these peaks in MiB.

| Model | Rumoca timed process | Rumoca calibration | Warp reference process |
| --- | ---: | ---: | ---: |
| AgiBot 089 | 3,124 | 3,222 | 6,678 |
| MicroDuck | 3,760 | n/a | 19,116 |

The reference process runs both modes and includes frameworks, graph
storage and validation. Its peak cannot be attributed to default Warp
alone. The AgiBot run allocated 6,400 worker frames with the default
2 GiB budget. The earlier unframed kernel peaked at 8,990 MiB in the
timed process and took 429.571 ms per update. The framed run used 65%
less peak memory and took 465.945 ms. Recheck throughput on an idle
card before attributing the timing difference entirely to storage.

#### AgiBot with direct binned scatter and grouped convex contacts

The optimized run repeated the 369-world comparison above with 128 PPO
gradient threads, `--direct-scatter --warp-contact-pack --packed-mass-gather`
and a convex cubin built with `--convex-local-bytes 256`. The fitted
capacities were 2,970 initial Hessian, 4,798 incremental Hessian and
513 transpose records per world.
The measured interval still included all 24 ticks and five PPO epochs.

| RTX 3090 deployment | Median ms per update | Policy transitions/s | Rumoca throughput relative to this row |
| --- | ---: | ---: | ---: |
| Rumoca | 88.888 | 24,907.67 | 1.0000× |
| Warp deterministic ALL | 8,576.605 | 258.14 | 96.4875× |
| Warp default NONE | 58.010 | 38,165.65 | 0.6526× |

All 5,127,624 Newton values, 139,482 controller values and 2,880 learner
words matched the deterministic control bitwise. The separate 274-pair
and 24-pair collision probes matched 36,952 GJK, EPA and manifold words
including 91 published contacts. The largest convex kernel frame was
3,296 bytes per thread. The family queue used 708,500 bytes in addition
to 6,336 worker frames of 335,704 bytes each.

Nsight Systems traces of the warmed replay put the original five convex
launches at 37.1 ms per update. Changing the Modelica support and cutoff
paths reduced that to 25.7 ms. Grouping the candidates by geometry pair
reduced it to 12.3 ms. Moving small arrays into private storage brought
the convex stage to 8.6 ms. Queuing only destinations with a contribution
reduced binned publication from 29.7 to 21.3 ms. Splitting long lists
over four threads gave no improvement in the five-sample comparison.
These stage times come from separate traces with CUDA graph node tracing
enabled. The table uses unprofiled samples. The schedule calibrated on
the same workload predicted 88.312 ms for 55 submissions, 0.65% below
the median. Planning on the CPU took 58 microseconds.
That prediction does not establish accuracy on an unseen graph or GPU.

#### Shared Modelica reduction and compact inertia

Both models now have the option to build their reduction kernels with
`cuda-binned --aligned-bins`. The new Modelica operators matched all
31,320 output words in the standalone Warp comparison, including
16,320 cancellation cases. AgiBot took 76.415 ms per update with these
operators and the original inertia layout. Adding `--compact-inertia`
removed the shared index tile and reduced dynamic shared memory per
block from 30,304 to 15,408 bytes. The inertia cubin shrank from 225,952
to 114,656 bytes. All 936,960 accelerations in the separate 320-world
archive matched bitwise.

These RTX 3090 trials used fresh Warp controls and the same hosted
linear policy, six decisions, 24 physics ticks and five full-batch PPO
epochs per update. The rows show the median of five warmed trials in
policy transitions per second. Setup, calibration, validation and
rendering are excluded. The world counts are the fixture limits above.

| Model | Worlds | Rumoca | Warp ALL | Warp NONE (default) | Rumoca / ALL | Rumoca / default |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| AgiBot 089 | 369 | 33,640.00 | 258.28 | 37,084.23 | 130.2474× | 0.9071× |
| MicroDuck | 8,192 | 167,342.46 | 13,688.73 | 192,053.99 | 12.2248× | 0.8713× |

The same physics, control and learner checks passed against deterministic
ALL, including all 2,880 actor, critic and Adam words on each robot.
Default Warp is a throughput control only. Closing the default gap at
these batch sizes requires saving 6.113 ms per AgiBot update and
37.793 ms per MicroDuck update.

Separate Nsight Systems traces put AgiBot's 48 inertia launches at
13.28 ms per update before the layout change and 1.74 ms after it.
The compact run spent 8.78 ms publishing binned results and 8.59 ms
on convex contacts. The calibrated schedule predicted 72.358 ms over
55 submissions, 9.94% above the 65.815 ms unprofiled median. CPU
planning took 62.86 microseconds.

#### Contact and Newton variants

The [optional deployments](../../../../examples/benchmarks/agibot_speed/README.md#measuring-the-optimized-deterministic-deployment)
rebuild the contact rows, plane publication and contiguous ray products.
These four trials also cache the cooperative search panels. The first
uses the older convex support graph. The other three store each vertex
with its ordered neighbors. The last two also run an isolated gradient
probe outside the timed region. Each median uses five warmed, synchronized
updates with 369 worlds, six decisions, 24 physics ticks per world,
128 gradient threads and five full-batch linear PPO epochs.

| Deployment | Rumoca ms | Rumoca transitions/s | Default Warp ms | Rumoca / default throughput |
| --- | ---: | ---: | ---: | ---: |
| Fused scatter, earlier support | 60.253 | 36,745 | 60.867 | 1.0102× |
| Separate indexing, packed support | 61.566 | 35,961 | 59.754 | 0.9706× |
| Fused scatter, packed support | 60.243 | 36,751 | 58.575 | 0.9723× |
| Fused scatter, packed support, repeat | 62.477 | 35,437 | 58.143 | 0.9306× |

The last two runs delivered 42–48% more transitions per second than the
88.888 ms Rumoca build. Neither beat the paired default control. Separate
builds and varying clocks limit what these timings say about individual
switches. The deterministic reference matched all 5,127,624 Newton
values, 139,482 controller values and 2,880 learner words on each run.
Default Warp permits unordered reductions and serves only as a timing
control. This experiment excludes the browser, setup and validation.
It does not measure MJLab's default learner or convergence to walking.

An archived 24-world trajectory also passed two consecutive updates
with the new scatter, contact and panel options, carrying Adam state
across the boundary. The earlier convex and initial kernel binaries
were used for this compatibility check.
Repeating with one record per world for each scatter buffer triggered
an initial Hessian overflow. The replay restarted with full capacity
and passed the same two updates.

#### Unordered accumulation on the RTX 3090

The [AgiBot comparison](../../../../examples/benchmarks/agibot_speed/README.md#measuring-the-optimized-deterministic-deployment)
adds `--compare-atomic-scatter` to the fused, cached, packed-support
deployment. This is a throughput experiment. The exact deployment runs
first and must still pass. Both Rumoca processes use the same generated
producers. The additional process deposits contributions directly into
the initialized Hessian and generalized force using FP32 atomic adds.
It skips the corresponding list publication kernels. The gradient norm
still uses a binned sum and contact and constraint ordering stay fixed.
The [reduction discussion](hybrid-expression-graphs.md#4-separate-reduction-semantics-from-synchronization)
explains why this also changes a dependency on the initial matrix.

Each sample includes collection, collision, integration and five
full-batch linear PPO epochs with Adam. All arms restart from the same
state, policy, optimizer and exploration draws. One update advances 369
worlds by six decisions with four physics ticks per decision. Throughput
counts 2,214 transitions per synchronized update. Each row reports a
median in milliseconds. Only paired rows time stock MuJoCo Warp 4.1.0
in the same invocation.

| Trial | Samples | Rumoca deterministic | Rumoca atomic | Warp default | Atomic / default throughput |
| --- | ---: | ---: | ---: | ---: | ---: |
| Archived inputs | 11 | 62.118 | 56.483 | — | — |
| Paired | 9 | 66.548 | 50.824 | 58.727 | 1.1555× |
| Paired repeat with persistent fault checks | 9 | 59.888 | 54.094 | 57.720 | 1.0670× |
| Paired with revised force recovery | 9 | 59.905 | 49.479 | 58.993 | 1.1923× |
| Paired with parallel Newton branches | 9 | 59.404 | 49.598 | 58.095 | 1.1713× |
| Paired with sparse Newton setup | 9 | 60.165 | 50.418 | 58.084 | 1.1521× |
| Paired with warm-start branch hints | 9 | 59.051 | 57.516 | 58.147 | 1.0110× |
| Replay of the warm-start trial inputs | 51 | 59.030 | 49.565 | — | — |
| Replay with sparse initial products | 51 | 59.950 | 52.066 | — | — |
| Paired with sparse initial products | 9 | 57.829 | 50.866 | 58.992 | 1.1597× |

The sparse Newton setup and warm-start trials differed in their branch hints.
The atomic samples in the second trial ranged from 50.246 to 62.206 ms.
The first 51-sample repeat kept the hints and reused that trial's saved inputs.
It measured 44,668 atomic versus 37,506 deterministic policy transitions/s.
Atomic update times at the 10th and 90th percentiles were 48.397 and
50.771 ms. The repeat did not retime Warp. The spread between paired
trials precludes attributing a speed change to the hints alone.
In the long replay's atomic warmup, contact counts agreed on all 8,856
world steps, iteration counts differed on 75 and the maximum absolute
difference over actor, critic and Adam values was 1.55 × 10⁻⁵.

The sparse initial products replay reused the same inputs. It measured
42,523 atomic versus 36,931 deterministic policy transitions/s. Atomic
updates took 50.566 to 54.215 ms between the 10th and 90th percentiles.
In the atomic warmup the contact count changed on one world step and
the iteration count changed on 74. Maximum absolute differences were
2.74 × 10⁻⁶ for generalized position, 2.90 × 10⁻⁴ for velocity, 15.46 for
acceleration and 2.05 × 10⁻⁵ over actor, critic and Adam values.

The paired sparse initial products trial measured 43,526 atomic and
38,285 deterministic Rumoca policy transitions/s against 37,531 for
default Warp. All nine atomic samples (49.685–55.364 ms) finished
below the fastest default Warp sample (56.626 ms). The two engines ran
sequentially on one RTX 3090. The atomic warmup matched all contact
counts, changed 77 solver iteration counts and differed by up to
4.05 × 10⁻⁵ across actor, critic and Adam values. The deterministic path
matched Warp on 5,136,480 physics and status values, 139,482 controller
values and 2,880 actor, critic and Adam values.

The parallel run measured 44,639 policy transitions/s for atomic Rumoca
and 38,110 for default Warp. Relative to the deterministic capture, the
atomic warmup changed the contact count on one of 8,856 world steps and
the solver iteration count on 63. The maximum absolute difference across
actor, critic and Adam values was 1.84 × 10⁻⁵. This comparison measures
throughput on the hosted linear policy workload. It cannot establish
learning equivalence or end-to-end performance in mjlab.

The table uses single-pass row reservations in both Rumoca columns.
In a separate nine-sample replay, `--row-counter` also ordered the changed
row IDs before incremental Hessian assembly. That replay took 84.422 ms
per update (26,226 transitions/s) and matched 5,136,480 Newton and status
values, 139,482 controller values and 2,880 PPO words bitwise.

The repeat with persistent fault checks retained collision and Newton errors across all ticks of
each sample. The deterministic warmup checked 5,136,480 Newton and
status words, 139,482 controller values and 2,880 learner words.
Atomic Rumoca measured 40,929 transitions/s, deterministic Rumoca
36,969 and default Warp 38,357. Stock Warp took 64.168 ms with only
`CONTACTS | CONSTRAINT` enabled and 8,658.736 ms with `ALL`.
The intermediate control retains canonical contact and constraint
order. Its other reduction implementations can differ from Rumoca's.
Each arm ran separately, so clock variation can affect the ratios.

The first paired warmup found 72 different iteration counts in 8,856
world-steps, with identical contact counts. The largest absolute
difference across actor, critic and Adam state was 3.37 × 10⁻⁵.
In the repeat, 66 iteration counts and one contact count differed.
The maximum absolute changes were 3.44 × 10⁻⁶ for generalized position,
3.24 × 10⁻⁴ for velocity, 14.59 for acceleration and 1.42 × 10⁻⁵ for the
learner state. Recomputing PPO in Rust from each atomic warmup's own
transitions gave a maximum weight error of 3.47 × 10⁻¹⁸ in both.
Agreement on the learner calculation does not establish trajectory
equivalence.

The third paired trial used the revised Modelica force recovery in
both Rumoca runs. The deterministic warmup again matched all Newton,
controller and learner words. Atomic Rumoca measured 44,747 policy
transitions/s, deterministic Rumoca 36,959 and default Warp 37,530.
The atomic warmup changed one contact count and 62 iteration counts
across 8,856 world-steps. The largest absolute differences were
2.81 × 10⁻⁶ in position, 4.26 × 10⁻⁴ in velocity, 23.84 in acceleration
and 3.12 × 10⁻⁵ in the learner state. These short trials measure
throughput. They cannot isolate a speed effect of the force expression
or predict the quality of a trained policy.

MicroDuck's dense solver assigns each transpose and Hessian output to
one writer. There is no equivalent unordered scatter to time there.
These results do not measure a complete MJLab session, a default
RSL-RL network or learning across successive updates.

#### One 24-decision episode on the RTX 3090

The [standalone GPU training benchmark](../../../../examples/benchmarks/agibot_speed/README.md#standalone-gpu-training)
accepts `--rollout-decisions 24`. Each world advances through 96 consecutive
5 ms physics ticks from one pose. The policy acts at 50 Hz. A single
advantage calculation spans all 24 decisions. Timing includes the rollout
and five full-batch PPO epochs with Adam through final synchronization.
The three timed configurations share the generated linear actor, critic,
learner, initial state and exploration draws. They run sequentially on the
same device. The default Warp column uses MuJoCo Warp 4.1.0 with
`implicitfast` and unordered reductions. The Rumoca columns use the
sparse initial products configuration above. Times are medians in ms.

| Worlds | Samples | Rumoca deterministic | Rumoca atomic | Warp default | Atomic transitions/s | Atomic / default throughput |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 4 | 7 | 80.329 | 71.399 | 84.939 | 1,345 | 1.1896× |
| 369 | 5 | 230.684 | 198.312 | 220.088 | 44,657 | 1.1098× |

With four worlds the deterministic path matched Warp ALL on 222,720 Newton
and status values, 6,048 controller values and 2,880 actor, critic and Adam
values bitwise. Atomic samples took 68.873–76.622 ms. Default Warp took
81.366–89.241 ms. The atomic warmup changed one solver iteration count
in 384 world-steps and no contact counts. Its maximum absolute difference
across actor, critic and Adam values was 1.73 × 10⁻⁴.

At 369 worlds, each update collects 8,856 policy transitions in 35,424
physics world-steps. Atomic Rumoca took 197.617–200.344 ms per update,
compared to 219.199–235.076 ms for default Warp. The latter achieved
40,238 transitions/s. Ordered Rumoca achieved 38,390 transitions/s.
Its warmup matched Warp ALL on 20,545,920 Newton and status values,
557,928 controller values and 2,880 learner values bitwise.

Relative to the deterministic trajectory, the atomic warmup changed
one contact count and 248 solver iteration counts. The maximum absolute
differences were 8.54 × 10⁻⁶ for generalized position, 6.62 × 10⁻⁴ for
velocity, 31.67 for acceleration and 3.00 × 10⁻⁵ across actor, critic
and Adam values. The default Warp warmup also changed one contact
count and changed 231 iteration counts. Both unordered warmups ran
117,329 Newton iterations in total, compared to 117,303 with Warp ALL.

A separate four-world Nsight Systems trace used `--row-counter` and
two consecutive deterministic updates. Each engine submitted 435 graphs
in the expected order. There were 48 decisions, 144 held actions, 192
physics steps, 48 transitions, two updates and one device reset between
episodes. Each engine launched Adam ten times, with no off-device copies
inside the timed interval. All 30 learner slots agreed on launch geometry.
Both episodes matched bitwise. Rumoca ran 101,050 kernels and Warp ran
140,253. Matching submissions and learner launch geometry does not
establish instruction parity for the physics kernels.

This measures throughput for fixed-length episodes. The MJLab target
also needs its multilayer networks, minibatches and in-rollout resets.
The atomic comparison does not establish numerical parity or policy quality.

After matching the Hessian seed, a separate seven-sample four-world run
took 80.691 ms with deterministic Rumoca, 71.173 ms with atomic Rumoca
and 84.106 ms with default Warp. Atomic Rumoca achieved 1,349 transitions/s,
or 1.1817× default Warp throughput.

Repeating the 369-world test after that change gave the following warmed
medians over five updates per configuration. Each update still covers
8,856 policy transitions, 35,424 physics steps and five full-batch linear
PPO epochs.

| Configuration | ms per update | Transitions/s | Throughput / default Warp |
| --- | ---: | ---: | ---: |
| Rumoca atomic | 197.206 | 44,907 | 1.1309× |
| Rumoca deterministic | 225.967 | 39,192 | 0.9869× |
| MuJoCo Warp 4.1.0 default | 223.012 | 39,711 | 1.0000× |

Atomic samples ranged from 193.052 to 199.462 ms. Default Warp samples
ranged from 220.084 to 238.464 ms. Rumoca's unordered FP32 accumulation
applies to the Hessian and generalized force. The atomic warmup differed
from the deterministic run in one contact count and 240 solver iteration
counts. The largest absolute difference among the 2,880 actor, critic and
Adam values was 3.09 × 10⁻⁵. The ordered run again passed the full bitwise
checks against deterministic Warp.

#### MJLab actor and critic forward parity

The [network replay](../../../../examples/benchmarks/agibot_speed/README.md#check-the-mjlab-actor-and-critic)
captures RSL-RL 5.5.2 during the first SONIC 089 update in MJLab
`ee7df03` with MuJoCo Warp 4.2.0. The actor and critic take 32 features
through 512, 256 and 128 ELU units. Their output widths are 29 and 1.
The RTX 3090 replay compared normalization, four affine outputs and three
activations per call. All counts below are binary32 values.

| Worlds | Rows per minibatch | Actor matched / checked (44 calls) | Critic matched / checked (45 calls) |
| ---: | ---: | ---: | ---: |
| 4 | 24 | 1,067,328 / 1,067,328 | 1,058,500 / 1,058,500 |
| 8 | 48 | 2,134,656 / 2,134,656 | 2,117,000 / 2,117,000 |

Two deployment details affected the four-world result. Evaluating the
negative branch with separate binary32 exponential and subtraction
first diverged at the first activation. CUDA `expm1f` compiled with NVCC
13.4.92 still differed. NVCC 12.9.86 matched all activations. The scalar
critic head differed in 248 of 580 outputs with a 1 MiB SGEMM workspace.
Binding the reference's 8,519,680 bytes fixed those differences. The
cuBLASLt epilogue selection budget stayed at 1 MiB.

That initial forward-only check used the reference weights at each call.
The first update uses zero means and unit deviations throughout. The
linear throughput results above use a separate learner.

#### MJLab PPO update from one checkpoint

The next replay loads parameters from call zero only and initializes
both normalizers with zero means and unit variances. It
reuses one GPU graph for the full 5 × 4 update. The graph computes the
clipped Gaussian surrogate and value gradients, backpropagates through
the dense layers, clips each network's gradient norm separately and
applies Adam. The learning rate follows the minibatch mean KL divergence.

| Worlds | Minibatch rows | FP32 values matched | FP64 rate checks |
| ---: | ---: | ---: | ---: |
| 4 | 24 | 38,348,620 | 40 |
| 8 | 48 | 40,083,340 | 40 |
| 32 | 192 | 50,491,660 | 40 |

All checked values matched bitwise on the RTX 3090, including the last
minibatch's updated parameters. These counts exclude the forward checks
above. The binary64 learning rate is shared and checked against both
networks. The captures exercise the first update with zero initial
moments. The diagnostic synchronizes for evidence after every minibatch
and supplies no end-to-end timing.

The order of the entropy gradient's reciprocal multiplication and the
rounding of both Adam moment updates changed later minibatches. The
192-row batch also required splitting long column reductions across
four workers before merging the partials. Matching the reference's
reduction tree removed differences in 409 of 512 first-layer actor
bias gradients in the first minibatch.

#### Reconstructing the rollout and the minibatches

The [GPU replay](../../../../examples/benchmarks/agibot_speed/README.md#check-the-mjlab-actor-and-critic)
uses recorded observations, timeout-adjusted rewards, termination flags,
standard normal draws and one shuffle. The actor and critic share one
chronological input buffer, with an extra observation for the critic
bootstrap. RSL-RL's generator state is replayed only during reference
capture to recover the draws without consuming training randomness.

Rumoca computes the Gaussian actions, log probabilities, values, returns
and normalized advantages. The minibatch graph gathers from this storage
using its own step counter. All nine gathered inputs are checked after
every replay. The 4, 8 and 32 world runs matched all 1,056 transitions
bitwise and reproduced the table above without loading any captured
minibatches into the learner. Changing one action in a copy of the first
minibatch caused the verifier to reject precisely that word.

The last Adam step is followed by separate observation updates for the
actor and critic. These use the chronological buffer without the bootstrap
row. Advantage normalization uses sample variance, while observation
normalization uses population variance. The latter must still subtract
and add back the old variance on the first update to reproduce binary32
rounding. The check covers all 192 new statistics and both 64-bit counts.
The environment and random streams still come from the capture. None of
the 1,056 transitions carried a terminal flag, so the termination branch
and successive closed-loop updates remain unverified.

#### One native MJLab update from reset

The [four-world check](../../../../examples/benchmarks/agibot_speed/README.md#check-mjlab-motor-commands-and-native-physics)
uses the flat velocity preset with deterministic Warp 4.2.0, ten Newton
iterations and twenty line-search trials. The 4.1.0 archive supplies the
model constants and launch layout. The 4.2.0 reset, initial weights,
Gaussian draws and shuffle are external inputs. Recorded observations,
rewards, controls and subsequent states serve only as witnesses.

The controller-only replay caught a precision mismatch after four ticks.
The Modelica task uses binary64 signal ports and binary32 quaternion
functions. The live check then caught a difference in the first body
orientations. Warp 4.2.0 composes joint poses in four parallel rounds,
using ancestors one, two, four and eight links away. Serial composition
changes the low bits throughout the mass matrix. Also, 4.2.0 multiplies
velocity by its scale before a fused scalar joint position update.
The separate 4.1.0 branch and integration order remain available.

On the RTX 3090 the native solver matched all 384 world ticks, including
11,904 control words, the checked intermediate fields, integrated state
and iteration counts. The same uninterrupted rollout produced 96 policy
transitions and 20 PPO minibatches with all 38,348,700 checked learner
words equal. This establishes numerical parity for the first deterministic
update with no resets. It does not establish identical instructions,
default Warp arithmetic, timing or parity across multiple updates.

#### Four-world neural policy timing

The [timed first update](../../../../examples/benchmarks/agibot_speed/README.md#time-a-native-first-mjlab-update)
repeated the four-world check with one RTX 3090 executable, one discarded
warmup and seven measured samples per mode. Each sample collected 96
transitions, including 384 physics ticks, and ran 20 PPO minibatches.
The interval starts after reset and ends after both normalizers update
and CUDA synchronizes. Verification runs outside that interval.

| Native reductions | Median ms | Range in ms | Transitions/s |
| --- | ---: | ---: | ---: |
| Ordered | 101.040 | 99.045–101.696 | 950.12 |
| FP32 atomics | 88.492 | 87.466–91.101 | 1,084.84 |

Changing only Hessian and generalized force accumulation increased
throughput by 1.1418×. The largest absolute difference in an updated
parameter or Adam moment against the ordered capture was 0.00190616.
Every ordered sample reproduced the final state and learner checks.
The atomic run does not establish long-term policy quality.

A separate `mjlab-agibot --worlds 4 --updates 1 --repeats 7` run with
default Warp 4.2.0 measured 179.02 transitions/s (median 536.24 ms,
range 408.99–660.05 ms). The host was heavily loaded. MJLab includes
random generation, reporting reductions and an extra synchronization
before PPO. Rumoca uses device-resident draws and a fixed permutation.
These runs do not isolate physics performance or demonstrate a sustained
training speedup at large batch sizes.

#### Consecutive SONIC 089 neural PPO updates

The [continuous benchmark](../../../../examples/benchmarks/agibot_speed/README.md#measure-consecutive-mjlab-updates)
starts each sample from the same checkpoint and seed. Within a sample
it keeps live physics, the controller, both networks, Adam, the adaptive
rate and observation statistics across updates. It generates rollout
draws and shuffles on the GPU, accounts for unused learner draws in the
random stream, collects rewards and terminations, computes PPO losses
and synchronizes at both the rollout and optimizer boundaries.
Each update includes 24 decisions per world, four physics ticks per
decision and 20 minibatches. Setup, reset between samples, capture
and validation are outside the timer.

On the RTX 3090 the deterministic check matched the recorded physics
fields at all 1,152 world ticks over three updates at four worlds and
all 6,144 over two at 32 worlds. The checks covered the motor commands,
poses, packed mass, smooth forces and accelerations, constraint forces,
solver counters and integrated state. The draws, permutation, actions,
rewards, terminal flags, log probabilities, returns, advantages, loss
metrics, weights, Adam moments, learning rates and normalizers also
matched bitwise at each checked update. Native atomic runs check the
same random streams, numerical health and update completion. Their
floating-point results differ.

The first mismatch with the previous contact model came at tick 193
in the four-world rollout. Warp 4.2 clips an incident edge by moving
the outside endpoint. At tick 203 it also rejected a torso–head face
whose normal was insufficiently aligned with the collision direction.
The versioned Modelica equations fixed both cases and retained the
4.1 results across 91 directed contacts. With the local array budget
set to 128 bytes, the linked contact entry used 3,776 bytes of stack
per thread.

The following medians count aggregate policy transitions per wall
second, including PPO. The last column divides native atomic throughput
by default MJLab throughput. The two trainers ran separately on the same
card. MJLab used the SONIC 089 adapter with the flat velocity preset,
MuJoCo Warp 4.2.0 and RSL-RL 5.5.2.

| Worlds | Updates per sample | Samples | Ordered | Atomic | MJLab | Atomic / MJLab |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 4 | 2 | 7 | 924.99 | 1,058.53 | 182.86 | 5.79× |
| 4 | 3 | 7 | 572.61 | 616.29 | 135.99 | 4.53× |
| 32 | 2 | 5 | 5,100.71 | 5,714.71 | 1,316.18 | 4.34× |

At four worlds the median atomic time per update rose from 90.692 ms
for two updates to 155.771 ms for three. The two ordered captures
agree byte for byte through the second update. At 32 worlds the
two-update run took 134.390 ms per update. The 32-world reference
hit the ten-iteration solver limit in its third update. The parity
gate rejected that longer sequence. No timed runs had falls. The host
was heavily loaded. Default MJLab rates spanned 146–241, 107–167 and
822–1,579 transitions/s in table order. These short measurements
include framework overhead. Peak throughput, instruction parity,
reset behavior after a fall and time to learn a gait remain open.

#### Replaying the two learners on MuJoCo Warp 4.1

The [PPO walkthrough](../../../../examples/benchmarks/robot-rl.md) pins
the same physics release for both robots. It preserves each trainer's
network shapes and observation timing. At 32 and 256 worlds the SONIC
089 ordered check reproduced two consecutive MJLab updates on SM86,
including the sampled actions, physics, rewards, returns, optimizer and
normalization state. At 8,192 worlds the native learner reproduced both
updates using recorded default-mode observations and rewards. Live
trajectory parity at that width remains open because the deterministic
Warp scratch allocation exceeded its signed 32-bit array limit.

The [paired deployment check](../../../../examples/benchmarks/robot-rl.md#check-the-generated-cuda-deployment)
compares actual graph execution with Nsight Systems and uses
`cargo xtask verify cuda-compare-entry` to require exact parameter layouts
and linked instruction bytes. In the 256-world two-pass run, all 13
selected stages matched launch counts and dimensions across 192 ticks.
Both sparse Jacobian products and solver initialization matched their
Warp instruction sections. The contact layout, register usage and
total number of kernel launches still differ. Check graph dependencies
separately before claiming equivalent deployment.

Pollen's released MicroDuck velocity2 task has 14 actions, distinct
actor and critic observations, and resumes saved Adam moments. The
four-world check reproduces the network forward passes from the
checkpoint and minibatch captures. The next checks must advance the
statistics after each environment step, reproduce the resumed optimizer
and run the same rough terrain and backlash model before timing the
two trainers against one another. Keep the linear walking measurements
below separate from this case.

#### Training throughput at 8,192 worlds

For the current Warp 4.1 comparison, see the [full-width PPO measurements](../../../../examples/benchmarks/robot-rl.md#rtx-3090-result-at-8192-worlds).
The earlier trials below use a different reference configuration.

The [live batch benchmark](../../../../examples/benchmarks/agibot_speed/README.md#measure-a-larger-training-batch)
uses a common initial state and checkpoint from the 32-world check.
Both trainers ran separately on the same RTX 3090, with 24 decisions
per world, four physics ticks per decision and 20 PPO minibatches per
update. Each measurement is the median of five warmed samples of two
consecutive updates, in aggregate policy transitions per second.

| Trial | Rumoca ordered | Rumoca atomic | Default MJLab | Atomic / MJLab |
| --- | ---: | ---: | ---: | ---: |
| First | 64,509 | 88,945 | 71,302 | 1.25× |
| Repeat | 65,674 | 88,144 | 73,780 | 1.19× |

The MJLab adapter in these trials recomputed observations after
checking for resets even when no world fell. Skipping this extra
evaluation gave 67,283 transitions/s in a fresh reference run
(61,466–74,889 across five samples). Dividing the previous native
atomic median by that result gives 1.31×. This reuses the repeat's
native measurement. Host contention and the variation between
reference samples make the difference between trials inconclusive.

Each sample updated both networks. No worlds fell. Both trainers hit
the ten-iteration solver limit in some worlds. In the repeat, 297
ordered worlds and 300–316 atomic worlds reached it per timed sample.
The ordered replay at 32 worlds still matched two full updates. At
8,192 worlds the random draws, permutation and reduction order differ
from the smaller exact check. The mean rewards were about 0.662 for
both trainers. Agreement on a mean reward cannot verify trajectories.

The comparison includes framework work. MJLab's RSL-RL learner
initializes some optimizer buffers during the first update. Rumoca
preallocates its buffers. Both trainers start each sample from reset.
The reference is the SONIC 089 adapter with MJLab's G1 flat preset.
Neither run measures a tuned maximum or time to learn a gait.

MicroDuck uses the separate Warp 4.1 walking benchmark with a linear
actor and critic, six decisions, four physics ticks per decision and
five full-batch PPO epochs. With the same regenerated walking cubin
and five warmed trials at each size, default Warp beat Rumoca at the
larger batch. The deterministic reference verified the state and PPO
checks at both sizes.

| MicroDuck worlds | Rumoca | Warp ALL | Warp default | Rumoca / default |
| ---: | ---: | ---: | ---: | ---: |
| 32 | 9,731 | 2,163 | 8,551 | 1.14× |
| 8,192 | 163,486 | 13,476 | 185,553 | 0.88× |

#### Comparing across robots

For each solver change, alternate between both robots. Keep the same
precision, task, collision settings, policy, update schedule, device
and world count within each paired trial. Keep the default and
deterministic reference results separate. Report small and large batches
separately so that launch overhead cannot conceal a scaling regression.

For a multi-robot summary, first take the median of repeated paired
throughput ratios for each workload. Use a geometric mean of the
preselected workload ratios per robot and then a geometric mean over
robots, giving each robot equal weight. Publish the slowest ratio and
any missing or failed runs with the summary. Keep robots out of
calibration when measuring how well an optimization transfers.
The two tables above use different learners and reference versions.
They are separate regression checks. A common training score needs
comparable policies, matched action dimensions on both engines for
each robot and additional robots outside the tuning set.

#### Earlier SONIC and browser baselines

Two earlier records cover different AgiBot tasks on the RTX 3090 at
320 environments. The SONIC 089 control measured 203.3 transitions/s with
stock Warp and 206.3 transitions/s with the staged substitutions inside its
Warp graph. It used 8 decisions per environment per PPO update. One native
P1.0 browser round collected 15,360 transitions, at 126.3 transitions/s for
collection and PPO and 48.5 transitions/s including the initial and updated
policy validations. The browser used 48 decisions per environment per
update. These rates establish separate baselines for the work below.
In a Sim diagnostic with the same seed and 320 environments, packing four
worlds into each block preserved published frame values on a nine-world
replay and produced the same first-update rewards and gradient norm at 320
worlds. Its rollout-plus-PPO rate fell to 77.6 transitions/s. Keep one world
per block for this scalar deployment while qualifying the staged solver.
At 32 environments, the browser spent 55.6 of its 56.0 exploration seconds
waiting for physics calls, including transport. An earlier staged CUDA
trace attributed 93% of the staged kernel time to the coupled contact and
acceleration solve. Compare the resident solver stages before changing PPO.

The retired P1.0 preview is an archived diagnostic. Its four-world Nsight
profile attributed 2.60 s of 2.79 s of active GPU kernel time to the coupled
contact and acceleration kernel over eight warmed 20 ms policy decisions.
The device copies accounted for 0.28 ms. Userspace `perf` sampled mainly the
CUDA driver and its clock reads while the runner waited for results. These
measurements apply to the P1.0 runner.

For a transport control, run the same SONIC 089 Warp 4.2 graph directly and
through the shared Sim training worker. Both runs use four worlds, two warmup
decisions, eight timed decisions, identical commands and actions, and
deterministic contact and constraint ordering. The direct run reproduced all
11 published batches from Sim. Direct device-resident collection reached
283.6 transitions/s. Publishing the same tensors to the host and encoding the
frames reached 210.3 transitions/s. The shared Sim worker measured 123.7
transitions/s in one probe, including its per-step transport. This control
isolates host publication and trainer transport from changes to the physics
graph. The stock MJLab 603 transitions/s result uses its default determinism
settings and a different policy, so it is a separate workload.

The SONIC 089 checked-order preview uses the shared Sim worker with the
preserved Warp 4.1 graph and generated Rumoca stages. A direct paired check
reproduced all 11 warmup and timed output batches, including reset. Five
alternating samples measured 162.6 transitions/s for the generated stages
and 163.1 transitions/s for stock Warp. Both paths included host frame
publication, with four worlds and 20 ms policy decisions.

The Sim comparison primes one full short rollout, resets, and then measures
eight decisions after two more warmup steps. In one paired run the generated
graph reached 102.7 transitions/s through Sim, versus 100.4 for stock Warp
4.1. The generated backend spent 218 ms in the child process out of 312 ms
of Sim rollout wall time. In a separate Nsight capture of the generated
graph, reduce-by-key and radix-sort onesweep accounted for 89 of 147 ms of
active GPU kernel time. The first request to exercise the full contact path
also had a 930 ms gap between CUDA API calls. Keep the priming run outside
the timed window and measure startup separately.

- Connect the native Rust graph to observations, action application, reward,
  termination, reset, and policy updates. Use the same realized task
  parameters, checkpoint and optimizer state, random draws, transition count,
  and observation and action cadence in both runs.
- Establish matched CPU and GPU baselines for each robot. Use the pinned CPU
  MuJoCo path on an equivalent task and label its engine explicitly. Pin CPU
  core count, threading and affinity. For GPU use the same RTX 3090, world
  count, and substeps for candidate and reference. Record setup and compile
  time separately.
- Compare rollout tensors, losses, and actor and critic weights. Run warmed,
  independent throughput trials in alternating order. Report end-to-end policy
  transitions per second and physics world-steps per second, with run-to-run
  variation and stage timing. Use enough paired trials to resolve an ambiguous
  result before claiming throughput parity.
- For the AgiBot MJLab comparison, run the SONIC 089 task in
  [MJLab at `ee7df03`](https://github.com/mujocolab/mjlab/blob/ee7df0329cac999e9dec69415ee2346151fc9be9/uv.lock)
  with MuJoCo Warp 4.2.0 and RSL-RL 5.5.2. The custom Warp 4.1.0 plus RSL-RL
  5.0.1 replay is a physics and training control for that fixture. The
  archived P1.0 Sim preview used 40 ms decisions and a WASM learner. It
  reset at rollout boundaries. The SONIC 089 reference also
  resets terminal environments during collection. Use the same robot, solver
  and precision settings, 5 ms substeps, 20 ms action interval, batch, policy,
  PPO configuration, and seeded commands and resets for the matched trial.
- Use the shipped G1 flat-velocity optimizer and network settings with the
  SONIC 089 A3 robot and its velocity-tracking signals. The baseline uses
  24 decisions per environment per update, five PPO epochs, four minibatches,
  and 512/256/128 actor and critic layers. Qualify the full native contact and
  acceleration path at four worlds first, then exceed the matched reference's
  four-world rollout rate before scaling. The initial RTX 3090 target is
  603 policy transitions/s, or about 6.6 ms for one four-world policy step.
  The two eight-decision probes performed zero PPO updates. Once the
  four-world comparison passes, sweep equal batch sizes and compare each
  engine's best stable rate under the same hardware and memory limits. Keep
  the existing 4.1 Euler deployment available as the machine-code parity
  control. The MJLab configuration uses `implicitfast` and has its own parity
  target.
- Treat 2× warmed training throughput and a model-to-CUDA build in ten
  seconds as separate milestones. Record relative time to the same walking
  evaluation threshold across seeds before making a training-time claim.
  AgiBot's released SONIC recipe uses Isaac Lab with PhysX. This comparison
  measures the shared velocity-tracking workload with MuJoCo Warp as the
  reference engine. [SONIC 089 launcher](https://github.com/AgibotTech/sonic_for_a3/blob/main/train_a3_089.sh)
- Count one transition per completed policy action per environment in the
  exploration rollout. Divide by synchronized wall time for rollout collection
  and PPO updates after warmup. Capture transfers and host overhead in that
  interval. Time interactive rendering and evaluation separately and report a
  second inclusive rate for the browser experience. A Sim UI tick can advance
  several physics substeps and can belong to validation, so its aggregate rate
  does not measure PPO throughput.

**Exit test** — A fresh checkout trains both robots through the native path.
The matched CPU and GPU reports show at least reference throughput for both
robots and pass the numerical and deployment checks. Publish the reproducible
commands, artifact hashes, raw results, and provenance with the parity change.

### PR 6 — Make the native path faster

The preserved MicroDuck prototype measured 18.82 µs versus 195.67 µs per
1,024-world Float32 free-motion batch step. Nine interleaved trials compared
the same 24 staged actions on the RTX 3090. The prototype keeps the
sequence resident and combines finiteness checks with the lanes producing
the values. Its generated-program changes identify scheduling choices to
carry into Solve IR with proofs for the sequence bounds and reduction
coverage. [Preserved MicroDuck benchmark](https://github.com/CogniPilot/rumoca/tree/1fa1cd5f9/benchmarks/microduck-warp-4.1)

The archived Warp driver leaves its reduction mode at NONE, disables
collision detection, and reports zero active constraints. The prototype
keeps one 32-thread block per world and uses two 16-lane groups for the
ordinary and damped solves. The isolated change that moved finite checks
to producers cut batch time from 20.25 to 18.82 µs. All six archived
action sequences had identical prototype traces at launch lengths
1, 2, 4, 8 and 24. This tests fusion on those inputs. For a live policy,
stop fusion at each action dependency. For contacts, preserve every
collision test and solver dependency unless the compiler proves an
operation unnecessary. Compare register pressure, spills, memory
traffic and end-to-end throughput before selecting a longer sequence.

- Keep both models on the pinned parity target for the regression suite.
  Use a separate target for improvements. Rank legal scheduling changes with
  the Rust cost model and measured hardware resources. Prioritize the measured
  critical path, then test fusions, layout changes, scratch reuse, and launch
  variants under the same numerical contract.
- Validate shortlisted candidates through the same training path and report
  stage counters and full training throughput. Require a reproducible
  improvement for AgiBot on the same hardware and workload and preserve the
  MicroDuck gates.

**Exit test** — The optimized target exceeds stock MuJoCo Warp's end-to-end
AgiBot training throughput in repeated paired runs, with the original parity
target and both robot qualification checks available.

#### AgiBot optimization backlog after parity

Record measured inefficiencies here during parity work. Start these experiments
on the optimized target after PR 4 and PR 5 pass. Use matching workloads and
compare the affected kernel and end-to-end training throughput.

| Opportunity | Evidence from the parity work | Experiment after parity |
| --- | --- | --- |
| Reduce inactive Hessian scatter records | The original sort processes 3,096,576 slots. The compact schedule uses 98,304 initial and 196,608 incremental slots in the hosted test. | Test a device-side sort and reduction scoped to live records, preserving destination and thread order without a counter readback during timing. |
| Reduce inactive contact velocity records | The 24-snapshot collision replay emitted 17,568 contributions and sorted 86,016 slots. | Size the scatter from live contact allocation on the device and measure the captured sort, reduction, and row update together. |
| Parallelize the ordered contact pack | A 24-snapshot replay with additional rejected contacts spent 30.944 µs packing rows in one thread per world. The preceding support calculation took 6.816 µs in the same graph. | Use segmented exclusive scans over the row and nonzero counts. Compare the exact row and group addresses before measuring the end-to-end cost. |
| Specialize the grid mapping for one block per world | The 320-block, 32-lane launch visits each index in one grid-stride iteration. At the last barrier before factorization, both builds carry 32 registers whose first use is in a later iteration. | Generate a one-block-per-world schedule when the launch contract proves full coverage, then measure register pressure, spills, and throughput. |
| Reduce register spills through tile scheduling | The pinned Warp inertia executable contains 382 local-load and 202 local-store instructions. An earlier Rumoca register-tile experiment emitted zero static local-memory instructions and matched the archived acceleration bits. Its two-launch graph took 230–248 µs versus 499–501 µs for Warp in three paired trials. | Measure actual local-memory traffic and occupancy for the lower-spill schedule, then qualify factorization, failed pivots, and full training. |
| Elide inactive tail-fragment work | A dependency check found 207 padded fragment entries that cannot reach a published upper-triangle entry or an in-bounds update. Rumoca's parity build currently emits 16 additional floating-point selects around the first tail scale and update. | Specialize the final partial fragment while keeping every participating lane and shuffle source valid. Check factor and special-value bits before timing. |
| Reduce the lower-triangle clear | The dense clear visits all 3,721 tile positions to write 1,830 lower-triangle entries. The loop's remainder path can visit only zero or one entry per lane at the pinned shape, and Rumoca carries three of its store addresses across factorization. | Derive lower-triangle stores directly from the tile layout. Check which consumers require explicit zeros and test whether the clear can be limited to those paths. |
| Reduce RHS transfers and synchronization | Each solve loads the RHS into a shared tile, copies it to a scratch result tile, and stores the final RHS. The parity audit found static transfer paths outside the pinned lane range. In nine paired trials a two-fragment transfer schedule ran 6.144 µs faster per two-launch graph than Warp. | Specialize the two active fragments. Check shared scratch ownership and synchronization before testing reuse of the RHS buffer or merging transfers. |

The profiling scope, numerical checks, and reference comparisons for these
observations are recorded in the [AgiBot inertia benchmark](../../../../examples/benchmarks/agibot_speed/README.md).

## One-day execution plan

Target the pinned workloads on one RTX 3090. Run GPU comparisons sequentially
and keep the two existing robot rollouts as the regression checks.

| Elapsed time | Checkpoint |
| --- | --- |
| 0–3 hours | Inventory stock modules in both captures. Port the shared buffer fills and strided Integer scans. Re-run both captured robot comparisons with the standalone modules. |
| 3–8 hours | Build the Rust-owned graph from prepared artifacts, including buffer allocation and reset. Bring up one AgiBot free-motion rollout in a clean process. |
| 8–14 hours | Close the remaining collision, sparse row, conditional control, and solver stages. Run the pinned AgiBot collision and MicroDuck walking fixtures on the native graph. |
| 14–20 hours | Run matched training, close machine-code discrepancies, and repeat the CPU and GPU parity measurements. |
| 20–24 hours | Audit both parity gates and reproduce qualifying runs from a fresh build. If they pass, profile AgiBot and test the first measured optimization through the same training benchmark. |

These are execution checkpoints. Machine-code discrepancies and the amount of
reference-owned graph state are the largest uncertainties. At the 24-hour
checkpoint, report the exact remaining entries and first divergent stage if
any gate is open. Keep deployment and throughput measurements separate until
both qualify.

The compiler architecture, target scheduling rules, and cost-model work are
covered in the [heterogeneous execution roadmap](heterogeneous-execution-roadmap.md).
