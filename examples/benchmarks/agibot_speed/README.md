# AgiBot step speed

For a complete rollout and PPO update, start with the
[AgiBot walkthrough](../robot-rl.md#train-an-agibot-velocity-controller).

The gate measures 24 consecutive 5 ms steps of the pinned A3 Ultra fixtures.
It compares CPU time on one logical CPU and CUDA event time for one world.
The gate measures the production launch by default. Use
`--cooperative-gpu` to measure the cooperative entry when the target issues
one. Add `--warp-map-scratch-bytes 40960` to give it a shared-memory budget
for independent Maps. Each launch choice has its own baseline.
Add `--branch-kinematics` to evaluate the 13 root-to-leaf branches of
the Rumoca rig using quaternions. The benchmark sets a private storage budget
for cooperative workers and records the mode in its baseline protocol.
Use `--staged-gpu` to replay the checked exact refresh runs as separate CUDA
graph nodes. Both the staged and ordinary entries reuse the same assignment
bodies. The sequence uses the resident lane buffers and commits the next
state only after the final refresh stage. This mode measures the cost of the
launch boundaries with the existing assignment order and worker mapping.
The replay checks every timed sample against the ordinary CUDA entry from the
same module, comparing all coordinates bitwise after the elapsed-time sample.
Each initial-state upload is ordered on the replay stream before the start
event. To measure the ordinary entry from the same compiled module, run the
generated `replay-gpu host.so device.cubin --serial` instead of `--staged`.
Both comparisons use free motion and ground contact with self-collision
enabled in the collision scene. The five timing pairs alternate run order and
discard the first two runs of each engine. Every GPU replay checks the
generated CPU result after 24 steps before accepting timing. The MuJoCo
reference uses the 089 deployment MJCF with 47 bodies, 61 velocities, and
six explicit loop constraints. The Modelica plant uses the P1.0 MJCF with
64 moving bodies and 57 independent velocities, with 089 collision geometry.
Use this comparison to track throughput for the two fixtures. An exact
physics comparison requires a shared articulation and constraint model.

## Direct CUDA force, inertia, and Euler replay

On the RTX 3090, the 320-world Rust graph matched 45,854,400 values over
24 steps. Modelica supplies kinematics, mass assembly, rigid-body forces,
motor forces, damping, both inertia solves, and Euler updates. Position,
velocity, and time stay resident after the initial upload. The solver
fixture supplies final constraint acceleration and the Newton solver's
carried mass-acceleration vector. The damped solve consumes that vector
and produces the acceleration that drives integration.

Capture the reference separately with MuJoCo Warp 4.1.0 and Warp 1.20.1.
Run the candidate with CUDA 13.4.92, CCCL 3.4.3, and the built Rumoca compiler.
The flake's CUDA shell loads the host NVIDIA driver on NixOS. The pinned
toolkit paths below select the exact CUDA and CCCL versions for this comparison.

```sh
python examples/benchmarks/agibot_speed/free_prefix_reference.py \
  "$MJCF" "$REFERENCE_DIR" --worlds 320 --forces --euler --inertia
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-free-prefix \
  "$RUMOCA" "$MSL_ROOT" "$BUILD" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDART_DIR" \
  --check --reference "$REFERENCE_DIR"
```

Adding `--geometry --broadphase` to the reference capture enables ground
contact and captures the NXN broadphase candidate queue. Add
`--self-contact` to capture the upper-body self-contact pose. The Rust graph
reads the generated geometry poses directly. It matches candidate counts and
records, including both pair ID fields and the lane, before the downstream
deterministic contact sort. The four-world self-contact capture matched 2,292
records. The 320-world ground-contact capture matched 276,423 records. The
512-world ground-contact capture matched 442,242 records over 24 steps. Its
grid cap of 5,904 blocks forces the grid-stride loop to advance beyond the
first launch-width of candidates. The reference still supplies the constraint
solver buffers for integration.

The CUDA entry uses the pinned Warp parameter layout with 22 descriptors,
a 128-thread block, and an empty thread stack. It computes effective margins
with Modelica, uses the descriptor's box strides, and emits alignment-checked
128-bit quaternion loads. The native entry uses 55 registers and 14,464 bytes
of SM86 instructions. Warp uses 56 registers and 14,208 bytes. The first
difference is at `0x92`, where the generated entry hoists a quaternion stride
load. The schedule computes the pair remainder before the world quotient as
Warp does. Explicit fused operations preserve the quaternion filter's rounding
order and round the second product first when transforming an off-center box.
Automatic contraction of the quaternion and rounding the first box-center
product both changed cutoff decisions. Compiling the captured Warp source with
NVRTC 13.4.92 and `--fmad=true` reproduces the reference text bytes. A diagnostic
build with the native traversal and stock filter matched the entry through the
first call to the CUDA 64-bit division helper, whose target moved in that
build. This isolates the early scheduling difference to the inlined filter.
Replacing only the effective-margin calculation or only the sphere filter in
the captured CUDA source with its generated Modelica counterpart reproduced
the complete stock executable section. Replacing the plane, rotation, or
oriented-box calculation still changed the section. Those substitutions were
diagnostic builds with the captured traversal.
Instruction parity and the downstream contact and solver stages remain open.

Pass the captured Warp broadphase cubin to replay both kernels against the
same resident poses. Each timing covers sixteen queue resets and launches in
one CUDA graph. The replay alternates timing order across snapshots and
validates both candidate queues. It also checks 170 plane and box cutoff
decisions with aligned and unaligned quaternion data, including independently
oriented boxes with nonzero local centers. On the RTX 3090 the 320-world
qualification measured 19.71 µs for Warp and 19.55 µs for Rumoca per reset and
launch. At 512 worlds it measured 29.92 µs for Warp and 30.08 µs for Rumoca.
The paired replay checks the cubins' launch parameter-bank offset, size, and
per-argument descriptors before submitting either kernel. The
`--require-broadphase-machine-code` option also checks the complete executable
section.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-free-prefix-replay \
  "$BUILD" "$REFERENCE_DIR" --warp-broadphase "$WARP_BROADPHASE_CUBIN"
```

The direct replay uses 33 kernel nodes and one device copy. Each of the two
inertia solve launches uses one 32-thread block per world and 30,304 bytes
of dynamic shared memory. Both launches matched the pinned stock shapes and
all 936,960 acceleration values. The inertia kernel's entry instructions
differ from the stock entry.

Build the standalone comparison with the CUDA 13.4.92 library directory
containing `libnvrtc.so.13`, `libnvrtc-builtins.so.13.4`, and
`libnvJitLink.so.13`. Use a fresh output directory.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-inertia \
  "$RUMOCA" "$MSL_ROOT" "$INERTIA_BUILD" \
  --toolkit-lib "$CUDA_TOOLKIT_LIB" --reference "$REFERENCE_DIR"
```

This command renders the launch, factorization, and substitution CUDA
sources from the worktree, links `inertia_abi.cubin` for `sm_86`, and
optionally replays the archived inertia inputs with the pinned launch ABI.
Pass `--warp-cubin "$WARP_CUBIN"` with the reference archive to time the
captured Warp entry alongside the generated entry. The Rust replay uses
CUDA events on one stream, warms both graphs before collecting samples,
alternates their order at each snapshot, and validates both sets of outputs.
The reported unit is microseconds for the two inertia launches together.
The build uses Rumoca, Rust, and the CUDA toolkit. Add
`--require-machine-code` with a reference cubin to compare the linked
executable sections, including the entry and helpers in each
single-kernel cubin. The command fails when those bytes differ.
On the pinned toolkit, the worktree build reproduced the prior standalone
Rumoca entry and reachable helpers byte for byte. The inertia launches
matched all 936,960 archived outputs. Paired graph medians on the RTX
3090 were 488.4–489.5 µs
against 496.6–498.2 µs for Warp. The generated entry still differs
from stock at the stack allocation.
The paired worktree command measured 489.5 µs for Rumoca and 498.7 µs
for Warp in a separate run, with 936,960 bitwise checks per engine.
A fresh worktree build reproduced the entry and reachable helpers
byte for byte. Its 24-snapshot replay measured median graph times of
496.5 µs for Rumoca and 506.4 µs for Warp with the same bitwise checks.

Combining the generated factorization and substitution in one CUDA
translation unit reproduced the same executable bytes when the launch
stayed separate. Reversing the order of the solver link objects also
reproduced those bytes. Compiling all three together changed the
entry size from 210,048 to 213,376 bytes, retained the 952-byte stack
frame, and matched every archived acceleration word. The benchmark
keeps the launch and solver objects separate to preserve the measured
entry and reachable helpers.

NVCC and NVRTC 13.4.92 produce the same 210,048 executable bytes when
building the three generated sources separately and linking them with
the pinned CUDA linker. The launcher uses a function-local dimension
array so NVCC can compile the device coordinate lookup with standard
CUDA annotations. Each frontend passed all 936,960 acceleration checks.
The offline NVCC device-link build reproduced the same executable
bytes and passed the same replay.
The NVCC launcher also reproduced the 207,360 reference bytes when
linked to both reference solver bodies for the isolation control.

The Rust example can time the two solves in isolation. It uploads the
captured packed matrices and right-hand sides, runs both solves in one CUDA
graph, and checks all 936,960 output words against the archive. Use the
directory containing the generated inertia cubin.

```sh
cargo build --profile msl-fast -p rumoca-exec-cuda --example sonic_free_prefix
nsys profile --trace=cuda --sample=none --cpuctxsw=none \
  --cuda-graph-trace=node --export=sqlite -o "$TRACE_DIR/inertia" \
  target/msl-fast/examples/sonic_free_prefix --inertia-only "$BUILD" "$REFERENCE_DIR"
```

On the RTX 3090, paired two-kernel graph captures using the same archived
systems produced per-launch medians of 337.7 µs for the direct tile and
246.6–247.5 µs for the stock tile. Each run measures 44 launches after
excluding setup and the first two snapshots. Nsight Compute recorded
19.86 million warp instructions in one direct launch and 5.37 million in stock, including
3.03 million shared-load instructions for the direct tile and 122,880 for
stock. The direct schedule repeatedly loads and stores trailing matrix
entries in shared memory. The stock factorization uses a 4-by-8 lane
mapping, register-held fragments, and warp shuffles.

An experimental replay using that lane mapping and register-held
triangular substitution also matched all 936,960 acceleration words, with
a 92.9 µs median per launch. Its entry bytes and timing differ from stock.

The pinned stock kernel uses CUDA 13.4.92 NVRTC with floating-point
contraction enabled and device LTO. Warp's generated CUDA declares the
61-DOF `potrf` and `potrs` device routines. NVIDIA cuSolverDx supplies
their implementations through the MathDx link inputs.
An isolated reference rebuild with
`WARP_DUMP_LTOIR=1` captured the NVRTC object and the three MathDx inputs.
Relinking those inputs for `sm_86` reproduced the original cubin's SHA-256
`08eac3272eb8aadb4614c3eb37a0b5442f7df262d919051cc3f9ddaf0632fc5a`.
Assembling the linked PTX separately reproduced the stock entry and
resolved call bodies. The stock entry contains 207,360 bytes and has
SHA-256 `c3fcf83a2fb6d1528121a3f86ec49b85a121718ea244e293c2cac335743c5422`.
These reference artifacts establish the machine-code comparison target.

A same-process Rust comparison bound the same 24-byte launch descriptor
and nine 56-byte array descriptors to both graphs. The Modelica experiment
used separate multiply and subtract expressions with contraction enabled
and matched all 936,960 acceleration words. Median **two-launch graph**
times were 499.7 µs for stock and 242.2 µs for that experiment. A closer
shared-memory layout with 128 static bytes and 30,304 dynamic bytes
measured 329.7 µs per graph and matched the same outputs. The entry bytes
still differ. Stock uses a 1,056-byte stack frame. The closer layout uses
512 bytes, with the first decoded instruction difference at the stack
setup. The direct deployment uses the checked original schedule while
machine-code and timing parity remain open.

Linker substitution controls retained the stock wrapper and replaced one
solver operation at a time with Modelica-generated arithmetic. Both passed
the 936,960-word comparison. Replacing triangular substitution changed
median two-launch graph times by 0.05–3.58 µs across four paired runs.
Replacing factorization added 81.92–89.01 µs. This localizes the remaining
timing difference within the stock wrapper primarily to factorization.
These controls include stock code and serve the reference audit.

An audit invalidated the historical factor-word counts in this section.
The earlier diagnostic kernels left the factor buffers untouched. Distinct
prefill patterns reproduced the failure at the first factor word. The
acceleration comparisons and direct graph replays are separate checks.
The corrected diagnostic explicitly writes each full 61-by-61 factor after
clearing the lower triangle and before substitution. The timing build
disables publication.

Rendering each live fragment value as a named CUDA scalar eliminated
2,820 local-memory operations in the generated factorization PTX. Retiring
completed fragments after each pivot also reproduced the stock counts
for all 60 update pivots, with 951 shuffles, 1,701 multiply-subtract
updates, and 284 shared stores. The reference-wrapper comparison still
matches every acceleration word. In five paired
runs its median two-launch graph time was 489.5 µs, compared with 501.8 µs
for stock. Its entry still differs from stock by instruction encoding and
register assignment.

With the pinned compiler and flush-to-zero disabled, the CUDA intrinsic
`rsqrtf` emits the same reciprocal-root sequence. The scalar-fragment
experiment using the CUDA intrinsic and `__trap()` reproduced its
previous 208,896-byte entry exactly.

Regenerating the direct resident kernel with those CUDA intrinsics
also preserved its 15,744-byte entry. The isolated and 34-stage replays
still match 936,960 and 45,854,400 words respectively. The standalone
scalar-fragment experiment, linked from Rumoca-generated CUDA alone,
matched all 936,960 acceleration words and measured 260.1 µs per
two-launch graph versus 499.7 µs for stock over five paired runs.
The native entry was 174,720 bytes and its machine-code comparison
against stock failed. This result is scoped to the inertia replay.

With the scalar fragments in place, wrapper substitution isolated the
remaining timing difference. The stock wrapper took 482–484 µs per
two-launch graph with the Modelica solver bodies and 487–489 µs with
the stock bodies. The native wrapper took 267–273 µs with the Modelica
bodies and 275–280 µs with the stock bodies. Every combination matched
all 936,960 acceleration words.

Replacing only the stock wrapper's indexed gather with a direct CUDA
load and shared-memory write reduced the paired median from 498–500 µs
to 200–218 µs per two-launch graph. Both variants linked the same stock
factorization and triangular substitution and matched all output words.
The stock entry had 382 static local loads and 202 static local stores
in its CUDA machine code. The direct gather control had zero of each.
Separate clock probes with stock solver bodies measured the lookup
copy at 56,614 median SM cycles in the stock wrapper and 11,201 in the
native wrapper. The subsequent indexed gather measured 125,598 and
50,887 cycles. Those measurements include instrumentation and cover
15,360 per-world samples for each wrapper.

A second CUDA gather control preserved the stock zero-initialized
register fragment, strided per-lane traversal, coordinate mapping, and
shared-tile assignment. With that control the graph took 497–499 µs
against 499–500 µs for stock over three paired runs. Its 207,360-byte
entry differed from stock in 234 instructions. The differences were
the two bounds-check predicate instructions for each of the 117
lane-local slots. Preserving the rank-one coordinate across the
indexed bounds and byte-stride calculation reproduced the stock
207,360-byte entry and both reachable CUDA helper bodies. The
replacement gather used plain CUDA. The surrounding wrapper and solver
bodies came from the reference build. Across three paired runs it
matched all acceleration words and the two-launch graph medians were
within 1.6 µs of stock, at 497–500 µs on both sides.

The cumulative control also replaced the lookup and right-hand-side
copies and the final result store with CUDA loops that preserve the
reference strides, bounds, and unrolling. It still reproduced the full
207,360-byte entry and the 1,088- and 1,120-byte CUDA helpers. It matched
all 936,960 acceleration words and the paired graph medians differed by
at most 2.1 µs across three runs.

The standalone Jinja-generated CUDA variant with the same fragment
shape and the Modelica packed-entry operation also matched all 936,960
acceleration words. It took 230–248 µs per two-launch graph against
499–501 µs for stock across three paired runs. The comparison found a
251,648-byte entry with zero static local-memory instructions, so this
variant has a different instruction schedule. Adding the rank-one
coordinate calculation to that variant measured 242.7 µs per graph in
three paired runs with the same output bits. It produced a 249,088-byte
entry. The standalone deployment gate remains open.

The next launcher variant builds from CUDA rendered by the Jinja
target with no Warp headers. The same launcher linked against the
pinned reference solver outputs passed all 936,960 comparisons.
The resulting entry has 209,152 bytes and reproduces the reference
counts of 382 static local loads and 202 static local stores.
With only the Modelica-generated solver objects linked, the candidate
also matched all output words. Its RTX 3090 two-launch graph medians
were 495.1–497.2 µs versus 498.7–502.2 µs for stock over three
paired runs. The 215,424-byte entry differs at the stack allocation,
where the candidate allocates 920 bytes and the reference allocates
1,056 bytes. These measurements cover the two inertia solves and
leave the exact instruction and timing gate open.

The attributed CUDA launcher with its own descriptors, rank-aware
projections, and shared-tile lifetimes also builds without Warp headers.
Linked to the pinned reference solver, it reproduced the full
207,360-byte entry and both reachable CUDA helpers. It matched all
936,960 acceleration words, and three paired graph medians differed
from stock by less than 0.6 µs. Preserving the row projection structure
kept the signed byte-stride conversions at the same points in the
compiler output.

Linking the same launcher only to the Modelica-generated solver
objects matched all acceleration words. Across three paired runs,
the two-launch graph medians were 464.9–494.6 µs versus 474.5–505.9 µs
for stock. The 212,992-byte entry and the 912-byte stack frame still
differ from stock. The byte-matched launcher is a reference control
for isolating the remaining solver-code differences.

With that launcher and one Modelica solver body linked at a time,
both controls matched every acceleration word. Replacing factorization
changed the graph median by 11–12 µs across three pairs. Replacing
substitution changed it by at most 1.7 µs, and its entry remained
207,360 bytes with different instruction encodings. A substitution
schedule that publishes each row before broadcasting it and keeps
the terminal fragment's scaled values in registers reproduced the
reference counts of 185 shared loads, 122 shared stores, 122 shuffles,
four reciprocals, 301 multiplies, and 179 subtracts in compiler-emitted
PTX for the solve. Its local spill instructions and bounds predicates
still differ. Expressing the tail bounds in fragment-local coordinates
preserved every output word and brought the entry size within 128 bytes
of stock. It uses a 1,048-byte stack frame and emits 380 local loads and
201 local stores, compared with 1,056 bytes, 382 loads, and 202 stores
in stock.

Representing the first pivot panel's shuffle inputs as bit patterns
reproduced the reference's eight unsigned payload loads and 64 float
loads before the first reciprocal root. The combined standalone build
with this factor schedule and the split triangular solve matched all
936,960 acceleration words. Its paired two-launch graph medians were
491.4–492.0 µs versus 503.7–505.3 µs for stock. Its 211,328-byte entry
still differs from stock.

Moving the inverse-root guard into a checked Modelica conditional
reduced the factor-only control from 208,896 to 208,000 entry bytes
while preserving all 936,960 acceleration words. With reference
substitution held fixed, the generated entry had 12,864 instructions
versus 12,822 in stock. With Modelica substitution linked, the updated
standalone build also matched all archived acceleration words. Its three
paired two-launch graph
medians were 484.4–486.4 µs versus 500.2–501.2 µs for stock. The
210,304-byte standalone entry still differs from the 207,360-byte
stock entry, and the first differing instruction allocates the stack
frame.

Using unsigned factorization lane coordinates preserved all acceleration
bits. With reference substitution held fixed, the entry shrank from
208,000 to 206,848 bytes and used a 976-byte stack frame. Changing the
pivot failure predicate, shared-store address expression, or rank-one
product operand order individually emitted the same executable entry as
the signed-coordinate control.

The standalone unsigned-coordinate build matched all 936,960 acceleration
words.
Its three two-launch graph medians on the RTX 3090 were 475.6, 476.7,
and 469.5 µs against paired stock medians of 504.8, 503.8, and 497.7 µs.
It emitted a 209,664-byte entry with a 952-byte stack frame. The stock
entry is 207,360 bytes and uses a 1,056-byte stack frame. The first
differing instruction sets that allocation.

The terminal Cholesky pivot uses the unguarded approximate inverse root
on the diagonal owner lane. Publishing the result on diagonal test
matrices exposed a difference for a negative pivot, NaN, and negative
infinity. An explicit failure value wrote `0x7fc00000`. The reference's
inverse root and multiply wrote `0x7fffffff`. Using the Modelica pivot
operation through the unguarded terminal path matched the acceleration
and factor bits for all eight test values at both the initial and terminal
pivots. The eight values were positive one, positive and negative zero,
negative one, NaN, positive and negative infinity, and the smallest
positive subnormal.

The terminal CUDA schedule uses the stored diagonal already returned by
`preparePivot`. Linking against Warp substitution reproduced the prior
Rumoca instruction bytes when the terminal scale was expressed this way.

The generated Modelica pivot predicate lets the CUDA schedule initialize
the scale to zero, run the inverse root on valid lanes, and reuse the
predicate for the failure shuffle. In the factorization region, the
emitted PTX then matched the stock counts of 61 inverse roots, 1,986
multiplies, 1,701 subtracts, 952 shuffles, 64 shared float loads, and 285
shared float stores. Register moves and lane predicates still differed.

With the terminal pivot, generated predicate, and the post-factorization
block barrier, the standalone entry had 16 static block barriers, as
stock does. It matched all 936,960 archived accelerations. Its three
paired two-launch
graph medians were 478.7–479.7 µs versus 495.6–496.6 µs for stock.
The 210,432-byte entry still differs at the first stack allocation.

The resident replay now uses the checked `positivePivot` operation
from `Agibot089ResidentInertia.mo`. On the pinned CUDA 13.4.92 compiler,
the generated resident kernel retains the same 15,744-byte entry and
reachable executable code after this change. It passed the isolated
936,960-word inertia replay and the 45,854,400-word, 34-stage
free-motion replay across 320 worlds and 24 snapshots.

The standalone comparison also builds from that same Modelica model,
including its explicit fused multiply-add. Binding the factorization
operands in the order used by the earlier contracted-expression build
reproduced all 1,701 factor fused instructions in the NVIDIA
disassembly. The first instruction difference between those two
Rumoca builds moved past the factorization barriers. Against stock
Warp, the shared-Modelica build matched the archived accelerations.
Both inertia launches took 488.4 µs versus 497.2–498.7 µs for stock
in three paired runs. Its stack frame is still 952 bytes against the
reference's 1,056 bytes.

The split substitution can also be rebuilt through the Modelica CUDA
Jinja target. This emits CUDA C++ for the two 32-lane fragments, calls
checked Modelica scale, residual, and reciprocal operations, and uses
the CUDA trap intrinsic in the status check. The rebuilt standalone
entry and its reachable code match the preceding Rumoca build byte for
byte. With reference factorization held fixed, the generated substitution
control also reproduces its preceding Rumoca build and matches all
936,960 acceleration words. That control has a 1,048-byte stack frame
and a 207,232-byte entry. Stock uses 1,056 bytes of stack and a
207,360-byte entry.

Expressing the high fragment's padded-lane bound separately from its
relative directional bounds and specializing the two endpoint updates
reproduced the reference's 55 combined predicates at the same shuffle
positions. The compiler-emitted substitution region also had the same
29 unsigned less-than and 29 unsigned greater-than comparisons. For
two equivalent CUDA address projections, the remaining opcode count
difference in that region was two float moves that initialize values
on padded lanes. This count comparison leaves instruction order,
operands, register allocation, and runnable bytes to the machine-code
audit.

An ordered comparison of the emitted substitution showed that the
reference updates the high fragment first during backward substitution.
Generating the high update first and handling the final one-lane
update separately reproduced that order and the shared-memory offset
for the final update. Both source changes preserved all 936,960
archived accelerations. After normalizing symbols and replacing
virtual-register numbers with their register classes, the remaining
substitution stream differences were two moves that initialize padded
lanes and 27 directional predicates emitted
after their shuffles. In the NVIDIA disassembly of the substitution-only
control, the region contains 120 shuffle instructions and four reciprocal
instructions in both builds. The generated region also contains three
extra register moves, a uniform constant load, and a uniform shift.

The reordered standalone build matched all 936,960 archived acceleration
words. It also matched 39,040 acceleration words on
640 deterministic diagonally dominant packed matrices. Its three paired
two-launch graph medians were 487.9–489.4 µs against 498.2–500.2 µs
for stock. The 210,048-byte entry still allocates 952 bytes of stack,
compared with 1,056 bytes in the 207,360-byte reference entry.

The standalone bit-coordinate build matched all 936,960 archived
accelerations.
It took 493.1–495.6 µs for both inertia launches versus 502.8–505.9 µs
for stock across three paired runs. Its 210,304-byte entry allocates
960 bytes for its stack frame, and its machine code differs from stock.
Both other address projections also passed the standalone acceleration
replay. Each uses a 210,048-byte entry and a 952-byte stack frame, with
different instruction bytes.

Using unsigned shuffle payloads or indexed register fragments produced
the same executable entry in the factor-only controls. Both schedules
passed the archived acceleration replay, and neither changed the
1,056-byte versus 976-byte stack-frame difference in that comparison.
Static disassembly places most local-memory operations before the
first inverse-root instruction, including 375 of 382 local loads and
187 of 202 local stores in stock. This includes the gather code even
when changes are confined to the factorization and substitution bodies.

The shared-storage alignment, pointer aliasing, and read-only matrix
controls reproduced the standalone entry and reachable helpers. Four
changes to inactive factor lanes preserved every archived acceleration
word and the 952-byte stack allocation. The lower-triangle clear loop
also passed the replay with either a guaranteed first iteration or a
bounded lane index. Both forms still differed at the stack allocation.

Linking the current generated launcher to each combination of solver
bodies isolated the stack difference. Each combination matched all
936,960 acceleration words in three paired runs. Stack allocation and
static local-memory instruction counts come from the NVIDIA disassembly.
Each timing covers both inertia launches together.

| Factorization body | Substitution body | Stack bytes | Local loads | Local stores | Range of trial medians |
| --- | --- | ---: | ---: | ---: | ---: |
| Reference | Reference | 1,056 | 382 | 202 | 500.7–502.2 µs |
| Reference | Modelica | 1,048 | 380 | 201 | 498.7–499.7 µs |
| Modelica | Reference | 976 | 359 | 181 | 492.0–495.6 µs |
| Modelica | Modelica | 952 | 350 | 175 | 490.0–491.5 µs |

The reference bodies reproduced all 207,360 entry bytes and both
reachable device helpers from the current generated launcher. With
reference factorization, the Modelica substitution retained the
reference's 15 local stores inside factorization and six reloads before
clearing the lower triangle. Replacing factorization removed those
stores. All four substitution arithmetic controls matched the output
bits and retained the 1,048-byte frame when linked to the reference
factorization. The two multiply-then-subtract forms with contraction
enabled reproduced the generated substitution control's entry bytes.

With reference factorization held fixed, both substitution regions emit
187 fused updates, 120 shuffles, four reciprocals, 187 shared loads, and
122 shared stores. The generated region adds three register moves and
two instructions that prepare the output stride for the final store.
Three equivalent stride expressions and three branch hints reproduced
the same entry bytes. Linking the generated factorization and substitution
against Warp's original launcher also reproduced the standalone entry
bytes and matched all archived accelerations. These controls leave the
instruction and stack differences in the generated solver bodies.

Separating pivot value selection from lane ownership reproduced the
reference's floating-point select after the first inverse root in the
compiler output. Using row and column coordinates also reproduced the
reference owner test at that pivot. All three forms passed the archived
acceleration replay with reference substitution linked. Their stack
frames were 968 or 976 bytes, and each emitted more instructions than
the 12,843-instruction baseline with generated factorization.
Selecting the diagonal this way only at the first pivot emitted one
additional instruction and kept the same 976-byte frame. Extending the
unsigned register representation to more fragment rows also preserved
that frame and the spill counts. Both controls matched the acceleration
words with reference substitution linked.

Modelica now supplies the interior pivot's guarded inverse square root
and diagonal replacement. The CUDA schedule supplies lane ownership and
the target's quiet NaN value. The generated solver matched the 936,960
archived acceleration words.
Three Modelica branch forms produced the same executable section.
The build still uses a 952-byte stack frame with 350 local loads and
175 local stores. In the disassembled factorization region, both builds
emit 1,701 fused updates, 407 float multiplies, and 862 shuffles.
The linear-lane comparison emitted 120 integer compare-and-set
instructions and 12 bitwise lookup instructions. Building an ownership
mask in the first eight pivots emitted 86 and 67. Computing the mask
directly from the lane coordinates emitted 68 and 68 in the
210,048-byte executable section. Warp emits 73 and 93. The
coordinate-based mask reuses the same ownership pattern every eight
pivots and passed the acceleration replay.

The CUDA 13.4.92 disassembler reports 77 and 77 live general-purpose
registers at the two barriers entering Warp's factorization. The
standalone build reports 62 and 70. Warp has 15 local stores during
factorization, in the block that loads the last column fragment. It
also emits six reloads for the lower-triangle clear loop when its
four-way unrolled prefix has two or three entries. In the pinned
32-lane launch, each lane processes 116 or 117 matrix cells, so the
prefix has zero or one entry.

Grouping the padded fragment loads changed the live register counts at
those barriers to 63 and 69. An explicit four-way clear loop with
precomputed prefix coordinates produced counts of 62 and 71 and one
local load during factorization. An unsigned clear index produced 62
and 74. Each control matched all archived acceleration words and kept
the 952-byte stack frame.
Giving the compiler the pinned lane bound reduced the entry counts to
45 and 56 with the same frame. Sharing the prefix coordinates with the
dense gather produced 49 and 60 live registers and a 960-byte frame.
Both controls matched the archived accelerations. The pinned
deployment retains the original clear loop.

The reference dispatches the last-column loads without assigning a
padding value in the linked CUDA compiler output. The disassembled
kernel reloads 14 of those slots before the factorization barriers and
overwrites them in the active lanes after the barriers. A compile-only
control that removed the generated padding initializer reproduced all
15 local stores and the local reload in the factorization region. With
reference substitution held fixed, its stack grew to 1,064 bytes and
its executable section shrank to 207,744 bytes. Warp uses 1,056 stack
bytes and a 207,360-byte section. The compile-only control has
indeterminate C++ values in its inactive lanes.

Enumerating the 61 pivots and 32 lanes checked the inputs to all 47,232
in-bounds trailing-matrix updates and all 1,891 upper-triangle stores.
Both shuffle sources for an in-bounds update map to in-bounds matrix
coordinates. The 207 padded fragment slots have no path to a valid
pivot or published factor entry in this schedule. Changes to the tail
address, branch ordering, defined padding values, and the factor's
contracted multiply-subtract matched the archived acceleration bits.
Each of those controls retained the 952-byte stack with reference
substitution linked. Filling the padding with neighboring fragment values
or in-bounds values from the first column panel also matched the archived
accelerations.
Restricting arithmetic and shuffles to active tail lanes also matched
the archived acceleration bits. The extra control flow increased the
entry size. Remapping unused shuffle inputs to valid source lanes
reduced the factor-only entry to 208,384 bytes. With both generated
solver bodies linked, the entry grew to 210,560 bytes.

The factorization CUDA template loads the valid tail fragments first and uses
guarded values for the first pivot's scale and shuffles. It initializes
the padding before the unconditional update. With reference substitution
held fixed, this schedule emits all 15 reference local stores and the
reference's 1,056-byte stack allocation. With the prior substitution
template linked, the generated entry also emitted the 15 stores and
used 1,040 stack bytes. The first byte difference was in the stack
instruction.

Moving the high-fragment loads ahead of the low reciprocal in the
generated substitution also matched all archived acceleration bits. That
control matched Warp's 1,056-byte stack allocation, with the first byte
difference at `0x72`. CUDA compiler output for the reference places the
low reciprocal before those loads in both sweeps. The template retains
that ordering.

The current substitution template reads and scales the high RHS fragment
only in lanes that own it. All lanes still execute the warp shuffles and
each high-fragment broadcast selects an active lane. Checking every owner
and lane verifies all 1,740 high-fragment updates, 58 broadcast sources,
and 58 stores across the two sweeps. The standalone candidate now matches
Warp's 1,056-byte stack allocation and the first 11 instructions. Its
first byte difference at `0xb2` is the destination register of the first
packed-gather index addition. It emits 376 local loads and 198 local
stores, compared with 382 and 202 in Warp. The generated build matched
936,960 acceleration values.
Four controls varied the high-fragment guard, coefficient address, or
the padding write before the last rescale. Each passed the archived
acceleration comparison and retained the first differing byte at `0xb2`.

Relinking both generated solver bodies with Warp's captured launcher
reproduced the standalone executable bytes. With reference factorization
and generated substitution, the first gather index addition also matched
Warp's bytes. The first difference then moved to `0xc0`, where the
compiler loaded both packed-mass strides together. Both controls matched
the archived accelerations.

Comparing spills up to the first pivot identified two pairs of local
slots that the standalone kernel accesses with 64-bit instructions.
Warp accesses those slots separately and also spills the column of the
second candidate for the lower-triangle clear. That column is read on
the two- or three-entry clear prefix. The pinned launch never enters
that prefix. Changing the gather's first-slot initialization or using
an explicit rank-one mass view reproduced the standalone executable
bytes or left the first difference at `0xb2`. Changing the clear's
prefix representation also preserved the archived outputs and moved
the stack and register allocations without matching the reference.

The first pivot now validates the diagonal in Modelica and selects its
unsigned payload on the pivot owner. The generated CUDA compiler output
uses the reference's row-and-column ownership test and bitwise result
selection. The per-barrier comparison of opcode sequences and predicate
polarity dropped from 2,335 to 2,300 edits. The strict comparison still
starts at `0xb2`. The updated build matched the full acceleration archive.
In three paired
trials, two-launch graph medians were 499.7–501.2 µs for Rumoca and
499.2–500.7 µs for Warp.

The Modelica factor update now gives the fused multiply-add the
reference's operand order. The CUDA schedule uses the other Modelica
update for the final matrix entry, matching the reference's single
exception. Across factorization, Warp and Rumoca both negate the second
machine operand 1,700 times and the first machine operand once. The
executable delta from the previous Rumoca build consists of the two
operand-sign bits in each of 1,700 instructions. The reference
comparison still first differs at `0xb2`.

The updated build passed the archived acceleration comparison. The direct
free-motion graph also
matched 45,854,400 values across 34 stages. Three paired standalone
trials gave two-launch graph medians of 496.1–496.5 µs for Rumoca and
498.7–499.7 µs for Warp.

Evaluating the ordered pivot comparison before lane ownership in Modelica
gives both factorization bodies 59 `FSETP.LTU.AND` and one `FSETP.GE.AND`.
The reference still differs in predicate polarity and the surrounding
register moves. The per-barrier opcode and predicate sequence distance
fell from 2,300 to 2,268 edits. The strict comparison still first differs
at `0xb2`.

The normal build reproduced the tested kernel instructions. The updated
graph matched 45,854,400 values. Three paired
24-snapshot trials measured two-launch medians of 494.6–495.6 µs for
Rumoca and 492.0–492.5 µs for Warp, a paired gap of 0.5–0.7%.

Comparing the interior pivot's row and column directly replaces the shared
ownership bit mask. All 1,888 interior pivot/lane pairs select the same
owners. The CUDA output now matches the reference's 52 regular and seven
inverted predicate inputs to `FSETP.LTU.AND`. The factorization's integer
compare-and-set count fell from 92 to 80, with 73 in Warp. The per-barrier
opcode and predicate sequence distance fell from 2,268 to 2,250 edits.
The first executable difference remains at `0xb2`.

The direct graph replay and standalone acceleration check matched bitwise
with the new ownership expression. The paired graph medians were 494.592,
496.080, and 495.616 µs
for Rumoca and 493.568, 493.568, and 496.112 µs for Warp.

The two barriers entering factorization carry 84 live general-purpose
registers in this build and 77 in Warp. Around the guarded inverse root,
Warp typically clears the scale register unconditionally before assigning
the valid result. Rumoca typically predicates both assignments. Initializing
the Modelica scale before an explicit conditional produces the same
executable instructions as the conditional expression.

Seeding the scale through its inactive Modelica call and conditionally
calling the active case makes the linked PTX reuse the failure predicate
for the scale guard and shuffle. It places the first zero assignment next
to its guard as in Warp, and hoists later zero assignments. In the NVIDIA
disassembly the variant carries 83 live general-purpose registers at the
two barriers. The per-barrier opcode and predicate sequence distance fell
from 2,250 to 2,204 edits, with the first byte difference still at `0xb2`.
The direct replay and both inertia outputs matched bitwise. Across nine
paired 24-snapshot trials, the
median difference was 2.624 µs (0.53%) on the two-launch graph, with
Rumoca slower. The preceding ownership-only build's median difference
was 2.560 µs in the same interleaved trial sequence.

In triangular substitution, comparing lane positions as unsigned replaces
the signed direction predicates in the linked PTX. The generated region
now has 31 unsigned less-than and 30 unsigned greater-than predicates,
versus 29 of each in Warp. The per-barrier opcode and predicate sequence
distance fell from 2,204 to 2,170 edits. The executable still differs at
`0xb2`. Both signed and unsigned forms give the same executable when
linked with the reference factorization and first differ from stock at
`0xc0`. The signedness change affects the standalone link.

The updated standalone solves and direct graph matched bitwise. Over nine
paired trials the two-launch graph
was a median 2.560 µs (0.53%) slower than Warp. The paired gaps ranged
from 5.120 µs faster to 5.120 µs slower.

The full 32-lane fragment uses equality for the last active lane in the
forward sweep, skips the empty final update, and uses inequality for the
first backward update. Enumeration checked all 3,904 lane and owner
combinations across the two sweeps. Both linked PTX substitution regions
now use 29 unsigned less-than and 29 unsigned greater-than predicates.
The per-barrier opcode and predicate sequence distance dropped further
to 2,155 edits. The normal build reproduced the experimental entry bytes,
and the strict stock comparison still first differs at `0xb2`.

The final replay matched bitwise.
Across nine paired trials the endpoint build was a median 2.048 µs
(0.42%) slower than Warp. The preceding unsigned build had the same
median gap in the interleaved trials.

Deferring contraction to the CUDA toolchain matches Warp's linked PTX
operation form for the factor updates. In both multiply operand orders,
the assembler then negates the first machine operand in all 1,701 fused
updates. The explicit Modelica fused update is needed to reproduce
Warp's operand placement with the current generated schedule.

The linked PTX has 952 factorization shuffles in both builds. Rumoca places
851 bit-to-float moves immediately after them, and Warp places 477. Keeping
the column shuffle results as bits until arithmetic reduces Rumoca's count
to 559. Keeping every result as bits reduces it to 109. Both controls produce
the same executable bytes as the current Rumoca build, so this PTX difference
does not explain the machine-code gap. Initializing the first padded tail
entry before the fragment loads makes the first executable mismatch earlier,
at `0x12`.

The reference computes unsigned coordinates for the lower-triangle clear
loop's short prefix and signed coordinates for its four-entry body. Three
controls kept that distinction explicit and varied how the prefix advances
to the body. On the current solver they changed the stack allocation and
moved the first executable mismatch earlier, to `0x12` or `0x34`. The
standalone launcher retains the compiler-unrolled clear loop.

The factor shuffle sources now add the lane offset to its group base. The
base and offset occupy disjoint bits, and enumeration verified all 26,592
source choices. For the row offsets, the generated kernel now uses `IADD3`
where Warp does. The per-barrier opcode and predicate sequence distance
fell from 2,155 to 2,148 edits, all before factorization. The first executable
difference remains at `0xb2`.

The normal build reproduced the tested executable and matched the direct
replay bitwise. Across nine paired
24-snapshot trials the two-launch graph was a median 2.048 µs (0.41%)
faster than Warp. The preceding bitwise-offset schedule was 1.952 µs
faster in the same interleaved trials, so the timings do not resolve a
performance gain from the offset change.

An experimental launcher emitted two fragments for the 61-value RHS
load, scratch copy, and result store. The reference and experiment have
the same static load and store counts in those linked PTX regions. The
per-barrier opcode and predicate sequence distance dropped from 2,148
to 1,884 edits. The 206,976-byte executable differs from the 207,360-byte
reference at byte `0x12` in the destination register for the thread index.
Across nine paired 24-snapshot trials the two-launch graph was a median
6.144 µs (1.22%) faster than Warp. The reference-shaped launcher was
1.024 µs faster in the same interleaved trials.

Relinking the launchers against the same captured solver bodies isolates
the transfer change. The reference-shaped launcher reproduces all 207,360
reference instruction bytes, including the reciprocal helper. The
two-fragment launcher differs at byte `0x34`, with a 1,048-byte stack frame
instead of the reference's 1,056 bytes. The standalone parity build uses
the reference-shaped transfer loops. Replacing only substitution with
Rumoca's generated body first changes byte `0xc0`. Replacing only
factorization first changes byte `0x12`. With both generated bodies, the
first change is at byte `0xb2`. The solver replacements affect register
allocation before execution reaches either solver body.

In a repeat of the nine interleaved trials, the reference-shaped
standalone build was a median 1.536 µs faster than Warp for the two
inertia launches. The paired differences ranged from 3.072 µs faster
to 2.560 µs slower. The two-fragment experiment was a median 6.048 µs
faster in the same series.

For 15 pivots in the three interior upper panels, the reference guards
scaling with an absolute column comparison. The generated factorization
now uses those same comparisons. Enumeration checked all 480 lane and
pivot choices against the earlier relative column tests. With reference
substitution held fixed, the linked factorization now emits all 16
matching bitwise OR instructions. In the all-generated executable, the
factorization's opcode and predicate sequence distance dropped from
1,063 to 1,002 edits. The first byte difference remains at `0xb2`.
The factor-only linked PTX still has 16 extra float selects around the
first pivot's padded entries. These include the tail scale guard and
the padding assignments before the first trailing update.
Across nine paired trials, the updated two-launch graph ran a median
1.936 µs faster than Warp, with paired differences ranging from
3.072 µs faster to 1.536 µs slower.

The last column panel also uses absolute column indices at pivots 58
and 59. The guard comparisons agree with the relative tests across all
32 lanes. The change affects exactly two 16-byte instructions in both
the standalone Rumoca executable and the control with Warp substitution.
Each compare now reads the existing absolute column register with an
immediate of 58 or 59. Direct owner comparisons at the terminal pivot
changed more than 1,900 encoded instructions in the control.

The initial paired series measured a 2.560 µs median gap with Rumoca
slower. A second series interleaved 12 trials each of the updated build,
the preceding build, and a byte-identical Warp control. Rumoca's median
gap was 1.080 µs faster than Warp. The control against itself ranged from
4.720 µs faster to 2.480 µs slower. Both median gaps are smaller than
the largest deviation in the control.

The padding check propagated dependencies from all 207 padded slots
through the warp shuffles and all 61 pivots. None reached the 1,891
published upper-triangle entries or the 47,232 in-bounds updates.
Separating the first tail scale and update into guarded arithmetic
brings the factor-only executable to Warp's 121 float selects. It raises
local loads from one to 15 in factorization, while Warp uses one. The
parity build retains the unconditional update with explicit padding.

With the Warp factorization held fixed, the substitution's 179
multiply-subtract operations can be contracted by the CUDA assembler or
emitted as explicit fused calls. Both forms produced identical machine
code in this control. The guarded high-fragment scales and the placement
of the reverse-sweep predicates account for the remaining structural
differences in linked PTX.

The last reverse high-fragment update uses the same cached-scale
assignment as the preceding updates. Only lane zero consumes that
scale on the final high-fragment broadcast. Enumeration checked all 58
high-fragment stores and broadcasts across the two sweeps. With Warp
factorization held fixed, the change reduced the post-factorization
opcode and predicate sequence distance from 37 to 31 edits. The first
byte still differs from Warp at `0xc0`. In the full Rumoca build, the
change first affects byte `0x3170d` relative to the previous Rumoca
cubin. The strict comparison against Warp still differs at `0xb2`.
In nine paired RTX 3090 trials, the new build's median gap was 0.432 µs
slower than Warp, with differences ranging from 1.792 µs faster to
3.072 µs slower. The previous build's median gap was 1.040 µs slower
in the same interleaved series.

With Warp factorization held fixed, marking the substitution buffers as
non-aliasing or swapping multiply operands by fragment or sweep
reproduced every byte of the 206,592-byte substitution control.
Unconditionally scaling the padded RHS lanes moved the first difference
from byte `0xc0` to `0x34` for each defined padding value tested.
With Warp substitution held fixed, reversing the factor scale operands
or emitting the first pivot's unpadded updates in row order reproduced
every byte of the 209,664-byte factorization control.

The factorization control and Warp issue the same sequence of 72
shared-memory loads before the first pivot in linked PTX. This comparison
uses each load's width and tile offset. In the disassembly, the 26
instructions before the first reciprocal square root also match in
opcode and predicate form. The first two reciprocal-root windows contain
16 additional floating-point selects in the control. The linked PTX
places one in the first tail scale and 15 in the first update to the
padded tail entries.

One control loaded the top tail fragment through its linear tile offsets.
The padded columns read the next row's first three entries, which stay
within the tile and cannot affect an in-bounds output. With Warp
substitution held fixed, the first differing byte moved from `0x12`
to `0xb2`. With both Rumoca solver bodies linked, it moved in the other
direction, from `0xb2` to `0x12`. The full control still matched
all archived acceleration and factor words and both failed-pivot suites.
The parity build keeps the guarded tail load because the executable
comparison covers both solver bodies together.

The register census at the two block barriers before factorization
shows the effect of linking the two solvers together. The table counts
live general-purpose registers. Each executable declares 255 registers
per thread, and the argument layout and launch metadata fields match.

| Factorization | Substitution | Live registers at both barriers | Local stack bytes |
| --- | --- | ---: | ---: |
| Warp | Warp | 77 | 1,056 |
| Warp | Rumoca | 77 | 1,056 |
| Rumoca | Warp | 79 | 1,056 |
| Rumoca | Rumoca | 83 | 1,056 |
| Rumoca with linear top tail load | Warp | 63 | 1,056 |
| Rumoca with linear top tail load | Rumoca | 79 | 1,040 |

Following register reads through the CUDA control-flow graph accounts
for the six-register difference between the standalones. Both kernels
have 36 live values with a possible first read in factorization. Warp
has nine whose first read is after factorization in the same iteration,
and Rumoca has 14. The other 32 Warp and 33 Rumoca registers are only
read on another grid-stride iteration. The pinned 320-block launch with
32 lanes per block processes its 10,240 indices in one iteration.
Three of the values Rumoca carries past factorization are shared-memory
addresses for clearing the lower triangle.

Making the clear prefix explicit and using linear store offsets preserved
all 1,830 lower-triangle writes, with one writer per entry across the 32
lanes. Each of three prefix implementations matched all archived
accelerations. Two variants reduced both
pre-factorization barriers from 83 live registers to 65, compared with
77 in Warp. Their first executable differences moved earlier than
`0xb2`, so the parity build retains the existing loop.

Accessing the contiguous RHS and result tiles through linear indices
also matched the archived accelerations. Applying that change to all
three transfers reduced the live register count at the barriers to 79.
The first executable difference moved to `0x12`.

For the RHS load, scratch copy, and result store, the pinned Warp
link emits two static load/store pairs per transfer in PTX. The original
Rumoca link emits seven per transfer, with a three-entry prefix and a
four-entry unrolled loop for the signed induction variable. With the
pinned 32 lanes and 61 values, each lane visits one or two entries.

The transfer expansion also depends on which solver is linked. Holding
the original signed launcher fixed gives these static PTX counts between
the block barriers. Each count denotes a load paired with a store.

| Factorization | Substitution | RHS load | Scratch copy | Result store |
| --- | --- | ---: | ---: | ---: |
| Warp | Warp | 2 | 2 | 2 |
| Warp | Rumoca | 2 | 2 | 2 |
| Rumoca | Warp | 7 | 7 | 2 |
| Rumoca | Rumoca | 7 | 7 | 7 |

In the Warp link the branch guarding the second RHS load also guards
the second scratch copy. Replacing factorization alone changes both
transfers that precede substitution. The result store expands only
when both solver bodies are replaced in this control.

Using an unsigned lane index for the RHS load reduced its linked PTX
to three static load/store pairs and kept the signed global array
bounds check. The executable shrank from 211,712 to 210,304 bytes.
The opcode and predicate comparison after factorization dropped from
511 to 401 edits against Warp. The first differing byte remains
`0xb2`. Extending the change to the result store or to all three
transfers moved the first difference earlier.

Changing the output store alone reproduced one more full instruction at
the start of the kernel. Its first difference was the destination
register of the zero assignment at `0xc2`. Across the kernel it needed
2,143 opcode and predicate edits to match Warp, compared with 1,977 for
the RHS-load change. Both variants matched the archived accelerations.

Non-alias annotations on both generated solvers reproduced all 211,712
executable bytes. Matching Warp's NVRTC precompiled-header option also
reproduced those bytes. A Modelica multiply and subtract that CUDA
contracts reproduced every archived acceleration and the same live
register counts. It put the minus sign on the first multiply operand
in all 1,701 factor updates. The explicit fused operation retains Warp's
placement on the second operand in 1,700 updates.

The defined high-RHS padding controls matched every archived
acceleration. Combining the linear top tail load with a zero seed for
the padded RHS lanes and a separate final rescale reduced the
pre-factorization opcode and predicate edit count from 583 to 478. The
combined executable first differed from Warp at byte `0x12`, while the
unsigned RHS load matches through byte `0xb1`. The byte comparison stays
the parity gate.

Giving CUDA the pinned 32-lane bound at the signed RHS load restores
Warp's two static load/store pairs in all three transfers. The same
bound at the factorization entry also restores all three counts.
Adding it at the scratch copy restores the copy and result store, and
adding it at the result store restores that transfer alone. These
controls show where the bound affects unrolling across the linked
functions.

The RHS-load control matched
all 936,960 archived acceleration words. Its executable is 207,744
bytes, compared with Warp's 207,360 bytes. The opcode and predicate
comparison after factorization fell from 401 to 87 edits, and the
whole entry fell from 1,977 to 1,681 edits. The strict comparison now
first differs at byte `0x12`, in the thread-index destination register.
Across its three transfer regions the linked PTX differences
are in the shared-memory addresses for the second fragment. Warp emits
the lane shift in each region and keeps the tile base in the memory
operand. Rumoca reuses a shifted index and adds the RHS tile base before
the memory instruction.

The generated factorization now supplies the bound at its entry. The
Rust graph launches one 32-thread block per tile. In the matching
control, seven of the eleven non-empty PTX regions between block
barriers match Warp after consistent renaming of registers, labels, and
symbols within each region. This includes the lower-triangle clear and
all three RHS transfers. The remaining regions cover launch setup, the
indexed gather, factorization, and substitution.

The generated factor-entry build matched all 936,960 archived acceleration
words, 57,154,560 published factor words, and both 640-case failed-pivot
suites. Compared with the generated RHS-load build, it reduced the
post-factorization opcode and predicate distance from 87 to 26 edits,
and the whole-entry distance from 1,673 to 1,645. Its 205,952 executable
bytes still differ from Warp's 207,360 bytes.
The first difference is byte `0x34`, in the stack setup instruction.
The candidate reserves 1,064 stack bytes per thread and Warp reserves
1,056. The extra eight bytes hold one register-pair spill and reload
around the final indexed gather. The spilled pair holds the
grid-stride launch index. The other stack accesses stay within the
reference frame size. Reusing the fragment's initial zero for invalid
lookups, either at every slot or at the last slot only, preserved that
same spill and reload.

Comparing the final gather fragment's lane directly against its nine
valid entries removes that spill. The original and rewritten guards
agree for all 119,808 lane and slot combinations with up to 1,024 CUDA
threads. The replay matched all 936,960 acceleration words. The new
frame is 1,048 bytes, eight below the reference. The allocator also
changed the offsets of other spills. The executable comparison still
fails at `0x34`.

Moving the lane bound inside the factor body or declaring its column
coordinate before its row coordinate reproduces the generated
factor-entry executable byte for byte. Moving the bound after the
factor call or after its synchronization barrier changes the executable
and retains the same stack frame and gather spill.

The direct penultimate-fragment lane-bound build matched 936,960
acceleration words, 57,154,560
factor words, and both 640-case failed-pivot suites. It has the reference's
1,056-byte stack frame. The grid-stride register pair still spills into
the highest eight bytes of that frame. The first differing byte moves
from stack setup at `0x34` to the gather index's destination register at
`0xb2`. The opcode and predicate distance is 1,657 edits. The next
instruction zeroes a register in Warp and loads the uniform lookup
stride in Rumoca. Warp schedules that stride load later in the prologue.
Widening the lookup stride at declaration, reversing the integer
operands of the indexed byte-stride multiply, and combining the signed
transfer offsets each reproduce the control's executable byte for byte.

At the barrier immediately before factorization, `nvdisasm` reports
77 live general-purpose registers for Warp and 62 for Rumoca. Tracing
first reads through the control-flow graph finds 36 registers used by
factorization and nine used later in the same iteration in each build.
The remaining 32 Warp registers and 17 Rumoca registers are classified
as next-iteration values. The fifteen differing entries in this census
are lane-plus-slot indices used by gather bounds comparisons. The
pinned launch executes one grid-stride iteration per thread.

The launcher rebuild control compiles identical CUDA sources from two
directories and repeats one compilation. The NVRTC link inputs have
different bytes across the invocations, including those that use the
same relative source name. All five builds reproduce the same 205,952
executable bytes when linked with the same factor and substitution
inputs. The executable comparison is stable across those rebuilds.

Initializing the top tail slot to zero before its conditional load
lets the first pivot use that slot directly for scaling and shuffles.
With the original signed gather guards, this restores the 1,056-byte
reference frame. The generated build matches 936,960 acceleration words,
57,154,560 published factor words, and all 1,280 failed-pivot cases.
A paired `cargo xtask` replay in the flake's benchmark shell measured
medians of 502.176 µs for Rumoca and 508.848 µs for Warp for the two
inertia launches. The first SASS mismatch is at `0xc0`, where Warp zeroes a
register and Rumoca loads the uniform lookup stride. Warp loads that
stride at `0x11e0`. The opcode and predicate distance in the whole
entry drops to 1,449 edits. The number
of live general-purpose registers before factorization rises from 62
to 75, compared with 77 in Warp. Both builds carry 32 registers only
into the next grid-stride iteration. The remaining difference is two
registers whose first read is in factorization. Keeping either
final-fragment lane-bound guard with this factor body results in a
stack-frame mismatch at `0x34`.

After normalizing symbol names and virtual registers, the linked PTX
matches in seven nonempty regions between block barriers. The first
region differs at instruction 40. Warp computes the factor lane's
column mask before its row shift, and Rumoca emits the row shift first.
Declaring the column first in the CUDA source reproduced all 206,080
executable bytes of the Rumoca build.
The gather region's opcode counts differ by one `mov.f32` that
initializes the first packed entry before its guarded load. Returning
the value directly or using a conditional expression reproduced all
206,080 Rumoca executable bytes. Loading the first entry before
initializing the fragment moved the first differing byte back to `0xb2`.
The factor region still differs in the types of seven initial shared loads.
The linked substitution places 27 backward-sweep comparisons on opposite
sides of their shuffles. Both final substitution regions contain 187
fused updates with the same operand-sign counts.

Copying the object representation of each top-panel shared entry into
its unsigned shuffle register gives both linked PTX factor regions eight
unsigned and 64 floating-point shared loads. The generated executable
contains 206,208 bytes and reduces the overall opcode and predicate
distance to 1,439 edits. The first mismatch is still at `0xc0`.
The flake `cargo xtask` replay matched the full acceleration and
published-factor archives and all 1,280 failed-pivot cases. Its median
for the two inertia launches was 501.248 µs for Rumoca and 506.368 µs
for Warp.

Repeat the timing and acceleration checks using the same verified cubin.
Each trial starts a fresh process and alternates engine order across the
24 snapshots.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-inertia-replay \
  "$BUILD" "$REFERENCE_DIR" "$WARP_CUBIN" --trials 20
```

On the RTX 3090, Rumoca was faster in all 20 paired trials. The median
trial latencies were 499.144 µs for Rumoca and 503.248 µs for Warp, with a
median paired reduction of 4.096 µs (0.81%). Each trial matched all
936,960 archived acceleration words per engine. The same candidate cubin
passed published-factor and failed-pivot verification.

The corrected publication run uses diagnostic launchers with the same
factor output ABI. Build the reference publisher by linking the diagnostic
launcher against the captured Warp factorization and substitution LTO
objects. Its entry is `SonicResidentInertiaAbi` and its final argument is
the factor tensor. The combined check takes separate reference cubins
for instruction bytes and published factors.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-inertia \
  "$RUMOCA" "$MSL_ROOT" "$BUILD" \
  --toolkit-lib "$CUDA_LIB" --reference "$REFERENCE_DIR" \
  --warp-cubin "$WARP_CUBIN" --warp-publishing-cubin "$WARP_FACTORS_CUBIN" \
  --check-pivots --emit-linked-ptx --require-machine-code
```

`--emit-linked-ptx` saves `inertia_abi.ptx` from CUDA's linker beside
the cubin. The PTX shows the instruction and predicate sequence before
final assembly, while the machine-code gate compares the linked
executable bytes. Use the compiler built from the same worktree as the
templates. The generated `free_prefix_owners.cuh` calls `rsqrtf` for
the pivot scale in this deployment. Assembling the saved PTX separately
with CUDA 13.4.92 reproduced all 211,712 instruction bytes of the
Rumoca cubin.

The diagnostic writes all 57,154,560 factor words with distinct buffer
prefills on Warp and Rumoca, including both solves across 320 worlds and
24 snapshots. All written words matched. Both 640-case edge suites passed
with the prefilled buffers. The verification also reproduced a failure
when both diagnostic inputs used the non-publishing cubin. Publication
is separate from the timed launch and from the executable byte check.

An extended publication row with 3,722 words puts the factorization
status after the 3,721 factor words. In direct probes, Warp returns zero
when every pivot succeeds, or the one-based index of the first failed
pivot. Rumoca originally returned one for every failure. The Modelica
`firstFailedPivot` function records the first failure across the
generated CUDA schedule. Each of two 640-case suites matched Warp's
status, factor, and acceleration words. They tested all 61 pivot
positions with ten values, both with a single candidate failure and
with a second deliberately invalid diagonal. Add `--check-pivots` to
the command above and supply a Warp diagnostic publisher that writes
the extended row to replay both suites. The checker computes the
expected status from the input diagonal and compares each engine
against it. The regular executable reproduced the preceding Rumoca
build's 211,712 instruction bytes.
The checker rejected a diagnostic cubin that returned a Boolean for the
same matrix at which the reference reported failed pivot 2.

The Newton solver updates its mass-acceleration vector with each accepted
step. A diagnostic recomputing that vector with stock Warp's mass product
from final acceleration agreed on 62,667 of 468,480 values. The direct replay
uses the carried reference vector while the native Newton loop is in progress.

A separately captured 320-world deterministic stock graph executed 387 kernel launches at
the initial free-motion pose. For the 20 paired force and Euler entries
checked, the candidate matched the stock grid and block dimensions and
dynamic shared memory. The executable sections differed for all 20 pairs.
The reference assembles each motor's sparse row using its deterministic
counter and scatter stages. The direct replay uses the pinned single-writer
hinge mapping for those rows, so those stock launches are still part of the
deployment parity work.

## SONIC 089 GPU deployment reference

Use the vendor SONIC 089 model on both sides of deployment parity. The Warp
reference uses Float32, a 5 ms Euler step, sparse Newton constraints, and the
vendor model's six explicit loop closures. The comparison scenarios use
either self and floor contacts or contacts disabled. The free-motion run
still solves the loop closures and other enabled constraints.

Capture the executed kernels of a CUDA graph, including device-side solver
loops. The JSON includes launch order and geometry, kernel resources,
module source and cubin hashes, and the pinned fixture identity. Each
matched cubin has a `driver_resources` entry with register, local memory,
and static shared memory attributes queried from its CUDA functions.
Use those local memory values for deployment comparisons. The CUPTI
graph records can report zero even when the function uses local memory.
The report directory also retains the generated CUDA source and cubins in
Warp's cache, the graph dependencies in DOT format, and the Nsight Systems
trace. Pass `--deterministic` to capture the deterministic physics path. The
report includes the resulting determinism flags. These commands assume the
reference Python and Nsight Systems are on PATH.

```sh
python examples/benchmarks/agibot_speed/warp_deployment.py \
  "$MJCF" collision "$TRACE_DIR" --worlds 1024
python examples/benchmarks/agibot_speed/reference.py \
  "$MJCF" collision gpu --worlds 1024
```

On the RTX 3090, one 1,024-world contact graph replay starting at first
floor contact executed 175 kernel launches. The corresponding
contact-disabled replay executed 87. Both dispatched the 11 kinematics
branches per world as 44 blocks of 256 threads. Each body inertial frame
used one thread, with 188 blocks of 256 threads. The dense inertia factor
and solve dispatched one 32-thread block per world, using 30,304 bytes of
dynamic shared memory per block. Newton's constraint kernels repeat
according to convergence.

Median aggregate rates from the 24-step CUDA graphs with zero controls were
approximately 346,000 physics steps/s with contacts and 494,000 physics
steps/s with contacts disabled, both across 1,024 worlds. These timings
cover physics rollout. A full training throughput comparison also needs
the same actions, observations, rewards, resets and policy update workload.

The Modelica probe uses the attributed Warp quaternion equations in
`Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics`. Rumoca exports a
standalone Binary32 Map with Warp's launch geometry. The probe checks all
worlds after each of 24 steps and reports Float32 bit differences and kernel
resources.
The current Map ABI packs each result into one array and duplicates the
immutable body-local inputs to fit the compiler's per-world capture layout.
The probe also substitutes the generated Map into the physics graph and
checks the resulting trajectory against unmodified Warp in deterministic
mode. This probe uses up to 16 worlds. The combined graph below also
checks larger batches.
All other physics kernels in the substituted graph come from Warp.

```sh
python examples/benchmarks/agibot_speed/inertial_frames.py \
  "$MJCF" "$TRACE_DIR/collision.json" "$RUMOCA" "$MSL_ROOT" "$STAGE_DIR"
```

The inertia capture records the smooth and damping-adjusted solves over
24 steps. It saves the packed mass, tile gather, right-hand side and
accelerations from world zero. Warp's cuSolverDx `POTRF` and `POTRS`
use one 32-thread block per 61-by-61 tile. The separate tile reference
replays those calls against the saved systems. Rumoca's existing scalar
Cholesky generates the same acceleration bits for all 48 captured systems
per scene. Its launch uses one thread per system and its rollout adapter
packs and publishes the buffers in separate launches. The cooperative
replay below runs the same solve with the reference's one-warp launch.

The branch probe follows the 11 paths from the pinned rig in their
original order and uses one thread per world and branch, matching the
44-block launch at 1,024 worlds. The probe verifies that overlapping
branches agree with Warp's published frame. The resident branch replay
reads poses and publishes body and joint frames in the same launch.
It matched 14,573,568 values at 1,024 worlds over 24 physics steps,
using the same visited-body order as Warp.

The resident inertial-frame entry reads and writes the reference pose
buffers directly. Each thread transforms one body's center of mass and
principal-axis orientation with the shared Modelica quaternion functions.
The same cubin passed direct Float32 bit comparisons on four fixtures.

| Fixture | Bodies | Velocity coordinates | Worlds | Bitwise values over 24 steps |
| --- | ---: | ---: | ---: | ---: |
| AgiBot SONIC 089 | 47 | 61 | 320 | 2,526,720 |
| Pollen MicroDuck walking scene | 17 | 21 | 128 | 365,568 |
| MjLab Unitree G1 | 31 | 35 | 128 | 666,624 |
| MuJoCo Warp humanoid fixture | 17 | 27 | 128 | 365,568 |

```sh
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-frames" "$MJCF" \
  --agibot-deployment "$REPORT"
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-frames" \
  "$MICRODUCK_XML" "$G1_XML" "$HUMANOID_XML" --worlds 128 \
  --cubin "$BUILD/resident-frames/generated/inertial_frames_resident.cubin"
```

Pass `--resident-inertial-cubin` with this artifact to the SONIC 089
combined replay. Across three paired 320-world collision traces the
resident entry took a median of 2.24 µs, compared with 2.30 µs for
Warp and 63.46 µs for the earlier generated map. The resident CUDA
entry and the Warp entry still differ in machine code. The multi-rig
check covers the inertial-frame kernel.
The separate [MicroDuck deployment capture](../microduck_gate/README.md#warp-deployment-and-assembly-parity)
exercises the MicroDuck replay's complete launch inventory.

Build the Warp-compatible inertial-frame variant with
`inertial_frames_resident.py --warp-parity`. The equations for the offset,
center, and principal axes are in `WarpInertialFrame.mo`. The CUDA target
renders the checked Modelica operators with Warp's vector ABI. The
comparison harness binds the live arrays and uses the reference launch.
Pass `--inertial-parity-preamble "$BUILD/inertial-parity/generated/warp_inertial_operators.cuh"`
to the combined replay. Use `--resident-inertial-cubin` to select the
independently scheduled entry from the previous example.

```sh
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertial-parity" "$MJCF" \
  --agibot-deployment "$REPORT" --warp-parity
```

The Warp-compatible entry has the same NVIDIA instruction bytes and
device callees as the reference on the RTX 3090. It matched 2,526,720
Float32 values on SONIC 089 and 1,397,760 across MicroDuck, Unitree G1,
and the Warp humanoid fixture. The combined 320-world SONIC 089 replay
matched the checked state, constraint, and contact fields in both scenes.

The resident sparse-product replay uses one launch per operation on the
live mass and Jacobian buffers. The inertia product uses the same
per-DOF gather order and 244-block launch as Warp at 1,024 worlds.
The Jacobian product uses 1,792 blocks and preserves Warp's skip mask,
stored-column order and reference-subtraction modes. Both use 256 threads
per block and matched bitwise for 17,771,730 active outputs in a seeded
self-contact run at that batch size.

The current mass launch validates the static gather table once, then
streams its packed addresses and inlines the Modelica fused multiply-add
for each term. It matched 4,333,440 mass outputs over 222 launches in the
deterministic 320-world replay. Across three paired collision traces,
the seven iterative launches took a median of 67.1 µs in Rumoca and
73.8 µs in Warp. Each invocation's median paired difference favored
Rumoca. The exact NVIDIA instruction sequences still differ.

```sh
python "$B/kinematic_branches_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-branches" "$REPORT" "$MJCF" \
  --worlds 1024 --self-contact
python "$B/sparse_products_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-products" "$REPORT" "$MJCF" \
  --worlds 1024 --self-contact
```

Use a 1,024-world default collision report for these comparisons. Pass
`--resident-branches-cubin "$BUILD/resident-branches/generated/kinematic_branches_warp.cubin"`
and `--resident-products-cubin "$BUILD/resident-products/generated/sparse_products_warp.cubin"`
to substitute these entries in the combined rollout.

The attachment replay uses one thread per geometry, sensor site or
light. World-fixed geoms retain the pose written during data creation.
Dynamic geoms and sites compose the body frame with their model-local
pose. The two SONIC 089 lights use the fixed and subtree-center-targeted
modes. The targeted direction uses the FP32 square accumulation order
from the deployed Warp kernel.

At 1,024 worlds the three launches matched 12,349,440 output values
bitwise over 24 self-contact steps and a light probe with randomized
target centers. The probe includes a coincident target and light origin.

```sh
python "$B/attachment_frames_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/attachments" "$MJCF" --worlds 1024
```

Pass `--attachment-frames "$BUILD/attachments/generated/attachment_frames.cuh"`
to include the six published pose and direction buffers in the combined
rollout comparison.

Use `--attachment-parity-preamble "$BUILD/inertial-parity/generated/warp_inertial_operators.cuh"`
to run the geometry, site, and light operators from Modelica with Warp's
launch configuration. The same artifact provides the inertial-frame
operators. Light target offsets, normalization, and the fallback
direction are defined in `WarpInertialFrame.mo`. On the RTX 3090, all four
CUDA entries and their device callees match the reference with and without
contact. Both 320-world, 24-step rollouts match the six attachment outputs
bit for bit.

The motor replay emits FP32 transmission length, actuator velocity, fixed
gain, sparse force contributions, joint force limits and the smooth force
sum from Modelica. It uses the stock world-by-actuator or world-by-DOF
launches. Deterministic transmission and force scatter retain Warp's
counter reservation and summation schedules. In particular, the
transmission retains the stock eight counter records per thread.

The live comparison matched 10,011,648 outputs at 1,024 worlds with
default Warp atomics, and 3,128,640 at 320 worlds with full determinism.
The default comparison aligns sparse entries by actuator because atomic
reservations may change the backing storage order. High controls then
exercise both joint torque limits, clipping 29,696 forces at 1,024 worlds.

```sh
python "$B/actuation_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/actuation" "$MJCF" --worlds 1024
python "$B/actuation_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/actuation-check" "$MJCF" \
  --preamble "$BUILD/actuation/generated/actuation.cuh" --worlds 320 --deterministic
```

Pass `--actuation "$BUILD/actuation/generated/actuation.cuh"` to the
combined rollout to compare the actuator, moment, and smooth force
buffers at each step.

The rigid-body replay uses the stock world, joint, axis, body and branch
launches for spatial velocity, Newton–Euler acceleration and wrenches,
and passive forces. It preserves the free joint's three translational
updates before the angular-axis derivatives and the order of each
subtree's wrench sum. The passive replay uses the pinned model's
spring-free joints and supports world-specific DOF damping and gravity
compensation coefficients.

At 1,024 worlds it checked 99,905,536 values bitwise over 24 self-contact
steps and a probe with nonzero polynomial damping and gravity
compensation. Warp's scalar negation evaluates zero minus the operand,
which affects signed zero in the damping force.

```sh
python "$B/body_force_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/body-forces" "$MJCF" --worlds 1024
```

Pass `--body-forces "$BUILD/body-forces/generated/body_force.cuh"` to
include body velocities, bias and passive forces, and spatial
accelerations and wrenches in the combined rollout.

The subtree momentum replay computes each body's momentum, sums it
about the subtree center, and publishes the world subtree result. It
follows the stock body's inertia rotation order and the two passes over
tree roots for world linear and angular momentum. The live replay
matched 21,657,600 values at 1,024 worlds across 24 self-contact steps
and a probe with randomized spatial velocities and orientations.

```sh
python "$B/subtree_momentum_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/momentum" "$MJCF" --worlds 1024
```

Pass `--subtree-momentum "$BUILD/momentum/generated/subtree_momentum.cuh"`
to also compare subtree linear velocity, subtree angular momentum and the
published sensor buffer in the combined rollout.

The sensor replay publishes all 122 SONIC 089 channels in the original
position, velocity and acceleration launches. It uses generated FP32
site-frame gyro, velocimeter and accelerometer arithmetic along with the
real-sensor cutoff. At 1,024 worlds it matched 3,123,200 published
channels over 24 steps and a cutoff probe.

The wrench replay shifts applied wrenches into centroid coordinates,
projects them onto ancestor axes, and assembles the forces from the six
body-connect constraints and the four-edge contact pyramids. It retains
Warp's integer counts and deterministic atomic publications. At 320 worlds
the standalone replay matched 8,726,400 values across 24 steps and
six applied-wrench probes. The probes evaluate forces on live states before
the next integration step and cover 41,442 active contact wrenches.

```sh
python "$B/sensors_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/sensors" "$MJCF" --worlds 1024
python "$B/external_wrenches_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/wrenches" "$MJCF" --worlds 320
```

Pass `--sensors "$BUILD/sensors/generated/sensors.cuh"` and
`--external-wrenches "$BUILD/wrenches/generated/external_wrenches.cuh"`
to compare both stages during the combined rollout. The optional
`--wrench-seed` applies the same seeded body wrenches to both trajectories
every four steps. The combined 24-step rollout matched at 64 worlds with
seed 481 and at 320 worlds with motor controls alone.

For the 320-world free scene, use `--scene free --wrench-seed 481
--expect-badqacc` with the rollout options below. Both implementations
reported `BADQACC` for world 246 on steps 22–24 and matched raw FP32 bits
through the failure. Warp publishes its Cholesky output even when the
augmented pivot is nonpositive. The generated Newton and inertia launches
preserve that behavior, and the generated scalar constraint force preserves
Warp's NaN sign. The self-contact scene with those pushes requested 1,060
rows in world 246 on step 18, exceeding the 448-row capacity. Warp skips
canonical ordering for that world, and two unmodified Warp graphs produced
different row orders at that step. The rollout reports row capacity overflow
as a replay failure.

The Newton capture records the active CSR Jacobian, row counts and
types, regularization, warm start, initial matrix products and solver
outputs. The sparse Jacobian probe matches both the raw product and
the variant that subtracts the reference acceleration. At 1,024
worlds the sampled contact rollout has 130–193 active rows. The
contact-disabled rollout has 49 rows, including 18 scalar equality
rows and 31 DOF friction rows. Both run the sparse path for 61
velocities. The existing dense Modelica Newton replay assumes at most
32 velocities and cannot serve as the full SONIC 089 solver.

```sh
B=examples/benchmarks/agibot_speed
python "$B/warp_inertia.py" "$MJCF" collision "$TRACE_DIR/inertia.npz"
python "$B/inertia_tile_reference.py" "$TRACE_DIR/inertia.npz"
python "$B/inertia_arithmetic.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertia" "$TRACE_DIR/inertia.npz"
python "$B/kinematic_branches.py" "$MJCF" "$TRACE_DIR/collision.json" \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/branches"
python "$B/warp_newton.py" "$MJCF" collision "$TRACE_DIR/newton.npz"
python "$B/mass_product.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/mass" \
  "$TRACE_DIR/collision.json" "$TRACE_DIR/newton.npz"
python "$B/jacobian_product.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/jacobian" \
  "$TRACE_DIR/collision.json" "$TRACE_DIR/newton.npz"
```

The Newton capture can also record the initial 64×64 padded upper
Hessian and factor, gradient, search direction, and reduction outputs.
Use deterministic captures to check the grouped Hessian arithmetic
with the same run-to-run atomic reduction as Warp. The Hessian replay
gathers the contributing Jacobian groups on the host and runs one
generated lane per upper entry. It is a numerical replay of the
captured ranges. Its CUDA assembler runs without optimization for the
parity check.

On the RTX 3090, Warp launches its blocked Newton solve with 32
threads per world, 7,504 bytes of dynamic shared memory per block,
and four 16×16 tiles per factorization. The generated Modelica replay
follows the augmented column and preserves the local fused reduction
of search length and Newton decrement. The initial factorization
and the cached-factor replay each match 49,920 upper entries, 1,464
search components, and both reductions at all 24 steps in each scene.
The cached-factor replay pairs each captured factor with the previous
sample's gradient, wrapping the first sample.

The blocked replay uses scalar clock lanes and GPU buffer adapters.
Its generated CUDA entry uses 164,704 bytes of local memory per thread
on this build. The deployment trace shows no local memory per thread in
Warp's corresponding initial and iterative solve kernels.

```sh
for scene in collision free; do
  python "$B/warp_newton.py" "$MJCF" "$scene" "$TRACE_DIR/newton-$scene.npz" \
    --worlds 16 --deterministic
done
python "$B/sparse_newton_hessian.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/hessian" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/blocked_newton.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/blocked" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/inertia_rollout.py" "$MJCF" "$BUILD/inertia/generated/Agibot089InertiaArithmetic.cubin" \
  --inertial-cubin "$STAGE_DIR/generated/inertial_frames.cubin" \
  --branches-cubin "$BUILD/branches/generated/Agibot089KinematicBranch.cubin" \
  --mass-cubin "$BUILD/mass/generated/Agibot089MassProductRow.cubin" \
  --jacobian-cubin "$BUILD/jacobian/generated/Agibot089JacobianRow.cubin" \
  --blocked-newton-cubin "$BUILD/blocked/generated/Agibot089BlockedNewton.cubin" --action-seed 157
```

The combined rollout substitutes the branch frames, body inertial
frames, both inertia solves, sparse mass and Jacobian products, and
the blocked Newton search throughout its iterations. With seeded
motor commands held for four physics steps, both scenes match
474,240 Float32 values bit for bit over 24 steps in 16 worlds.
Warp still runs collision detection, constraint assembly, the Newton
iteration schedule and its remaining kernels.

### Cooperative CUDA replay

The solve replays link the same cuSolverDx routines as the pinned Warp
deployment. Rumoca emits the Binary32 tile products, search terms, and
indexed inertia load from checked Modelica. The benchmark CUDA targets
schedule those operations against the solver's resident Warp buffers.
Each substitution replaces one original kernel and adds no packing or
publication launches.

| Kernel | Grid at 1,024 worlds | Threads per block | Dynamic shared memory per block |
| --- | ---: | ---: | ---: |
| Initial and iterative blocked Newton | 1,024 each | 32 | 7,504 bytes |
| Smooth and damping-adjusted inertia | 1,024 each | 32 | 30,304 bytes |
| Euler damping derivative and diagonal | 244 each | 256 | 0 |
| Euler velocity | 244 | 256 | 0 |
| Euler position | 176 | 256 | 0 |
| Euler time | 4 | 256 | 0 |

The 1,024-world Newton replay exercises both factorization paths, factor
reuse, and both skip conditions using the captured systems. The inertia
replay matches 62,464 outputs across the 48 captured systems in each
scene. The Euler replay checks the live kernel inputs over 24 seeded
steps in 1,024 worlds. The full substitution replay uses 16 worlds and
compares 474,240 state values per scene over 24 steps.

The resident Euler entries inline the Modelica operators and drop the
per-lane global call frame. All five stages matched bitwise over 24 steps
at 320 worlds in both scenes. The position kernel dropped from 54.4 µs
to 3.9 µs in paired collision traces. Warp took 4.7 µs.

Use `--euler-parity-preamble` in place of `--euler-warp-cubin` to run the
same five Modelica updates using the reference Euler launch boundaries
and Warp array routing. Rumoca's CUDA target renders the Euler
operators from Modelica. Build the preamble with `microduck_euler_warp.py`,
as in the [MicroDuck deployment capture](../microduck_gate/README.md#warp-deployment-and-assembly-parity).
The `--euler-warp-cubin` option keeps the independently scheduled Rumoca
Euler CUDA entries available in the same replay.

On an RTX 3090, the 320-world self-contact replay matched 48,998,424
state and scalar values, 2,945,328 constraint fields, and 1,117,038 sorted
contact fields over 24 steps. The free replay matched 48,998,400 state
and scalar values and 2,257,920 constraint fields. The captured CUDA
graphs matched launch configurations for 361 kernels and 754 dependency
edges with self-contact, and 332 kernels and 620 edges in free motion.
Time, velocity, position, damping derivative, and damping diagonal
matched the reference CUDA entry bytes. The velocity warning retains
the CUDA `vprintf` linkage.

The Newton benchmark inlines the generated tile operators into the
cooperative CUDA entries. Each lane computes eight ordered scalar dot
products from Modelica. The resident entry allocates no global typed
call frame and the CUDA driver reports zero bytes of thread-local
memory. The 1,024-world stage replay matched the factor, search direction,
squared search length and Newton decrement. The 320-world deterministic
rollout also matched bitwise. The compiled instructions still differ.

Paired CUDA traces of the fifth collision step at 320 worlds measured
10.8 ms total for Rumoca's Newton initialization and iterations before
inlining, 1.54 ms with inlining and a global typed frame, and 0.330 ms
with the resident operators. The corresponding stock Warp launches
took approximately 0.240 ms in each trace.
The initial and iterative kernels still differ in their executable
sections and static shared memory. Warp reserves 128 static shared bytes
for each entry. The Rumoca entries use dynamic shared memory for their
tiles and report zero static shared bytes.

Three fresh timings of the 320-world deterministic collision graph with
inlining and a global typed frame yielded median aggregate rates of
903.8 world-steps/s for Warp and 902.7 for Rumoca. The median paired
difference was −0.69% for Rumoca. The measurements time physics graph replay.

Three later physics replays with the resident Newton, loop closure, force
transpose, Hessian, mass product, and line search measured approximately
828 world-steps/s for both engines. The median paired difference was
under 0.01%. With resident Euler entries added, Warp and Rumoca measured
median rates of 895.7 and 902.6 world-steps/s. The median paired difference
was +0.21%, with individual runs between −0.46% and +1.04%. Each run
used 20 measured steps after four warmup steps and alternated the launch
order. The comparison still uses the Warp graph and its unsubstituted
kernels.

Three later replays with resident inertial frames and the shared
Euler operators measured median rates of 915.4 world-steps/s in Warp
and 918.0 in Rumoca. The median paired difference was +0.28%. The
collision trajectory matched bitwise in every run. This measures the
physics replay with the recorded launch schedule and substitutions.

#### Per-node timing

Pass `--scene collision --profile-graph-step 5` to the combined replay
under Nsight Systems. The profiler captures two graph launches from
the same initial state and action sequence, with Warp first and Rumoca
second. Use CUDA graph node tracing and export SQLite.

```sh
nsys profile --trace=cuda --sample=none --cpuctxsw=none \
  --capture-range=cudaProfilerApi --capture-range-end=stop \
  --cuda-graph-trace=node --export=sqlite -o "$BUILD/paired-collision" \
  python "$B/inertia_rollout.py" "$MJCF" --scene collision \
  --profile-graph-step 5 [combined replay options]
python "$B/compare_cuda_graph_timings.py" "$BUILD/paired-collision.sqlite"
```

The report matches kernel invocations by CUDA graph node index and
checks the launch dimensions and invocation counts. It includes repeated
invocations inside solver loops. With several fresh traces supplied, it
reports the median paired duration difference per node and the worst
median paired difference across that node's invocations. Pass
`--require-no-slower` to fail when any invocation has a positive median
paired difference. Allocation and other work outside traced kernels are
measured by the separate whole-graph event timing.

```sh
REPORT="$TRACE_DIR/collision.json"
for scene in collision free; do
  python "$B/warp_inertia.py" "$MJCF" "$scene" "$TRACE_DIR/inertia-$scene.npz"
done
python "$B/newton_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-warp" "$REPORT" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/inertia_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertia-warp" "$REPORT" \
  "$TRACE_DIR/inertia-collision.npz" "$TRACE_DIR/inertia-free.npz"
python "$B/euler_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/euler-warp" \
  --deployment "$REPORT" --xml "$MJCF"
python "$B/inertia_rollout.py" "$MJCF" \
  --inertial-cubin "$STAGE_DIR/generated/inertial_frames.cubin" \
  --branches-cubin "$BUILD/branches/generated/Agibot089KinematicBranch.cubin" \
  --mass-cubin "$BUILD/mass/generated/Agibot089MassProductRow.cubin" \
  --jacobian-cubin "$BUILD/jacobian/generated/Agibot089JacobianRow.cubin" \
  --newton-warp-cubin "$BUILD/newton-warp/generated/newton_warp.cubin" \
  --inertia-warp-cubin "$BUILD/inertia-warp/generated/inertia_warp.cubin" \
  --euler-warp-cubin "$BUILD/euler-warp/generated/euler_warp.cubin" \
  --deployment "$REPORT" --action-seed 157
```

The reference source is [MuJoCo Warp v4.1.0](https://github.com/google-deepmind/mujoco_warp/tree/v4.1.0),
released under Apache 2.0. See the repository NOTICE for the Modelica
adaptations.

### Sparse constraint assembly replay

These replays run the pinned SONIC 089 collision scene for 24 steps,
changing the motor controls every four steps with seed 157. Rumoca
generates Binary32 contact eligibility and support widths, Jacobian
coefficients and row velocity contributions, and contact, loop closure,
and joint row properties. The benchmark uses the reference launch shapes,
allocation atomics, and float reduction modes. The replay adapters call
the generated arithmetic inside Warp kernels. The rigid contact update
uses a native CUDA kernel with the same input and output buffers.

| Substitution | Grid at 1,024 worlds | Threads per block | Registers per thread, Warp / generated | Generated local bytes per thread |
| --- | ---: | ---: | ---: | ---: |
| Rigid contact allocation | 384 | 256 | 48 / 54 | 784 |
| Sparse contact Jacobian | 5,248 | 128 | 90 / 126 | 1,440 |
| Rigid contact row update | 256 | 256 | 64 / 58 | 344 |
| DOF friction | 244 | 256 | 36 / 53 | 608 |
| Hinge and slide limits | 140 | 256 | 94 / 96 | 672 |
| Body connect equality | 24 | 256 | 99 / 176 | 2,912 |
| Constraint force initialization | 1,792 | 256 | 48 / 48 | 224 |
| Constraint force iteration | 1,792 | 256 | 56 / 60 | 224 |

The captured Warp kernels use zero local bytes per thread here. The
generated counts record the workspace-based typed-call ABI used for the
1,024-world capture. The resident body-connect replay below uses inlined
operators.

The ordinary 1,024-world launches check 2,255,340 contact allocations
and the widths of their 27,064,080 sparse entries. The Jacobian replay
compares 27,064,128 coefficients and column indices bitwise. Its 2,255,344
row velocities have a maximum absolute difference of zero. The contact
update compares 18,042,688 field values bitwise. The two joint kernels
compare eleven fields per row bitwise across 761,856 friction rows and
13,592 limit rows. The equality kernel compares 442,368 rows, with
6,635,520 Jacobian coefficients and column indices, bitwise across all six
loop closures. Independent atomic allocations are compared by row identity
and packing invariants since atomic reservation order can vary.

The resident body-connect replay inlines the Modelica anchor, column,
and row operators into the equality kernel. It matched 138,240 rows
and 2,073,600 Jacobian entries over 24 steps at 320 worlds. In three
paired traces, median kernel time was 57.5 µs for Rumoca and 62.8 µs
for Warp. The earlier workspace-based preamble also passed a 16-world
compatibility replay.

The two constraint force launches evaluate the scalar force and state for
equalities, dry friction, limits, and pyramidal contact rows. The direct
replay disables conditional graph execution so that it can inspect the row
states and force values after every active solver iteration. In 1,024
worlds it checks 3,473,156 rows across 24 initial launches and 17,601,998
rows across 213 iterative launches. It also checks both change counters
and the identities of rows changing quadratic membership.

Run these commands in the pinned GPU reference environment.

```sh
python "$B/contact_layout_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-layout" "$REPORT" "$MJCF"
python "$B/contact_jacobian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-jacobian" "$REPORT" "$MJCF"
python "$B/contact_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-rows" "$REPORT" "$MJCF"
python "$B/joint_rows_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/joint-rows" "$REPORT" "$MJCF"
python "$B/connect_rows_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/connect-rows" "$REPORT" "$MJCF"
python "$B/constraint_force_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/constraint-force" "$REPORT" "$MJCF"
```

Add these arguments to the cooperative rollout command above to run these
constraint kernels together with the original solver graph control flow.
The 16-world deterministic rollout compares 474,240 physics state values
bitwise in each scene, plus 112,896 constraint field values with contacts
disabled and 325,506 with contacts enabled.

```sh
--contact-layout "$BUILD/contact-layout/generated/contact_layout.cuh" \
--contact-column "$BUILD/contact-jacobian/generated/contact_column.cuh" \
--contact-row-cubin "$BUILD/contact-rows/generated/contact_row_warp.cubin" \
--joint-rows "$BUILD/joint-rows/generated/joint_rows.cuh" \
--connect-rows "$BUILD/connect-rows/generated/connect_rows.cuh" \
--constraint-force "$BUILD/constraint-force/generated/constraint_force.cuh"
```

### Deterministic contact and constraint ordering

Rumoca generates the total-order key for raw Float32 words from
`ContactRows.floatWordKey`. The target validates the key's checked Solve
operations before lowering them against the signed-word input and
unsigned-key output of the 32-bit ABI. The ordering preserves the signs
of zeros and the signs and payloads of NaNs. It runs in rigid contact
placement and sortedness checks, and in the contact and sparse constraint
rank and merge passes. The replay retains Warp's bucket scan, stable
tie-breaking, row gather, and remap launches.

```sh
python "$B/warp_deployment.py" "$MJCF" collision "$BUILD/deterministic-320" --worlds 320 --deterministic
python "$B/contact_order_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-order" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" --worlds 320
```

The direct 320-world replay matched 28,642 complete contact records and
24,084,480 constraint permutation indices over 24 steps. Separate probes
exercise 388 contact records and 20 sparse rows with tied keys, signed
zeros, NaNs, infinities, and differing sparse Jacobian layouts.
In the combined 320-world, 24-step collision rollout, 48,998,424 state
scalars, 2,945,328 constraint field values, and 1,117,038 sorted contact
field values matched bit for bit. The paired CUDA graphs matched launch
parameters and dependencies across 361 kernel nodes and 754 edges.
All six replaced sorting entries and their reachable device code matched
the captured sm86 machine code byte for byte. Emitting the typed bit
operations in sequence resolved an instruction-encoding difference in
the contact merge entry.

Use `--contact-order "$BUILD/contact-order/generated/contact_order.cuh"`
with the matching deterministic deployment report to include these
entries in the combined replay. Set `WARP_CACHE_PATH="$BUILD/candidate-cache"`
to a fresh directory for that replay and write the paired DOT graphs
with `--graph-directory "$BUILD/candidate-graphs"`. Compare the launched
entries against the pinned reference cubins using the Warp cache directory
reported at replay startup.

```sh
python "$B/compare_cuda_assembly.py" "$BUILD/deterministic-320/collision.json" "$CANDIDATE_WARP_CACHE" \
  --graphs "$BUILD/candidate-graphs" --scene collision --entry-and-calls \
  --entry-prefix _contact_place_ --entry-prefix _contact_unsorted_ \
  --entry-prefix _rank__ --entry-prefix _merge__
```

Add `--emit-primary` to the direct replay to generate and check the
constraint key producer. Its Modelica operations handle buffer overflow,
pyramidal contact width, and offsets within equality groups. The target's
`integer_deployment = "word"` selects signed 32-bit arithmetic after Solve
proves that every intermediate fits the input domains established by the
launch adapter. The arithmetic retains Modelica Integer semantics. The
parity replay checks both the row-capacity and sparse-capacity overflow paths.

Use `--constraint-primary "$BUILD/contact-order/primary/generated/constraint_order.cuh"`
with `--contact-order` in the combined replay, and include
`--entry-prefix _constraint_primary_` in the assembly comparison.

### Live sparse Hessian replay

Rumoca generates the packed inertia entry and friction diagonal arithmetic,
the quadratic group contributions, and the signed incremental updates. The
replay schedules them against the live solver buffers. It retains Warp's
sector ownership, one warp per group or changed row, and the original
deterministic reduction or ordinary atomic add.

| Substitution | Grid at 1,024 worlds | Threads per block |
| --- | ---: | ---: |
| Packed inertia and friction seed | 2,048 | 256 |
| Grouped constraint contribution | 4,352 | 128 |
| Incremental active set update | 2,944 | 256 |

At 16 worlds in deterministic mode, all 4,711,200 checked upper entries
matched bit for bit. In one 1,024-world run the 51,118,080 seed entries
matched bitwise. The group and incremental stages had differences from
atomic addition order. All observed differences fit the Float32 rounding
bound computed from the entry's seed and absolute contributions. The
largest absolute differences were 0.0001831 and 0.0003052 respectively.
The combined 16-world rollout retained the original graph control flow
and matched the state and constraint fields in both scenes.

The resident Hessian accumulates one quadratic row at a time using the
Modelica operation in Warp's member order. It matched 91,775,840 upper
matrix entries bit for bit in a 320-world deterministic replay over 24
steps. Across three paired traces the grouped kernel dropped from 165 µs
to 22.3 µs. Warp took 21.3 µs. The earlier exported Hessian preamble
also passed the 16-world deterministic compatibility replay.

```sh
python "$B/live_hessian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/live-hessian" "$REPORT" "$MJCF"
python "$B/live_hessian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/live-hessian" "$REPORT" "$MJCF" \
  --preamble "$BUILD/live-hessian/generated/live_hessian.cuh" --worlds 16 --deterministic
```

Pass `--live-hessian "$BUILD/live-hessian/generated/live_hessian.cuh"` to
the combined rollout to use all three Hessian kernels.

The standalone Newton replay builds the initial upper Hessian from packed
inertia, a sparse Jacobian, and the resident row-state output. The generated
Newton clock consumes this matrix and the resident gradient. The capture
provides the upstream solver inputs and the expected outputs. Its Hessian
is read only by the host-side comparator. The seed assigns eight threads to
each padded matrix row. The grouped kernel assigns a warp to each sparse
group and emits only supported triangular contributions. The existing native
radix, binned reduction, and publication stages apply the records on the same
CUDA stream before the generated search runs. The replay uses the reference
group geometry and deterministic record capacity. It checks the upper
Hessian and the lower-triangle cells cleared by the seed.

This isolated clock diagnostic can need a large per-thread stack. The
CUDA loader reports the entry frame, minimum stack and configured limit
if a cubin exceeds the budget. For that diagnostic alone, extend the
command below with `--cuda-stack-bytes 164704` if the linked
`sonic_newton_search_next_tick` reports 164,704 bytes. Check the size
for your build and available device memory before increasing the limit.
Standalone training uses the cooperative search and needs no such override.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-newton" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" \
  --check --gradient --search --resident-hessian --replay-cubin "$NEWTON_INIT_CUBIN" \
  --radix "$BUILD/radix" --binned "$BUILD/binned" \
  --trace "$COLLISION_TRACE" --trace "$FREE_TRACE"
```

Pass `--reference-hessian-seed "$WARP_SEED_CUBIN"` and
`--reference-hessian-groups "$WARP_GROUPS_CUBIN"` to check the CUDA kernel
argument layouts against the pinned Warp cubins. Select the deterministic
groups entry with 25 parameters, including the three scatter buffers.
The default kernel can have the same symbol with only 19 parameters.
The named-entry audit checks the target and ELF ABI before reporting
the first difference, total differing bytes and, on SM86, the number of
changed 16-byte instruction slots. Counts include an unmatched tail.

Pass `--reference-setup "$WARP_INIT_DOF_CUBIN" "$WARP_SOLVER_CUBIN" "$WARP_INIT_GRADIENT_CUBIN"`
to audit the four generated sparse setup kernels. The solver cubin supplies
both status initialization and empty-world retirement. The comparison
executes a separate mixed batch with zero, one and two rows, repeats the
retirement pass and checks the remaining count, masks, acceleration,
constraint and gradient buffers against Warp. Standalone rollouts compile
the Modelica setup even when reusing a stage archive. They do not load
the three reference cubins.

Add `--reference-initial-products "$WARP_INERTIA_SCALE_CUBIN" "$WARP_INITIAL_JACOBIAN_CUBIN" "$WARP_INITIAL_ROWS_CUBIN"`
with `--reference-setup` and `--reference-row-update` to check inertia
scaling, the initial Jacobian residual and the first constraint evaluation.
Use the Jacobian variant that subtracts the reference acceleration and
the untracked 33-argument deterministic constraint kernel. Tracked updates
can have the same symbol with a different parameter layout. The replay
launches independent graphs with the same acceleration and checks both
the active values and the untouched padding. Supplying the setup and
row-update references also checks Warp's row counter reset.

Pass `--reference-ray "$WARP_MASS_RAY_CUBIN" "$WARP_JACOBIAN_RAY_CUBIN"`
with `--resident-hessian` to extend the device graph through `M * search`
and `J * search`. Both generated kernels read the device search vector.
The two pinned reference kernels run in a separate comparison graph with
the same vector, topology, and launch sizes. The replay also checks the
search vector against the archive and verifies that inactive Jacobian rows
retain their sentinel values.

Add `--reference-line-search "$WARP_LINE_CUBIN"` to replay the first Newton
line search. The generated line search uses the device search vector,
decrement, mass and Jacobian ray products, and initial acceleration and
residual buffers. A device kernel computes the inertia scale by summing the
packed diagonal in DOF order. The pinned reference line search runs afterward
in a separate graph with independent output buffers. The replay checks all
seven output fields and the launch parameter layout. The comparison uses 32
threads and 80 bytes of dynamic shared memory per world.

Add `--reference-row-update "$WARP_ROW_UPDATE_CUBIN"` with the pinned ordinary
tracked constraint kernel to verify the next device stage. It takes the
line-search residual and exhaustion flag along with the previous constraint
state. The replay checks the updated force and state, both transition counts,
and changed row IDs. Reservation order can vary across CUDA lanes, so the
comparison sorts the active changed row IDs for each world. Each graph
resets its own counters and retains sentinels beyond the active rows.

To check the actual publication order, build `librumoca_counter.so` with
`cargo xtask verify cuda-counter` as described below. Pass
`--row-counter "$BUILD/counter"` with the 34-argument deterministic
`--reference-row-update` cubin. The ordinary and deterministic Warp
kernels share a symbol. The ordinary kernel only takes 25 arguments.
The verifier checks the parameter layout before launching either version.
Both deterministic kernels record per-thread reservations, sort and scan
them on the GPU, then replay to publish the row IDs. The verifier checks
the resulting order directly, including uniqueness and untouched padding.

The same flag works with `--standalone-rollout` and forces a fresh row
kernel build even when other stages come from `--replay-stages`. Each
Newton iteration completes both passes before the Hessian and gradient
branches start. Both branches finish before the search direction solve.
Check counter faults after synchronization. Run the atomic comparison
separately so its timing keeps the original single-pass row kernel.

Add `--post-line-gradient` when capturing the deterministic traces and
`--reference-gradient-update "$WARP_GRADIENT_RESET_CUBIN"` when running the
standalone replay. The capture records the first post-line update before
the next Cholesky solve. The generated graph reuses the direction when the
constraint regions stay unchanged. It otherwise rebuilds the force,
gradient, and squared norm from the live device buffers. The verifier
checks both paths, the search reuse flag, and the reset kernel launch ABI.

Add `--reference-hessian-update "$WARP_HESSIAN_UPDATE_CUBIN"` to check the
first incremental Hessian against the same deterministic trace. The
reference cubin must be the deterministic sparse update. The replay
applies signed sparse row contributions to a copy of the live initial
Hessian and checks the published matrix and quadratic change counters
before the next factorization.

Add `--second-search` to run the generated blocked Newton clock after
incremental publication. The checkpoint compares the factor, direction,
squared direction, and decrement. It verifies that worlds with unchanged
constraint regions keep their previous direction and bypass the clock.
When a collision capture also includes later cached-factor cases, the
verifier replays those cases through the same generated entry.

Add `--reference-convergence "$WARP_DONE_CUBIN" "$WARP_RECOVERY_CUBIN"`
to verify the first convergence boundary and recovered generalized force.
Use traces captured with `--post-line-gradient`. The verifier compares
the done mask, iteration counters, overflow, and remaining-world count.
It also checks final acceleration and force for the worlds that finish
at this boundary. A separate 24-world probe runs both force kernels on
private buffers. Even worlds have no rows and must return positive zero
despite NaN scratch inputs. Odd worlds exercise cancellation where a
separately rounded product would erase the signed residual. The probe
checks every bit against both the reference kernel and the analytic result.

The optional `--replay-search-build "$BUILD/search"`
reuses the clock cubin and generated layout from a previous verification.
Both `--reference-cooperative-search` and `--standalone-rollout` ignore
this option. They require `cooperative_search.cubin` and skip the clock
build, layout and scratch buffers. If a stage archive lacks this kernel,
rerun in a fresh directory without `--replay-stages`.

Add `--full-solve` with `--reference-convergence` to replay through
retirement of every world. Continuing iterations use the generated
kernels and carry the search, Hessian, constraint state, and done mask
in device buffers. A CUDA graph while node reads the remaining-world
count on the device and runs recovery after the loop exits. The
verifier times one continuation and recovery with CUDA events. It
compares final acceleration, generalized constraint force, iteration
counts, mass–acceleration product, and active row force and state to the
saved Warp results.

#### Resident dynamics through Euler

Capture with `warp_newton.py --deterministic --post-line-gradient --euler`
and add `--euler-build "$FREE_PREFIX_BUILD" --euler-inertia "$INERTIA_BUILD/inertia_abi.cubin"`
to the complete native Newton verification. These builds come from
`cargo xtask verify cuda-sonic-free-prefix` and `cargo xtask verify cuda-sonic-inertia`.
The conditional Newton graph
continues from its final device buffers into the damping-adjusted inertia
solve and Euler update. It checks the damped inertia, integration
acceleration, positions, velocities, simulation time, overflow flags, and
Newton warm start. Each scene starts from its 24 captured Newton systems.
With the generated pinned-ABI inertia cubin, both scenes matched all
21,768 Euler output values per scene bit for bit.

Add `--live-actuation` to derive the transmission, motor efforts, smooth
force, and smooth acceleration on the GPU before Newton initialization.
Add `--live-dynamics` to also derive the body frames, packed mass matrix,
and bias and passive forces from the device pose. The mass buffer feeds
the initial inertia solve, Newton iterations, and Euler damping. The
Euler tail updates the same pose and warm-start buffers that the graph
reads during setup. For the collision fixture, capture with
`--motor-seed 157` to exercise nonzero motor commands.

Each replay compares the generated dynamics, forces, solver state, and
accepted Euler state with the captured values. The fixture supplies applied
forces, motor commands, and sparse constraint rows. The 24 snapshots per
scene are independent initial states for this check.

#### Resident rigid contact rows

Add `--contact-rows` to the Euler reference capture and `--live-contact-rows`
to the native Newton verification. The native graph recomputes the contact
row velocities from the sparse coefficients and live generalized velocity.
Eight lanes per contact accumulate Binary32 partials with the generated
fused operation. The native radix and binned reduction publish their sums
before the generated row update in the same CUDA graph. The resulting
diagonal, reference acceleration, friction loss, and row type feed Newton
initialization, Hessian assembly, line search, and subsequent row updates.

The seeded collision replay matches eight values for each of 2,196 contact
rows across 24 snapshots, including the reduction result and stored row
properties. The fixture supplies the contact records, sparse Jacobian and
packing, and the equality, friction, and joint-limit row parameters.

#### Resident rigid contact Jacobian

Add `--live-contact-jacobian` to generate the rigid contact coefficients and
column indices from the GPU motion axes and subtree centers. Each group of
eight lanes walks the merged ancestor chains and evaluates the checked
Modelica contact-column operator. The producer fills the sparse buffers used
by both Newton's native row kernels and its pinned 32-bit launch interfaces,
and emits the lane partials for the existing deterministic reduction.

The collision trace checks 26,352 generated coefficients and their column
indices bit for bit. The verifier starts those Jacobian entries with sentinel
values. The reference fixture still provides contact points, frames, shape
pairs, and sparse row allocation.

#### Resident rigid contact allocation

Add `--live-contact-allocation` to use all of the recorded contacts in each
snapshot, including records with no constraint rows. The checked layout
operator derives eligibility and sparse width from the contact and the two
body chains. A device pass then packs the contacts in their recorded order
after the non-contact rows. It writes the row addresses, widths, active
counts, and JTDAJ groups in the layouts consumed by the native Newton stages.
The generated Jacobian and solver use those same buffers.

The seeded collision replay regenerates 2,196 rigid contact rows and their
groups. The free-motion replay keeps the non-contact prefixes and handles
the empty contact set. The fixture supplies sorted contact records and the
equality, friction, and joint-limit rows. The direct pack derives the final
ordered layout without the intermediate reservations and permutation
launches of the Warp graph.

#### Resident collision geometry

Add `--collision` to the reference capture and `--live-collision-geometry`
to the native verifier. Use a free-prefix build with both the geometry-frame
and resident NXN broadphase entries. The candidate graph transforms the
geometry from the live body pose, generates its queue, and evaluates the
plane-capsule endpoints from the queue. The checked Modelica operator uses
explicit fused operations for the capsule endpoints. Generated contact
counts, distances, positions and frames feed the row allocator and Jacobian
on the same device buffers.

The seeded capture checks 866 candidate records and 7,137 geometry values
from 549 plane-capsule contacts. The fixture supplies the ordered contact IDs,
endpoint slots and material properties in this mode.

#### Resident contact publication

Add `--live-contact-publication` to generate the contact order, geometry IDs,
endpoint IDs, flags, dimension, margin, friction, reference and impedance on
the device. The reference capture includes static per-geometry parameters for
the generated material operator. Contact allocation, Jacobian and row
parameter kernels read the published device buffers directly.

The replay specializes for a single floor plane and implicit unsensored
rigid pairs. It visits capsules by geometry ID and applies Warp's position,
distance and endpoint tie-breaks to the two contacts of a pair. Both
endpoints share their frame and material. The contact material equations
are shared with the convex publication replay.

The native verifier matches all 9,882 ordered topology and material words
for the 549 stock contacts. A second capture varies geometry priority,
friction, margin, gap, reference and impedance. Its 538 contacts match all
9,684 topology and material words. Both captures and the contact-disabled
replay match the Newton and Euler outputs across 24 snapshots each.

This graph packs contacts in one pass per world after parallel primitive
evaluation. Warp publishes into an atomic queue and sorts that queue with
a separate schedule. In one RTX 3090 Nsight trace at 24 snapshots, the
per-world publication took 73.7 µs and the preceding candidate evaluation
took 5.9 µs. There were no host-device copies between candidate evaluation
and row sizing. Use `--live-constraint-prefix` for the connect equalities,
friction and joint limits, and `--live-convex-contacts` for mesh narrowphase
and publication. A repeat can reuse the latter build with `--convex-cubin`.
The `--native-rollout` mode adds a carried-state check after the snapshot
audit. The [standalone rollout](#standalone-gpu-training) builds the graph
with no reference kernels.

The `warp_newton.py` capture also accepts the `self-contact` scene with
`--contact-rows --euler --collision`. The seeded trace from that pose
contains 71 plane-capsule, 5 capsule-mesh, and 13 mesh-mesh contacts across
24 snapshots. It exercises the convex producer needed by the native graph.

Add `--reference-gradient-scatter "$WARP_INITIAL_GRADIENT_CUBIN" "$WARP_STABLE_GRADIENT_CUBIN"`
with `--reference-gradient-update` to use Warp's deterministic gradient
deployment. Modelica supplies the gradient and Binary32 square at
each DOF. The continuation sorts and reduces the squared contributions
on the GPU using the standalone radix and binned libraries. The verifier
audits both launch layouts and compares the recorded keys and squared
values against the pinned entries before checking the full solve.

Add `--reference-force-transpose "$WARP_FORCE_SEED_CUBIN" "$WARP_FORCE_BLOCKS_CUBIN"`
with `--reference-gradient-scatter` to use the sparse block transpose.
The pinned 24-world capture uses one 448-thread block and 7,168 bytes
of dynamic shared memory per world. Modelica supplies friction
seeding and the fused row contribution. The replay compares the radix
keys and Binary32 payloads against the pinned transpose before checking
the generalized force and the final solve.

Add `--reference-cooperative-search "$WARP_INITIAL_SEARCH_CUBIN" "$WARP_STABLE_SEARCH_CUBIN"`
with `--full-solve` and `--reference-force-transpose` to run the blocked
Cholesky search inside the resident Newton loop. Rumoca generates the
Binary32 operators from Modelica. The CUDA schedule uses one 32-thread
block and 7,504 bytes of dynamic shared memory per world, with the same
kernel parameter layouts as the pinned Warp entries. The verifier
launches the Warp cubins in separate comparison graphs. It compares
the upper factor, search vector, squared norm, and decrement bitwise
and reports the median of 31 launches after five warmup launches.
The initial factorization, refactorization after a row-state change,
and cached-factor substitution are covered by the collision trace.

Add `--cooperative-search-throughput` to repeat the captured systems
across 8,192 worlds. This times initial factorization, the first
stable search, and cached substitution where the capture supplies
that witness. Setup and output verification are outside the CUDA
event interval. End-to-end training throughput is measured by the
rollout and PPO benchmark.

The collision and free captures matched all 17,555,456 values per
large launch. The initial and stable entries have matching argument
layouts and different instruction sections. Aligned tile loads,
uniform pivot arithmetic, and a transposed tile for backward
substitution preserve the checked Binary32 arithmetic. At 8,192 worlds,
Nsight Compute measured 71.1 million executed warp instructions in
Rumoca's updated initial entry, down from 105.2 million in the earlier
cooperative deployment. Warp executed 67.6 million.

The collision trace on the RTX 3090 gives the following median launch
times in microseconds.

| Search path | Rumoca, 24 worlds | Warp, 24 worlds | Rumoca, 8,192 worlds | Warp, 8,192 worlds |
| --- | ---: | ---: | ---: | ---: |
| Initial | 30.720 | 33.792 | 448.512 | 460.800 |
| First stable search | 31.744 | 33.792 | 344.064 | 350.208 |
| Cached factor | 17.408 | 18.432 | 98.304 | 100.352 |

The cooperative search reduced collision continuation and force recovery
from 260.26 ms with the scalar Modelica clock to 24.49 ms with the same
captured inputs. Reserve these measurements for the solver replay.
Nsight Systems shows that the deterministic Hessian and force scatter's
radix sorting and binned reduction now dominate the replay. The first
collision update emits 15,391 Hessian records into 3,096,576 slots.
Both captured deployments pass the full sentinel-initialized capacity
to radix and reduction. Warp's uncaptured launch can read back the count
and process only the emitted records.

### Newton gradient and convergence replay

The sparse constraint force transpose uses the reference block scan and
one block per world. Rumoca supplies the four-row contraction, gradient
components and norm terms, retained-ray scaling, final force recovery, and
the convergence criteria. The GPU graph still uses the reference control
flow, including the active-world counter and skipped gradient rebuilds.
The 16-world deterministic direct replay checks the buffers during each
active solver iteration. The 1,024-world ordinary replay compares
force scatters and squared gradient norms with rounding bounds for Float32
atomic additions. Scalar gradient components, scaling, force recovery,
iteration counts, and convergence decisions are compared bitwise.

The resident force transpose accumulates each sparse row product in
reference order. Modelica supplies the fused multiply-add, and the
CUDA wrapper reads each member directly before publishing the result
through Warp's atomic add. A deterministic replay at 320 worlds
compared 2,351,855 transpose values bitwise. Across three profiled
collision steps, the iterative transpose node took a median of 265 µs
in Rumoca versus 239 µs in Warp. The previous Rumoca node took 812 µs.

```sh
python "$B/newton_gradient_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-gradient" "$REPORT" "$MJCF"
python "$B/newton_gradient_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-gradient" "$REPORT" "$MJCF" \
  --preamble "$BUILD/newton-gradient/generated/newton_gradient.cuh" --worlds 16 --deterministic
```

Pass `--newton-gradient "$BUILD/newton-gradient/generated/newton_gradient.cuh"`
to include these kernels in the combined rollout.

### Newton initialization replay

The six launches initialize acceleration and solver workspace, compute the
inverse inertia trace, skip worlds without constraint rows, and seed the
generalized force with DOF friction. Rumoca generates the Float32
acceleration selection and the ordered diagonal accumulation and
reciprocal. The launch wrappers use Warp's packed mass row offsets and
integer active-world counter.

```sh
python "$B/newton_init_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-init" "$REPORT" "$MJCF" --worlds 320
```

Pass `--newton-init "$BUILD/newton-init/generated/newton_init.cuh"` to
include the six launches. The 320-world replay compares 49,868,505
published values over 24 steps and probes for empty constraints, signed
zeros, NaNs, and the inertia trace floor. The generated acceleration and
inertia scale entries match Warp's 18 and 34 registers per thread and use
no local memory on sm86. Their binaries differ. The generated inertia
scale uses a comparison and select where Warp uses a floating-point max.

### Newton line search replay

The line search uses one 32-thread block per world, the reference tile
reductions for the objective and three trial points, and the original
bracket and ray update order. The bracket step uses the reference
compiler's contraction. The accepted ray increments round their products
before addition to the live buffers.

All seven output fields matched bitwise in the 16-world deterministic and
1,024-world ordinary replays. One ordinary replay checked 32,963,900
values across 212 active launches and recorded 99,352 accepted bracketed
steps across the worlds. With the line search, Hessian, and gradient
substitutions enabled together, the 16-world CUDA graph matched 948,480
physics state values and 438,402 constraint values across the collision
and free scenes. Solver iteration counts also matched.

The shared Modelica bracket operator evaluates the three trial points
together. At 320 worlds the direct replay retained all seven output
fields bitwise and exercised 31,001 accepted bracketed steps. The
generated entry uses 94 registers and 56 bytes of local memory per
thread on the RTX 3090. The earlier generated entry used 105 registers
and 96 local bytes. Warp uses 104 registers and 8 local bytes.
In three paired collision traces, the seven line search launches fell
from 166 µs to 92.9 µs in Rumoca. Warp took 84.9 µs. Both use the same
launch geometry. The combined graph still calls Warp for stages outside
the substitutions.

```sh
python "$B/line_search_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/line-search" "$REPORT" "$MJCF"
python "$B/line_search_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/line-search" "$REPORT" "$MJCF" \
  --preamble "$BUILD/line-search/generated/line_search.cuh" --worlds 16 --deterministic
```

Pass `--line-search "$BUILD/line-search/generated/line_search.cuh"` to
include this kernel in the combined rollout.

### Center of mass and mass assembly replay

Six native CUDA kernels replace Warp's subtree center calculations,
body inertias, joint motion axes, composite body inertias, and packed
mass assembly. The CUDA schedules consume the resident buffers directly.
They preserve ascending body accumulation and the descending parent walk
that fills each sparse row. The pinned rig shares its spatial properties
and joint armature across worlds and has no actuator armature contribution.
The center of mass kernels accept both Warp's separate frame arrays and
the interleaved frames from the generated kinematics stages.

| Kernel | Blocks at 1,024 worlds | Threads per block | Checked Float32 values |
| --- | ---: | ---: | ---: |
| Subtree centers | 188 | 256 | 3,391,488 |
| World center | 4 | 256 | 73,728 |
| Body inertias | 188 | 256 | 11,550,720 |
| Joint motion axes | 176 | 256 | 8,994,816 |
| Composite inertias | 188 | 256 | 11,550,720 |
| Packed mass rows | 244 | 256 | 16,072,704 |

All values matched bitwise over 24 driven steps. The generated arithmetic
uses the checked Solve typed calls rendered as inline CUDA, with no local
memory for these six entries on the RTX 3090. Register counts still differ
from the pinned binaries. With both substitutions enabled, the captured
16-world graphs matched 2,562,048 state and inertia values and 438,402
constraint values across the free and collision scenes.

```sh
python "$B/center_of_mass_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/centers" "$REPORT" "$MJCF"
python "$B/mass_assembly_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/assembly" "$REPORT" "$MJCF"
```

Add these arguments to the combined rollout to capture the native stages:

```sh
--center-of-mass-cubin "$BUILD/centers/generated/center_of_mass_warp.cubin" \
--mass-assembly-cubin "$BUILD/assembly/generated/mass_assembly_warp.cubin"
```

### Collision broadphase replay

The native CUDA kernel evaluates the pinned robot's 1,799 prefiltered
geometry pairs per world. It uses one thread per world-pair iteration,
the captured grid-stride limit, and the original atomic queue publication.
The Modelica filters implement Warp's plane, bounding sphere, and
six-axis oriented box checks. The capture uses 5,904 blocks of 128
threads at 1,024 worlds. The generated kernel uses 47 registers and
zero bytes of local memory per thread. The Warp capture uses 56 registers
and zero local bytes per thread.

Over 24 driven steps at 1,024 worlds, the replay matched the candidate
multisets for all 44,212,224 pair tests, including 884,383 accepted
records. It also forced a 32-entry capacity and checked the full queue
count, the validity of every written entry, and the untouched element
following the capacity. The combined 16-world CUDA graph matched the
per-step broadphase counts, physics state, and constraints.

```sh
python "$B/broadphase_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/broadphase" "$REPORT" "$MJCF"
```

Pass `--broadphase-cubin "$BUILD/broadphase/generated/broadphase_warp.cubin"`
to the combined rollout.

### Plane-capsule narrowphase replay

The primitive CUDA kernel evaluates the Modelica plane-capsule distances,
points, and shared contact frame. It calls the reference publication
routine with the original endpoint order and preserves the other
primitive implementations. The 1,024-world replay matched 563,838
contact records bit for bit over 24 steps. At that batch size both kernels
launch 384 blocks of 256 threads and use 255 registers per thread.
The CUDA driver reports 808 local bytes per thread for the substitution
and 800 for the reference.

The combined 16-world collision rollout also matched 149,685 sorted
contact fields, including positions, distances, frame components, and
contact identities, before comparing the resulting state and constraints.

```sh
python "$B/plane_capsule_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/plane-capsule" "$REPORT" "$MJCF"
```

Pass `--plane-capsule "$BUILD/plane-capsule/generated/plane_capsule.cuh"`
to the combined rollout.

### Convex support replay

The five CCD CUDA entries use the captured Warp parameter layout, launch
bounds, and grid-stride processing. At 1,024 worlds they each launch 1,312
blocks of 64 threads. Sphere, capsule, box, and mesh support arithmetic is
generated from Modelica in Float32. The CUDA adapter preserves Warp's mesh
vertex search order, four-neighbor traversal, and cached vertex indices.
The support-only build uses the pinned Warp CUDA capture for the GJK
loop, EPA, and manifold construction.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-support" "$REPORT" "$MJCF"
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-audit" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --audit
```

Keep the captured `warp-cache` directory beside `$REPORT`. The replay
checks live contact and CCD scratch counters over 24 steps, then forces overlapping
and separated pairs with each of the five compiled geometry combinations.
The audit compares each generated support point and its indices inside the
same GPU launch. It reports the first differing input for each geometry
type. Pass the ordinary build through
`--convex-support-cubins "$BUILD/convex-support/generated"` to the combined
rollout.

On the RTX 3090, the 1,024-world run matched all 570,968 audited support
queries, including the forced overlaps. The 16-world combined graph
matched bitwise over 24 seeded steps. The initial rotated capsule–mesh
probes exposed arithmetic differences in the GJK simplex update and EPA
support points. Tracing EPA with the same capsule poses and directions
showed that Warp rounds the Y product first in the local direction
transform. The updated Modelica operators match all 175 contact records
from the five forced overlap families. The in-kernel simplex comparison
still reports differences.

The experimental `--simplex` build also substitutes Modelica simplex
weights and witness reconstruction inside GJK. The independent operator
replay compiles Warp and Rumoca into separate CUDA binaries. This matters
because compiling both functions together changed the reference's
floating-point contraction. Traces of the pinned tetrahedron routine
identify different contraction orders for its face projections. The
independent replay matches the weights and reconstructed witnesses of all
1,024 seeded samples and four operands recorded by the collision audit.
In the 16-world collision replay, all 2,053 witness reconstructions match
the in-kernel audit.

Pass `--gjk-direction` to generate the GJK search direction and its
adjusted closest point from Modelica. The captured CUDA still evaluates
support callbacks and runs the GJK loop. A separate CUDA replay compares
the six outputs bitwise against Warp for 4,096 inputs, including discrete
edge and face searches, degenerate simplexes, and the tuning threshold.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-direction" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --gjk-direction
python "$B/convex_gjk_direction_replay.py" "$REPORT" "$BUILD/convex-direction/generated" "$BUILD/direction-compare"
```

`--gjk-loop` uses generated Modelica for the initial search state,
stall and duality-gap tests, cutoff decision, norm tracking, and final
separation and distance. The CUDA adapter supplies the captured
geometry and support callbacks, compacts the simplex, and preserves the
cached indices. The option includes the generated simplex and search
direction operators.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/gjk-loop" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --gjk-loop --epa-affine --epa-face --self-contact
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/gjk-loop-audit" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 64 --deterministic --audit-gjk-loop --epa-affine --epa-face --self-contact
```

The loop audit compares the replacement against the captured GJK loop
using the same support and simplex operators in both paths. It compares
the complete result, including the vertices and cached indices passed
to EPA, and matched all 17,920 GJK calls at 64 worlds. The older in-kernel
simplex audit still reports weight differences. A separately compiled
simplex replay matched all 1,027 cases, including three inputs recorded
by that audit. Replays against unmodified Warp match 5,438 live contacts at
320 worlds with determinism enabled and 17,444 at 1,024 worlds with Warp's
default options. Both match 175 forced-overlap contacts. The combined rollout
also matches with
`--convex-support-cubins "$BUILD/gjk-loop/generated"`. The five generated
CCD entries use 2,496–3,104 bytes of local storage per thread on sm86.
The captured Warp entries use 960–1,584 bytes.

The experimental `--epa-affine` build also replaces the affine coordinates
used by EPA witnesses and triangle intersection. The independent replay
matches all 1,028 sampled affine outputs bit for bit. All 75 affine
coordinate calls match in the five forced overlap families.

`--epa-face` replaces the face's projection, outward orientation, squared
norm, and degeneracy test with generated Modelica. The enclosing CUDA
kernel continues to allocate and update polytope slots. The separate
operator replay matched all 4,096 cases, including degenerate geometry,
faces through the origin, and both outward orientations.

`--epa-loop` generates the expansion direction, bound updates, convergence
decision, face visibility, and admissible-face test from Modelica.
The CUDA adapter updates the packed vertices and faces, uses Warp's
horizon callbacks, and publishes the same overflow flag. The box–box
EPA support search rounds the Y product before contracting X and Z,
which preserves Warp's support vertex selection near a zero component.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-loop" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop
```

The replay compares all scratch slots directly against unmodified Warp
in 75 forced overlaps and 75 forced horizon overflows across the five
geometry pairs. The overflow probe reduces the horizon to two entries
and checks the flags and contact output. Pass `--epa-scratch-reference`
with a matching CCD build that retains the captured EPA loop to isolate
the effects of the expansion change on scratch state.

`--epa-witness` generates rigid witness reconstruction from Modelica,
including the alternate-face ray test and weighted points on both
geometries. The 64-world `--audit-epa-witness` replay matches all 331 live
and forced-overlap witnesses against the captured callback, including 40
that use an alternate face. A separate CUDA replay matches 1,024
polytopes with coplanar, deleted, and behind-the-origin faces.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-witness" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness
python "$B/convex_epa_witness_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/epa-witness/generated" "$BUILD/epa-witness-compare"
```

Use `--convex-support-cubins "$BUILD/epa-witness/generated"` in the combined
rollout.

### EPA initialization

Add `--epa-seed` to generate initialization from GJK segments, triangles,
and tetrahedra. Modelica specifies the centers, support directions,
ordered faces, containment and boundary decisions, and simplex differences
when retrying from a triangle. It also selects the GJK vertices and encodes
the face for contacts that GJK returns directly. The CUDA adapter issues
support queries and writes both geometries' vertices and IDs to the pinned
scratch layout. Use `--ccd-phase` to generate the enclosing phase dispatch.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-seed" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness \
  --manifold-contact --epa-seed
python "$B/convex_epa_seed_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/epa-seed/generated" "$BUILD/epa-seed-compare"
```

All 3,072 directed inputs matched bitwise, with 1,024 per initialization
path. Unit-radius sphere support exposes the generated segment and triangle
directions directly in the scratch comparison. The cases include degenerate
triangles, support points on the seed triangle, simplices that reject the
origin, and seeds that fall back to a face. The replay checks seed status,
counts, centers, face geometry, paired vertices and IDs, fallback triangles,
and the direct GJK face for all four simplex sizes.
At 320 deterministic worlds the collision step also matched 5,438 live
contacts, 175 forced-overlap contacts, 175 contacts with nonzero margins,
and 64 contacts in the six-face box probe. The forced-overlap and horizon
probes matched the corresponding scratch buffers. At 1,024 worlds with
Warp's default settings, 17,446 live contacts matched on frozen inputs.
The seeded 24-step rollouts at 320 worlds matched the physics state,
constraint fields, and sorted contacts bitwise in both scenes. The CUDA
graph launch dimensions and dependency edges also matched.

### CCD phase dispatch

`--ccd-phase` enables the generated GJK and EPA phases. Modelica supplies
the margin and cutoff transitions, the decision to inflate witnesses or
run EPA, and the resulting manifold eligibility. The CUDA adapter runs
the selected stages in Warp's order. Use `--ccd-publish` to generate the
publication path as well.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-phase" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-phase \
  --epa-scratch-reference "$BUILD/epa-seed/generated"
python "$B/convex_ccd_phase_replay.py" "$BUILD/epa-seed/generated" \
  "$BUILD/ccd-phase/generated" "$BUILD/ccd-phase-compare"
```

The synthetic replay isolates phase dispatch from witness inflation in
separate CUDA entries. All 1,024 cases matched the captured dispatch
bitwise, including 276 EPA requests, 305 cutoff returns and 439 shallow
contacts. The 320-world deterministic rollout matched the compared state,
constraints, contacts, launch dimensions, and graph dependencies. With
Warp's default settings, the 1,024-world frozen-input check matched 17,444
live contacts. The forced penetration and overflow probes also matched
the previous generated build's scratch buffers.

### Convex contact publication

`--ccd-publish` generates contact positions, distances, frames, both
paths for selecting friction, and the per-geometry material mix. Modelica
also decides when to publish a contact, whether it is active, and which
dimension and type flags it carries. The CUDA adapter resolves material
array indices, reserves the output slot with Warp's atomic counter, and
stores the contact fields in the original layout.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-publish" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-publish \
  --epa-scratch-reference "$BUILD/ccd-phase/generated"
python "$B/convex_ccd_publication_replay.py" "$BUILD/ccd-phase/generated" \
  "$BUILD/ccd-publish/generated" "$BUILD/ccd-publish-compare"
```

The three independent replays matched 1,024 cases each. The publication
cases exercise excluded pairs, sensor-only contacts, adhesive contacts,
and exhausted output capacity. At 320 deterministic worlds the collision
step matched 5,438 live contacts and the forced overlap, margin, and
overflow probes, including every published field.
The 24-step rollouts at 320 worlds matched all compared state and
constraint data, all 15 published contact fields, and the CUDA launch
dimensions and graph dependencies. With default Warp settings at 1,024
worlds, the frozen-input comparison matched 17,446 live contacts.

### Convex pair evaluation

`--ccd-pair` builds on `--ccd-publish`. It generates the geometry rotation,
pair margin and gap, relative geometry origin, sensor distance cutoff,
and contact separation test from Modelica. In all five captured convex
entries, the second geometry rounds its Z square before using it in the
three rotation diagonals. The CUDA adapter gathers the geometry inputs and
mesh views, calls GJK, reserves an EPA or manifold workspace as needed,
and publishes the reported contacts.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-pair" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-pair \
  --epa-scratch-reference "$BUILD/ccd-publish/generated"
python "$B/convex_ccd_pair_replay.py" "$BUILD/ccd-publish/generated" \
  "$BUILD/ccd-pair/generated" "$BUILD/ccd-pair-margins"
```

The margin replay matched all 1,024 cases bitwise. The zero-capacity
workspace probe matched the request counter and per-world overflow
flags for all five convex shape pairs. The deterministic collision
stage matched 5,438 live contacts at 320 worlds. The combined 24-step
rollouts at 320 worlds matched the physics state, constraints, sorted
contacts, and static CUDA graph deployment. The 1,024-world run with
default Warp settings matched 17,444 frozen-input collision records.

#### CUDA machine-code comparison

```sh
python "$B/compare_cuda_assembly.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/ccd-pair/generated"
```

The comparison needs `readelf` and `nvdisasm` on PATH. It verifies each
captured cubin's digest, compares executable sections byte for byte, and
reports the first differing instruction and static local-memory
instructions. It exits unsuccessfully if any executable section differs.
A fresh compilation of the captured capsule–mesh source with the
pinned Warp toolchain matches its captured cubin's executable sections.
The Modelica-generated convex entries currently differ in all five
comparisons. In capsule–mesh, inlining the GJK phase to match the
reference drops candidate local storage from 7,808 to 5,024 bytes per
thread. The driver reports 1,288 bytes per thread for the stock kernel.

The geometry replay before the GJK inlining change measured median
throughputs of 893 world-steps/s for stock MuJoCo Warp and 871
world-steps/s for the Rumoca substitutions. The three runs used the
deterministic collision physics graph at 320 worlds on an RTX 3090.
One timed run with inlining measured 870 world-steps/s for stock Warp
and 837 for the Rumoca substitutions on that graph.

The CUDA emitter selects the values of small fixed-size aggregates
component by component. For capsule–mesh, this reduced local storage to
4,816 bytes per thread. A frozen-input replay at the first self-contact
step matched 320 contact records bitwise. Over 50 timed launches per
variant, median kernel time was 287 µs before the emitter change,
215 µs after it, and 87 µs for Warp. The regenerated build also passed
the 320-world deterministic and 1,024-world frozen-input comparisons.

An Nsight trace of a paired deterministic physics step with this emitter
measured 0.29 ms in the five Rumoca convex kernels and 0.18 ms in Warp.
Rumoca's blocked Newton initialization and iteration kernels took
10.8 ms combined. Sort and reduction kernels still accounted for most
of the total kernel time in both graphs.

The manifold path now dispatches edge recovery directly to each side.
Clipping writes separate reference and incident witnesses and publishes
them in geometry order after the clip. EPA seeding updates the existing
polytope through the same generated operations. The 320-world replay
matched all 5,438 live contacts and passed the overlap, margin, and
scratch-capacity probes. The 1,024-world frozen-input replay matched
17,446 live contacts with Warp's default determinism settings.

| Convex entry | Stock local bytes/thread | Previous Rumoca | Direct manifold destinations | With direct EPA seeding |
| --- | ---: | ---: | ---: | ---: |
| Sphere–mesh | 960 | 2,896 | 2,896 | 2,624 |
| Capsule–mesh | 1,288 | 4,816 | 3,216 | 2,912 |
| Box–box | 1,288 | 4,768 | 3,376 | 3,088 |
| Box–mesh | 1,416 | 4,896 | 3,408 | 3,136 |
| Mesh–mesh | 1,584 | 4,896 | 3,312 | 3,040 |

On a frozen self-contact step with 320 live capsule–mesh records, the
median of 60 alternating launches per variant was 192 µs before the
two changes, 172 µs with both enabled, and 85 µs for Warp. The launches
used identical inputs and matched the published contacts bitwise. The
generated convex entries still differ from Warp in machine code and
resource use.

Emitting typed assignments for single-element aggregate entries in the
shared CUDA renderer reduced local bytes per thread to 2,624, 2,848,
3,008, 3,088, and 2,976 in the same shape order. The 320-world contact
replay again matched all 5,438 live contacts. On MicroDuck, a 1,024-world
repeat matched 225,491,611 values over 96 physics substeps and retained
the twelve entry machine-code and CUDA driver resource matches.

The triangle simplex projection now selects fixed coordinate pairs and
visits the three edges in Warp's order. The isolated simplex, witness,
and affine replay matched 1,027 cases, including three recorded inputs.
The 320-world replay matched all 5,438 live contacts and the five
overlap families. The capsule–mesh entry dropped from 41,525 to 27,675
static instructions. Its local stores increased from 3,187 to 3,342
and local storage increased from 2,848 to 2,880 bytes per thread.
On the 320-contact frozen launch the median over 60 paired samples
was 179.2 µs before the triangle change, 165.9 µs after it, and 85.0 µs
for Warp. In the five controlled probes, 16 worlds in the 320-world
launch had forced overlaps. Those launches each ran 3–8% slower than
the preceding Rumoca build. With only the edge search changed, the
live capsule–mesh launch took 163.8 µs versus 173.1 µs before that
change, and the controlled overlap took 565.2 µs versus 535.6 µs.
Changing only the coordinate selection took 174.1 versus 169.0 µs
for the live launch and 539.6 versus 535.6 µs for the overlap.

With both changes, the 320-world, 24-step rollout matched 48,998,424
physics values, 2,945,328 constraint fields, and 1,117,038 sorted
contact fields. Two paired PPO runs matched actor and critic weights
after 5,120 policy transitions per engine per run. Median throughput
was 202.11 transitions/s for the Rumoca substitutions and 202.17
for Warp.

A segment projection trial carried the selected axis and signed
component difference through two fixed comparisons in Warp's order.
It matched the 1,027 simplex cases and both frozen contact outputs.
The 60-sample median live time rose from 160.8 to 214.0 µs, and the
controlled overlap rose from 564.3 to 571.4 µs. The measured build
retains the segment projection loop.

Nsight Compute counters below cover one frozen capsule–mesh launch
per variant on the RTX 3090, with 480 blocks of 64 threads. The live
launch made 320 contacts. The controlled launch made 30 contacts in
16 active worlds within the same 320-world grid. The table reports
executed warp instructions and local-memory sectors. Timings above
come from the separate alternating launch experiment.

| Variant | Live instructions | Live local load sectors | Live local store sectors | Overlap instructions | Overlap local load sectors | Overlap local store sectors |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Warp | 4,932,990 | 247,793 | 344,389 | 234,346 | 3,468 | 9,827 |
| Before fixed triangle branches | 6,398,484 | 509,057 | 1,764,241 | 230,225 | 4,179 | 14,966 |
| Fixed triangle branches | 6,078,933 | 441,405 | 1,678,686 | 237,646 | 8,483 | 30,526 |
| Fixed triangle branches with reused pair geometry | 5,436,078 | 270,951 | 1,290,124 | 228,929 | 3,110 | 13,559 |
| Geometry constructed after rotation | 5,474,874 | 318,581 | 654,710 | 227,701 | 3,384 | 12,103 |

Instruction-level source attribution assigned 617,211 theoretical
local-store sectors to geometry setup and 936,900 to the evaluator
call in the live fixed-triangle launch. The corresponding stock Warp
counts were 6,160 and 265,971. Adding CUDA line information to the
separate disassembly builds preserved the executable bytes on both sides.

The pair evaluator now keeps one private geometry value for each side
through GJK. EPA and manifold recovery read the geometry GJK updated.
The isolated phase replay matched all 1,024 cases. The 320-world
deterministic and 1,024-world default-configured frozen replays
matched 5,438 and 17,446 live contacts respectively. Local bytes per
thread fell from 2,624, 2,880, 2,864, 2,976, and 2,992 to 1,984,
2,224, 2,336, 2,400, and 2,320 in the shape order above. All five
convex entries still differ from Warp in machine code.

The live capsule–mesh launch took 122.9 µs after geometry reuse,
170.0 µs in the pushed build before the triangle rewrite, and
82.9 µs in Warp. All five controlled overlap launches became faster
than the pushed build. Capsule–mesh took 521.2 µs versus 528.4 µs
before the triangle rewrite and 507.9 µs in Warp. Each median uses
60 alternating launches per variant.

The combined 320-world rollout again matched 48,998,424 physics values,
2,945,328 constraint fields, and 1,117,038 sorted contact fields across
24 steps. Both captures had 361 kernel nodes and 754 dependency edges.
In two paired PPO runs of 5,120 transitions per engine, the median was
206.00 transitions/s with the Rumoca substitutions and 203.11 with
Warp. Final actor and critic weights matched bitwise in both pairs.
Some stages in the substituted graph still run Warp kernels.

Constructing the geometry record after the generated Modelica rotation
reduced capsule–mesh local storage from 2,224 to 1,792 bytes per thread.
Warp uses 1,288 bytes. Live local-store traffic fell by 49%. Source
attribution on the new entry counted 16,146 theoretical local-store
sectors at pair setup and 559,015 at the evaluator call. The line-info
build preserved the entry's executable bytes. A diagnostic that also
substituted the captured Warp rotation changed all 320 live contact
distances by two FP32 ULPs, so the measured build keeps the Modelica
rotation.

In the 60-sample alternating launch comparison, the live capsule–mesh
median was 97.3 µs, down from 122.9 µs with geometry reuse alone. Warp
took 80.9 µs in the same comparison. Across the five controlled overlap
launches, medians moved by at most 1.0% from the geometry reuse build.
The five generated entries still differ from Warp in machine code.

The new build matched all 5,438 and 17,444 live contacts in the
320-world deterministic and 1,024-world default frozen fixtures,
respectively. The 24-step rollout matched the same physics, constraint
and sorted contact fields as the geometry reuse build. Each CUDA
graph still had 361 kernel nodes and 754 dependency edges. The
median of two paired 5,120-transition PPO runs was 205.76 transitions/s
with Rumoca substitutions and 205.52 with Warp. Both pairs matched
the final actor and critic weights bitwise.

Using the private GJK result's simplex fields as loop storage removed
the final copies of the three vertex arrays and two index arrays. The
cutoff exit still publishes an empty simplex. Local allocation across
the five entries changed from 1,520, 1,792, 1,840, 1,936, and 1,888 to
1,456, 1,728, 1,840, 1,920, and 1,840 bytes per thread in the shape
order above. In the live capsule–mesh profile, executed warp
instructions fell from 5,474,874 to 5,339,663. Local load sectors fell
from 318,581 to 305,722 and local store sectors rose from 654,710 to
664,122. The separate 60-sample alternating comparison measured
88.1 µs for both Rumoca builds and 77.8 µs for Warp. All five
controlled overlap medians moved by less than 0.5%.

Giving GJK the caller's EPA seed as its direct destination increased
capsule–mesh local allocation to 3,632 bytes per thread. Calling
the generated triangle operator separately from the variable-arity
simplex operator used 3,824 bytes and raised the live median to
123.4 µs in a comparison where the geometry construction build
measured 92.2 µs. The replayed contact fields matched in both
experiments. The benchmark uses the private GJK result and the
variable-arity simplex operator.

The private-result build matched 5,438 and 17,444 live contacts in
the frozen 320- and 1,024-world fixtures. The 1,024-case phase
replay also matched the complete EPA seed, including all simplex
vertices and indices. The 320-world rollout
matched the prior physics, constraint, and sorted contact fields.
Its CUDA graph matched Warp's 361 kernel launch triples and 754
dependency edges. Two paired 5,120-transition PPO runs measured
median throughput of 205.52 transitions/s with Rumoca substitutions
and 206.09 with Warp, with bitwise-identical final actor and critic
weights. All five convex entries still differ in machine code.

The typed-call renderer now passes a null assertion observer through
nested calls when the parent has none. The generated checks still
return their failure statuses. A CUDA probe exercised successful and
failed calls with and without an observer and confirmed that failed
calls left the result field untouched. All 102 typed-call tests
passed, including the 12 assertion-carrier tests.

In the production build, the 60-sample live capsule–mesh median fell
from 96.3 to 94.2 µs, with Warp at 85.0 µs in the same comparison.
Across all five controlled overlap launches the medians changed by
less than 1%. Capsule–mesh local allocation fell from 1,728 to 1,712
bytes per thread. Mesh–mesh local allocation rose from 1,840 to
1,872 bytes. The live Nsight profile counted 5,273,763 executed
warp instructions, 276,112 local load sectors, and 636,086 local
store sectors. All three regenerated MicroDuck Euler and contact
ordering headers were byte-identical to the previous build.

The regenerated AgiBot branch kinematics matched 4,554,240 values
bitwise in its independent replay. With both affected stages rebuilt,
the 320-world combined rollout and final PPO weights remained
bitwise-identical. Two paired PPO runs of 5,120 transitions per engine
measured median throughput of 205.75 transitions/s with Rumoca
substitutions and 205.03 with Warp. The captures matched all 361
kernel launch triples and 754 dependency edges. The substituted graph
still includes 180 native CUB kernel nodes. All five convex entries
still differ from Warp in machine code.

Expanding all four tetrahedron faces into explicit Modelica branches
increased the live launch from 91.1 to 128.0 µs in a separate
comparison. Restricting the change to gathers or publication kept
the result within roughly 1 µs of the control. Leaving the
generated simplex-weight call out of line also slowed the live
launch. The checked variable-arity simplex equations remain in
the measured build.

### Deterministic scatter publication

The publication uses three checked Modelica operators. They form the
anchor differences and carry units in Binary32, sum the terms in
Warp's Binary64 order, and add the rounded Binary32 result to the
destination. The Binary64 profile admits explicit fused multiply-add
through the target's declared C operation capability. The adapter
widens and narrows the boundary values and uses the captured
accumulator layout, destination indices, and launch dimensions.

Build the CUDA module with [the standalone binned scatter command](#standalone-binned-force-scatter).
Pass `--binned-apply-cubin "$BUILD/binned/binned_apply.cubin"`
to `inertia_rollout.py` with the deterministic deployment and the
same AgiBot stage arguments. It replaces the scalar and component
publication entries in the main graph and conditional bodies before
instantiation. Warp still provides the preceding sort, reduction,
and accumulator buffers.

The isolated native-graph replay matched all 15,000 outputs bitwise
across scalar, three-component, and six-component buffers, including
subnormals, signed zeros, infinities, and NaNs. The same captured
block size of 256 ran both variants. CUDA 13.4.92 produced 2,432-byte
sm86 executable sections for both generated entries. Warp's scalar
and component sections were 5,632 and 5,760 bytes. The generated
entries use 26 and 23 registers per thread, respectively, with zero
local bytes. Machine code still differs.

Three runs each alternated 60 timed launches per variant on frozen
buffers from 128,000 records and 21,600 destinations. The median of
the three run medians was 8.69 µs for the scalar launch, 9.01 µs for
the last launch of the three-component case, and 8.19 µs for the last
launch of the six-component case. Warp measured 8.19 µs in each case.
On the same frozen scalar workload, Nsight Compute counted 12,132
executed FP64 warp instructions with mixed-precision reconstruction,
22,242 with the previous all-Binary64 reconstruction, and 10,784
with Warp. All three had zero local store sectors.

The AgiBot capture replaced nine scalar and twelve component
publication nodes, including three scalar nodes inside the
conditional solver graph. Launch geometry and all 754 dependency
edges matched the stock graph. The 320-world, 24-step rollout
matched 48,998,424 physics values, 2,945,328 constraint fields, and
1,117,038 sorted contact fields bitwise. Two paired PPO runs of
5,120 transitions per engine measured medians of 206.01
transitions/s with Rumoca substitutions and 205.26 with Warp.
The final actor and critic weights matched bitwise in both pairs.
The isolated graph replay measured 905.50 and 905.91 world-steps/s,
respectively. The graph still has 21 native CUB binned initialization
launches and 21 native binned reduce-by-key launches, both at 128
threads per block.

### Deterministic reduce-by-key arithmetic

The following measurements used the initial comparison build, which
substituted Modelica's Binary32 deposit and merge owners into the pinned Warp
translation unit. The Rust build now emits both scalar and component
modules independently using CUDA 13.4.92 and CCCL 3.4.3. See
[the standalone build and robot verification](#standalone-binned-force-scatter).

Record indexing, prefix accumulation, counter range checks, counter
subtraction, and replay comparison use generated Integer arithmetic.
The Modelica destination projection removes the low-word remainder
before division. Solve proves that this equals signed floor division
by `2^32`, allowing the word deployment to select a single high-word
projection while keeping Integer inputs and outputs unchanged.
The CUDA target uses the pinned CUB scheduling templates and emits the
conditional diagnostic call.

The isolated replay compared 47,382 fields bitwise, including all
destination values and the keys and six Binary32 accumulator words
in the last reduction of each scalar or component graph. A direct
native-buffer probe also checked 524,288 deposits and 262,144 merges
over finite, subnormal, and nonfinite inputs. The probe checked the
accumulator words before final rounding.

Recompiling Warp's unchanged source with the pinned compiler and
CCCL headers reproduced both captured reduce-by-key text sections
byte for byte. The stock sections were 455,424 bytes for scalar
inputs and 455,936 bytes for components. Inlining the generated arithmetic
made those sections 832,128 and 832,640 bytes. Keeping the merge as
a device call that takes accumulator values reduced the sections to
100,992 and 101,504 bytes, plus the separate merge routines.
This used 108 registers per thread, down from 128 with inlining.
Stock Warp used 80. A lower register cap increased spilling, and
keeping the device call by reference used 440 local bytes per thread
in the scalar screen. The by-value call used 24.
The current normalization owner moves the two high significand
digits into each carry using the Binary32 encoding. It replaces a
floating-point division and Integer conversion for each digit.
The byte comparison resolves full function names through ELF
symbols because CUDA truncates the CUB section names.

```sh
python "$B/compare_cuda_assembly.py" "$WARP_NATIVE_CUBIN" "$BUILD/binned-reduce/deterministic.cubin" \
  --warp-entry "$WARP_ENTRY" --rumoca-entry "$RUMOCA_ENTRY" --entry-and-calls
```

Use the full names from `readelf -Ws` for each binned scalar and
component entry. The check reports the first code difference and
fails when an entry or resolved device call differs.
For replay validation, use `--entry-code` and check the indirect
`vprintf` relocation in `.rel.nv.constant4` at offset `0x200`
with `readelf -Wr`.

In the 320-world collision workload, 21 reduce-by-key launches
and 21 publication launches used generated arithmetic. Four scatter
record-index launches, two counter prefix scans, and two each of
counter state construction, prefix scatter, counter writeback, and
replay validation used the generated Integer owners. The six distinct
counter entries had identical sm86 instruction bytes. The validation
kernel's indirect diagnostic call loaded the same `vprintf` binding
from constant storage. All 361 kernel launch descriptors and 754
dependency edges matched. Over 24 steps
the run matched all 48,998,424 checked physics values,
2,945,328 constraint fields, and 1,117,038 sorted contact fields
bitwise. Both paired PPO runs matched actor and critic weights.
Median throughput was 209.35 transitions/s with the generated
stages and 204.42 with stock Warp over two paired runs.
An Nsight Systems trace of physics step five recorded 39 binned
reduce-by-key invocations per engine, including solver-loop repeats.
With Binary32 encoding normalization, the 39 generated launches
totaled 193.34 ms and the matched Warp launches totaled 199.66 ms.
Arithmetic normalization took 350.47 ms when inlined and 281.66 ms
with a by-value call. The scalar and component
reduce-by-key entries still differ from stock Warp at the instruction
level.

### Standalone scatter radix sort

`RadixSortParity.mo` defines a stable, eight-pass permutation of signed
64-bit scatter keys. The CUDA target emits the checked digit body using
the unsigned word and contiguous mask supplied by the pinned radix
deployment. The CUDA library uses CCCL for tiling, scanning and
scattering. The build and replay use Rust and the native CUDA runtime.

```sh
cargo xtask verify cuda-radix "$RUMOCA" "$MSL_ROOT" "$BUILD/radix" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" --check
```

`CCCL_INCLUDE` contains `cub/` from CCCL 3.4.3. Use NVCC 13.4.92 and
point `CUDA_LIB` at the CUDA runtime library directory. The command emits
`librumoca_radix.so`, its API header and `radix_sort.cubin`. The replay
checks both payload types with repeated keys, signed extremes, and exact
payload bits. It also runs the generated Modelica permutation and emits
`radix_graph.dot` for the native CUDA graph. The shared library and
replay run independently of Warp.

To compare against the Warp reference, extract the sm86 image from the
shared library with `cuobjdump -xelf all`. Compare each radix entry and
its resolved calls using `compare_cuda_assembly.py --entry-and-calls`.
The two signed-key specializations use Integer index and Binary32 payloads.

### Standalone counter prefixes and writeback

`WarpScatterIntegers.mo` defines thread indexing, destination decoding,
counter arithmetic and a sequential reference for exclusive prefixes and
final totals. The Rust probe captures record index initialization, the
standalone signed radix sort, counter preparation, CCCL inclusive scan,
prefix publication, writeback and replay validation in one CUDA graph.

```sh
cargo xtask verify cuda-counter "$RUMOCA" "$MSL_ROOT" "$BUILD/counter" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" \
  --check --radix "$BUILD/radix"
```

The build emits `librumoca_counter.so`, its API header and `counter.cubin`.
The check runs the generated Modelica reference for 16 records and tests
native replay for 16 and 65,539 records, including signed extremes,
out-of-range destinations and replay divergence. It saves
`counter_graph.dot`. The probe uses the independently built radix library
and links to the CUDA runtime.

On the RTX 3090, six counter and scan entry sections in the embedded cubin
matched the pinned Warp reference byte for byte. The validation entry
differed in three bytes that select constant-storage addresses. The
relocations resolved to the same `vprintf` call and diagnostic string.

The same module supplies aligned Integer32 and Integer64 fills and the
strided Integer32 scan used by contact and constraint preparation. The
Modelica target supplies the index, stride, and addition expressions.
The Rust check covers fill boundaries, inclusive and exclusive scans,
and untouched lanes in a strided output. The five new entry sections
in the loaded image match the pinned Warp machine code byte for byte.

### Standalone binned force scatter

The Rust build compiles Modelica owners for Binary32 deposits, bin merges,
carry handling, Binary64 reconstruction and Binary32 publication. CUB
reduces adjacent records with the same destination after sorting. The Rust
replay captures the generated radix sort, reduction and publication in one
CUDA graph. Component scatter sorts record indices once and uses the same
order for each component.

```sh
cargo xtask verify cuda-binned "$RUMOCA" "$MSL_ROOT" "$BUILD/binned" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" \
  --check --radix "$BUILD/radix" --counter "$BUILD/counter"
```

This command emits `binned_reduce.cubin`, `binned_apply.cubin`, and their
CUDA shared libraries. The Rust probe checks one, three and six components,
for 16 and 65,539 input records, and saves `binned_graph.dot`.

Add `--aligned-bins` to generate the fixed-offset Modelica reduction.
It computes three consecutive carry units from the first exponent.
Each normalized primary lies between six and seven units, excluding
seven. A merge can therefore add at most one carry. Comparisons with
the exact anchors replace conversions between integer and real bit
patterns during normalization. The rounding and publication owners
remain shared with the original `WarpBinnedReduce` path. Rebuild any
gradient or walking cubin that embeds the headers after changing this
option. Replaying the old cubin keeps the old operators.

Pass `--reference-warp "$WARP_LIBRARY"` with the Warp 1.20.1 native shared
library to compare the same inputs through its CUDA ABI. The reference
comparison adds a mixed-magnitude fixture with signed zero, subnormals,
infinities and NaNs. Cancellation tests span every finite exponent, both
signs and offsets of zero through three bins. The comparison saves
`binned_reference_graph.dot` and checks 31,320 Binary32 destinations
bitwise, including 16,320 cancellation cases. Both the build and the
comparison run without Python. The candidate libraries link against CUDA
and can be used independently of the reference shared library. For the
65,539-record six-component case, the captured graphs matched 29 kernel
launches, 10 buffer operations and 38 dependency edges after normalizing
kernel names. Reduction and publication instruction bytes still differ
from Warp's.

The same build emits `librumoca_scatter_graph.so`. In the robot reference
harness, the Rust library binds the standalone radix, counter, reduction
and publication modules to the captured launches after checking each
kernel argument's count, offset and size. It keeps the captured launch
dimensions, buffers and graph dependencies. To exercise these modules on
the AgiBot collision rollout or the MicroDuck walking and PPO checks, add
the following options to the pinned reference command.

```sh
--native-scatter "$BUILD/binned/librumoca_scatter_graph.so" \
--scatter-radix-cubin "$BUILD/radix/radix_sort.cubin" \
--scatter-counter-cubin "$BUILD/counter/counter.cubin" \
--binned-reduce-cubin "$BUILD/binned/binned_reduce.cubin" \
--binned-apply-cubin "$BUILD/binned/binned_apply.cubin"
```

The robot harnesses still capture the surrounding physics graph with
MuJoCo Warp. This verifies the independent scatter modules on actual
robot data while the remaining physics stages are migrated.

On the RTX 3090, an AgiBot collision replay with 320 worlds and 24 physics
steps matched 48,998,424 state values, 2,945,328 constraint fields and
1,117,038 sorted contact fields bitwise. The Rust binder replaced 130
radix launches and 21 each of reduction initialization, reduction and
publication. The complete graph matched all 361 kernel launch
descriptors and 754 dependency edges. Both paired PPO runs matched the
actor and critic weights bitwise.

### Contact manifold clipping

`--manifold-clip` generates FP32 clipping planes, edge intersections, margin
tests, witness projection, and quadrilateral area from Modelica. The CUDA
adapter preserves Warp's clipping and reduction order. It uses captured CUDA
for contact feature selection, face retrieval, normal alignment, and final
manifold margin adjustment.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/manifold-clip" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness --manifold-clip
python "$B/convex_polygon_clip_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/manifold-clip/generated" "$BUILD/manifold-clip-compare"
```

On the RTX 3090, all 1,024 independent polygons and segments matched Warp
bitwise across the contact count, witnesses, signed distances, clipping
planes, and both scratch polygon buffers. The AgiBot stage replay matched
all 5,438 live contacts at 320 deterministic worlds and 17,444 live contacts
at 1,024 worlds on frozen inputs with default Warp. Each run also matched 175
forced-overlap contacts, all 80 probed manifold scratch slots, and 75 EPA
horizon overflows.

With `--convex-support-cubins "$BUILD/manifold-clip/generated"`, seeded motor
rollouts at 320 worlds and seeded push rollouts at 64 worlds matched the
physics state, constraints, and sorted contacts bitwise for 24 steps. The
captured CUDA graph topology, kernel grid and block dimensions, and shared
memory sizes matched the corresponding Warp graphs.

`--manifold-features` also generates the feature dimension and vertex
ordering decision, the opposing-face tolerance, and the perpendicular
edge test. The CUDA adapter preserves candidate traversal and first-match
ordering. Use this option in place of `--manifold-clip` in the build command
above. The independent replay checks feature IDs, selected face and edge
indices, and the reordered vertices in the same 1,024 cases, including
repeated vertices, threshold ties, and empty candidate lists. All outputs
matched bitwise. The 320-world and 1,024-world stage replays, 320-world motor
rollout, and 64-world push rollout matched the same contact, constraint,
state, and launch checks as the clipping build. The five CCD kernels use
2,528–3,296 bytes of local memory per thread, compared with 960–1,584 for
Warp. Generation of candidate normals, face reconstruction, and the final
adjustment for uninflated margins still use captured CUDA.

`--manifold-faces` adds Modelica box and mesh face reconstruction and the
final correction for uninflated margins. The CUDA adapter retains Warp's
reverse mesh polygon traversal and writes vertices in the original order.
The independent replay checks box and mesh face counts, vertices, corrected
witnesses, and signed distances. It includes all six box faces, invalid
box faces, triangle and quadrilateral mesh polygons, and zero or nonzero
margins on either witness. Use this option in place of `--manifold-clip`
in the build command above. The standalone replay matched all 1,024 cases
bitwise. The 320-world and 1,024-world collision replays each matched 175
forced contacts with nonzero margins across all five convex pairs and all
80 probed manifold scratch slots. The 24-step motor and push rollouts
matched state, constraints, contacts, and CUDA launches under the same
320-world and 64-world checks as the clipping build.

The generated box–box face transform rounds the X product for the first
output component and the Y product for the other two. The box–mesh face
transform rounds Y for all three components. These choices follow
instruction traces whose CUDA text sections matched the recorded Warp
binaries byte for byte. A directed replay matched 64 box–box contacts and
the corresponding scratch buffers across all six box faces at 320 worlds.
The `--manifold-faces` build uses captured CUDA for candidate normals.

`--manifold-normals` adds Modelica face-normal rotations, the box normal
fallback, edge endpoint transforms and normalization, and capsule edge
geometry. Warp's candidate enumeration and buffer stores retain their
original order. Box–box reuses rounded products across adjacent corners,
including Z products for the X and Y neighbors. Box–mesh rounds Y before
contracting X and Z in the edge transforms. The standalone replay matched
all 1,024 cases bitwise, including zero-length edges. It selects the
arithmetic order of Warp's standalone callback. The collision replay
checks the arithmetic order of the deployed kernels separately. Use
`--manifold-normals` in place of `--manifold-clip` in the build command above.
On the RTX 3090, the generated build matched all 5,438 live contacts at
320 deterministic worlds and all 17,446 live contacts on frozen inputs
at 1,024 worlds. The forced overlap and nonzero-margin probes matched
their contact payloads and manifold scratch buffers across all five
convex pairs. The 24-step motor and push rollouts and their CUDA graph
comparisons passed at 320 and 64 worlds respectively.

`--manifold-candidates` adds Modelica box vertex and shared-face selection
and CUDA traversal of the mesh vertex-to-polygon tables. The mesh search
keeps the first two matches in Warp's nested loop order, including repeated
polygon IDs. The standalone replay includes reordered and empty incidence
lists, duplicate IDs, and predecessor edges both at and away from polygon
boundaries. All 1,024 cases matched bitwise.

`--manifold-contact` also replaces the manifold contact routine for the
pinned SONIC 089 convex entries. Modelica supplies the edge-trial decisions
and the uninflated margins. The CUDA adapter uses the existing generated
callbacks to select candidates, recover and clip faces, and return
the witnesses or the original EPA contact when no manifold is recovered.
Use this option in place of `--manifold-clip` in the build command above.
The standalone replay matched all 1,024 cases bitwise, including
the edge-trial decisions and the uninflated margins. At 320 deterministic
worlds the stage matched 5,438 live contacts, 175 forced-overlap contacts,
and 175 contacts with nonzero margins. The directed box probe also
matched 64 contacts and the manifold scratch buffers across all six faces.
The ordinary 1,024-world replay matched 17,444 live contacts on identical
collision inputs. The 24-step motor and push rollouts matched the physics
state, constraints, and contacts at 320 and 64 worlds, respectively.
The corresponding CUDA graph dependencies and launch dimensions matched.

Add `--time-graphs` to the combined `inertia_rollout.py` command to time
the physics graphs during the same bitwise comparison. CUDA events measure
steps 5–24 after four warmup steps, with the engine order alternating each
step. Input copies and output checks are outside the timed intervals. For
each engine, divide the number of timed steps times the world count by
the sum of `graph_step_ms` converted to seconds. Start a fresh process for
each repeat to replay the same initial state and seeded inputs.

On an RTX 3090, five fresh runs at 320 deterministic worlds with action
seed 157 produced the following median aggregate world-steps per second.
The collision scene started in the upper-body self-contact pose.

| Scene | Stock MuJoCo Warp | Rumoca substitutions |
| --- | ---: | ---: |
| Contacts disabled | 879 | 850 |
| Floor and self-contact | 873 | 850 |

The median paired throughput difference was 3.15% lower with contacts
disabled and 2.84% lower with contacts enabled. The physics state,
constraint fields, and sorted contacts matched bitwise in all five
runs. The candidate still uses Warp for parts of the physics step. These
measurements cover the deterministic physics graphs. The training
throughput comparison also requires matched observations, rewards, resets,
and policy updates.

A follow-up CUDA trace attributed 96% of summed kernel time to radix sort
and reduce-by-key in the deterministic collision graph on a step with
11,527 contacts. The contacts-disabled trace had a similar share. This
sorting and reduction also runs for joint constraints and loop closures.
With default determinism settings, a separate stock Warp run on the same
320-world seeds and poses measured about 190,000 world-steps/s with
contacts disabled and 171,000 with contacts enabled.

Pass `--self-contact` to start the collision replay or combined rollout
in a pinned upper body pose that exercises live capsule–mesh and
mesh–mesh collisions. In the radius-zero capsule GJK path, Warp uses
different floating-point contraction in the first, third, and fourth
tetrahedron face denominators and in the second numerator of a
three-vertex simplex. The mesh direction transform rounds the Y product
before accumulating X and Z. The generated collision stage matches all
live convex contact records on identical poses at 16, 64, and 256 worlds
with deterministic Warp. At 1,024 worlds with default Warp, the replay
matched all 17,446 live convex contact records and all 175 forced
overlaps in the recorded run. The replay checks identities and full
payloads with independent CCD workspaces.

The combined graph with seeded controls matches the physics state,
constraints, and sorted contact buffers bitwise for 24 steps at 16,
64, 256, and 320 worlds. At 1,024 worlds two stock Warp graphs with the same
start state and controls differ from each other on the first physics
step. Ordering contacts and constraints still leaves differences in
the solver outputs. The fully deterministic Warp graph at 1,024 worlds
exceeds the signed 32-bit array extent when allocating its sort/reduce
workspace. The 384-world capture also reaches this array limit.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-simplex" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --simplex --audit
python "$B/convex_simplex_replay.py" "$REPORT" "$BUILD/convex-simplex/generated" "$BUILD/simplex-operators"
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-epa" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --simplex --epa-affine --audit > "$BUILD/convex-epa.log"
python "$B/convex_simplex_replay.py" "$REPORT" "$BUILD/convex-epa/generated" "$BUILD/epa-operators" \
  --epa-affine --witnesses "$BUILD/convex-epa.log"
python "$B/warp_deployment.py" "$MJCF" collision "$BUILD/deterministic-256" \
  --worlds 256 --deterministic
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/self-contact" \
  "$BUILD/deterministic-256/collision.json" "$MJCF" \
  --worlds 256 --deterministic --simplex --epa-affine --epa-face --gjk-direction --self-contact
python "$B/convex_epa_face_replay.py" "$BUILD/deterministic-256/collision.json" \
  "$BUILD/self-contact/generated" "$BUILD/epa-face-compare"
python "$B/reference.py" "$MJCF" collision gpu \
  --worlds 1024 --self-contact --repeatability default
```

For the combined rollout at the same batch size, pass
`--worlds 256 --self-contact --action-seed 157`, the same deployment
report, and `--convex-support-cubins "$BUILD/self-contact/generated"`.
Pass `--graph-directory "$BUILD/graphs"` to save both CUDA graph topologies
and run `python "$B/compare_cuda_graphs.py" "$BUILD/graphs"` to compare them.
The 320-world graphs with the resident substitutions match in launch
geometry, memory-node parameters, conditional structure, and dependencies. Both engines have 332 static kernel nodes and 620
dependency edges in free motion, and 361 kernel nodes and 754 edges in the
collision graph. The comparison normalizes kernel names and memory
addresses. Individual device resource use and the source of the kernel
bodies vary across the substitutions.

### Resident policy and actuator replay

`cargo xtask verify cuda-policy-actor` builds the hosted policy action and
the SONIC 089 observation and actuator equations from Modelica with the
CUDA 13.4.92 toolchain. The generated TOML gives the Rust graph runner the
checked observation, action, and motor-effort coordinates. With `--check`,
the runner checks the actor against an ordered host calculation and joins
the model refresh, actor, and actuator refresh on one CUDA stream.

The actor reads the batched observations and writes the action slots in
the model's device allocations. The graph carries one shared set of policy
weights across the batch. The replay reads results back after timing and
checks motor effort against a separate host-action control. The graph
measures the velocity-task controller and actuator interface. Rigid-body
integration, SONIC checkpoint inference, and PPO updates are outside this
measurement.

The same build emits `policy_signals_bridge.cubin`. Add
`--policy-bridge "$policy_build"` to `cargo xtask verify
cuda-sonic-free-prefix-replay "$physics_build" "$reference_trace"` to put
the state gather and motor scatter at the front of the native rigid-body
graph. The Rust replay checks gathered state against the pre-step physics
buffers and replaces every mapped control slot with a sentinel before
scattering the archived efforts. It checks all control slots and the
existing Warp stage outputs bitwise after each substep. The replay uses
archived motor efforts and solver inputs, so it verifies the interface
and physics stages on the pinned trajectory.

### Standalone GPU training

This small paired benchmark measures one synchronized collection and
update. By default it runs 24 worlds for six decisions at 50 Hz, four 5 ms physics
ticks per decision and five full-batch PPO epochs. Each arm uses the
same Modelica observation, bounded motor drive, reward, linear actor,
critic and Adam kernels. The command is 0.25 m/s forward. Rust prepares
the initial parameters and Gaussian exploration samples once. Each repeat
starts with the same state, weights, noise and zero optimizer moments.
The last transition ends the horizon. A fall during collection fails the
comparison. The test excludes setup, reset, validation and visualization.

Use fresh output directories and the builds from [direct CUDA](#direct-cuda-force-inertia-and-euler-replay)
and [standalone scatter](#standalone-binned-force-scatter). Set
`WARP_PYTHON` to the interpreter with MuJoCo Warp 4.1.0 and Warp 1.20.1.
Only the stock reference process uses it.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-policy-actor \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/policy" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDART_DIR" --check
paired_args=(
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDART_DIR"
  --check --gradient --search --resident-hessian
  --radix "$BUILD/radix" --binned "$BUILD/binned"
  --euler-build "$FREE_PREFIX_BUILD" --euler-inertia "$INERTIA_BUILD/inertia_abi.cubin"
  --live-actuation --live-dynamics --live-contact-rows --live-contact-jacobian
  --live-contact-allocation --live-collision-geometry --live-contact-publication
  --live-constraint-prefix --live-convex-contacts --standalone-rollout
  --policy-build "$BUILD/policy" --ppo-epochs 5
  --compare-warp "$WARP_PYTHON" "$MJCF" --compare-implicitfast
)
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/paired" "${paired_args[@]}" --rollout-samples 5
```

The reference runs first. The native Rust process loads the generated
modules, model constants, starting state and comparison data. The controller
feeds every subsequent motor command from the live GPU state. Warmup
compares the trajectory, controller outputs and final weights and moments
bitwise. A separate Rust calculation checks the update numerically.
Timed trials check final state and optimizer values after synchronization.
The default is six transitions per world per update (144 at 24 worlds).
Each transition advances four physics ticks. Count policy transitions
when comparing training rates.

Use `--rollout-decisions 24` for a single continuous 96-tick episode.
For example, a four-world update collects 96 transitions before the
five full-batch PPO epochs.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/long" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --rollout-worlds 4 --rollout-decisions 24 \
  --rollout-samples 5
```

The policy build compiles `HostedPolicyUpdate` into `update/policy_update.cubin`
and its 24-decision specialization into `update24/policy_update.cubin`.
Both arms use the same learner module. The controller holds each command
for four ticks and the advantage calculation treats only the final transition
as terminal. The physics state, actions and reward history continue through
decisions 6, 12 and 18. Early terminal states fail verification.
Replay must use the captured horizon. Older archives without a horizon
and older learner modules without a length marker support six decisions.

Use `--training-updates N` to train over multiple fixed-length episodes
per timed sample. For example, this runs five updates per sample.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/sequence" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --scatter-capacity 4096 8192 1024 \
  --rollout-samples 5 --training-updates 5
```

The first episode uses the single-update inputs. Each subsequent episode
restores the starting physics state on device, takes fresh Gaussian draws
and uses the weights learned by the preceding update. The critic, Adam
moments and bias-correction step carry across episodes. The timed interval
includes these boundaries, all five collections and all 25 PPO epochs.
The clock stops after one final synchronization. Each sample starts from
the same seed and optimizer state. An untimed pass compares each episode
bitwise and independently checks PPO in Rust using the previous GPU state.
The archive records the update count. Supply the same count on replay.
Multiple updates require the deterministic comparison with PPO enabled.

* Add `--compare-warp-default` to time Warp's unordered reductions separately.
  Only the deterministic ALL reference supplies the bitwise comparison.
* Add `--compare-warp-ordered` alongside `--compare-warp-default` to time a
  third Warp graph with `CONTACTS | CONSTRAINT`. This retains canonical
  contact and row sorting while disabling Warp's ATOMICS option. Both
  throughput controls check finite states, clocks, policy noise and learner
  updates. The untimed warmup reports changes in solver iterations, contact
  counts and constraint counts by world and step. The paired captures
  include `warp_ordered_ns` for the intermediate setting. Keep `--training-updates`
  at one for these controls. Neither control changes the Rumoca graph.
* For native-only replay, replace both `--compare-warp` and
  `--compare-implicitfast` with `--trace "$BUILD/paired/reference.npz"`.
  Use a fresh output path. With unchanged sources and toolchain,
  `--replay-stages "$BUILD/paired"` reuses the resident kernels.

To compare a smaller deterministic scatter schedule with the full-capacity
baseline above, pass the three initial record budgets per world in order
for the initial Hessian, incremental Hessian and force transpose.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/compact" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --scatter-capacity 4096 8192 1024 --rollout-samples 5
```

The budgets are pooled across the entire batch. They size temporary records
for keyed sorting and binned summation. The same contact, Jacobian and
solver limits apply. An overflow flag persists across the whole rollout.
The runner discards that attempt and starts again with full buffers and a
fresh CUDA context. Check for `replaying at full scatter capacity` in the
log before interpreting results. Passing `--scatter-capacity 1 1 1` on this
fixture exercises the retry. Omit the option to always use full buffers.

To reduce each world's 61 gradient squares with one CUDA warp, add
`--warp-gradient`. Here “warp” means a group of 32 NVIDIA threads. The
native solver uses the same generated Modelica binned sum operators as
MicroDuck. Each lane handles its own axis and, when present, the axis
32 places later. No per-axis sort or cross-world reduction is needed.
Use a `--binned` directory built with `cargo xtask verify cuda-binned`
so its generated headers are available.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/local-gradient" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --scatter-capacity 4096 8192 1024 \
  --warp-gradient --training-updates 5 --rollout-samples 5
```

This regenerates the gradient kernel even during stage replay. The ordinary
keyed kernel remains available by omitting `--warp-gradient`. To measure
the difference, replay `"$BUILD/local-gradient/reference.npz"` using the
same counts and scatter budgets. A fresh batch capture includes the initial
and final Newton gradients and squared norms from every world and substep.
Both paths compare those fields bitwise. The local reduction rejects old
archives missing these fields.

#### Changing the AgiBot training batch

Rebuild `cuda-policy-actor` as shown above for the world-count-aware PPO
entry points. Use the same batch size on both sides by passing
`--rollout-worlds` to the paired command.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/scale320" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --scatter-capacity 4096 8192 1024 \
  --warp-gradient --training-updates 2 --rollout-worlds 320 --rollout-samples 3
```

The Rust runner takes the world count at launch. Changing it requires
matching reference data and leaves the replay executable and policy module
unchanged. Here Modelica folds six decisions per world
into the accumulated gradient in world order, then normalizes over the
whole batch. Each sample here contains 3,840 policy transitions, including
the intermediate reset and ten Adam steps. Initialization and checks run
outside the timing interval. The CLI accepts 1 to 8,192 worlds. Available
device memory limits both the capture and the full-size scatter fallback.
Use a smaller batch if either engine cannot fit the run.

Add `--estimate-time` for a calibrated prediction before the timed samples.
The [timing checks](../gpu_execution_time/README.md) also cover measuring
alternative PPO block widths with `--calibrate-gradient`.

For the stock default throughput control, use a single training update
and add `--compare-warp-default`. This keeps the same linear policy,
controls, number of physics ticks and PPO epochs. It checks for invalid
states and episode termination but permits differences in trajectories.
The paired command still requires a deterministic reference. In Warp
1.20.1 a sort workspace is a one-dimensional byte array with a signed
32-bit shape. The reference checks both sparse Hessian launches using
Warp's workspace query across the allowed batch sizes. Occupancy changes
can make a larger batch need fewer slots. The reported shape limit is
specific to the deterministic comparison and does not predict how many
worlds fit in default mode.

To learn smaller scatter budgets, add `--fit-scatter` to the 320-world
command above. This requires `--warp-gradient`, `--scatter-capacity` and
`--rollout-samples`. The runner checks one extra untimed training sequence
at the supplied capacities. It records the highest number of entries
across all worlds at each initial Hessian, incremental Hessian and
force transpose. The two transpose paths share one peak. The runner
divides each peak by the world count and rounds up, keeping at least
one entry per world.

The measured run starts in a fresh context with the smaller allocations.
It verifies every update again before timing. The producer limits, sort
lengths and reduction lengths all change together. If calibration exceeds
the supplied budgets, increase them and rerun. If the smaller buffers
overflow, the runner discards that attempt and retries at the original
verified budgets. These sizes describe this trajectory only. They do
not guarantee space for future episodes. The extra graph build, checks
and calibration pass contribute to startup time.

This is a short hosted-policy benchmark. It does not exercise the Sim
GUI, run the published SONIC network or train MJLab's default RSL-RL MLP.

#### Measuring the optimized deterministic deployment

Build `paired` above with the current compiler and templates. Reuse its
other stages and measure both Warp controls on the same device.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/direct" "${paired_args[@]}" \
  --replay-stages "$BUILD/paired" --rollout-worlds 369 --rollout-samples 5 \
  --training-updates 1 --scatter-capacity 4096 8192 1024 --fit-scatter \
  --warp-gradient --direct-scatter --warp-contact-pack --packed-mass-gather \
  --compare-warp-default --estimate-time
```

* `--direct-scatter` indexes the live prefix of each scalar scatter by
  destination. The atomics link integer record indices. The first
  arrival queues that destination once. Both kernels stride over the
  live work with at most one grid of resident blocks, sized from CUDA
  occupancy for each kernel. The second kernel clears each visited
  head, deposits each finite value separately, combines the three
  aligned bins and applies the rounded contribution once. The normalized
  residues and bounded integer carries preserve the accumulated words
  across link orders on this fixture. The existing sort remains available
  by omitting the option. Both paths use the same checked record budgets.
  Out-of-range destinations and nonfinite contributions set a sticky
  device error. The host checks capacity overflow first so a failed
  trial can retry at full capacity. Calibration rejects overflow.
* `--warp-contact-pack` computes the row, group and packed offsets in
  contact order with one 32-thread block per world. It also dispatches
  connect constraints and plane–capsule publication cooperatively. It
  rebuilds all three stages even when the others come from an archive.
* `--packed-mass-gather` passes each validated mass entry and acceleration
  to the Modelica product accumulator in the original row order. It also
  rebuilds the ray products with contiguous inputs. It requires a fresh
  initial kernel. Omit `--replay-cubin` for this run.
* `--fused-scatter` requires `--direct-scatter`. The Hessian and transpose
  producers directly link each contribution into its destination list,
  eliminating a separate indexing pass. Each live record holds a previous
  index and a binary32 value. The publisher keeps the same binned sum.
  The ABI marker must match the selected producer layout. Other direct
  scatters retain the separate indexing pass.
* `--compare-atomic-scatter` requires `--fused-scatter`, `--rollout-samples`,
  `--ppo-epochs` and a single training update. It first runs the checked
  deterministic deployment. A second process uses the same generated
  contributions and replaces the initial and incremental Hessian and
  force transpose lists with in-place FP32 atomic additions. The initial
  Hessian producer now waits for its seed. Contacts, constraint ordering,
  gradient norm, controller and PPO kernels retain their original schedules.
  MicroDuck uses dense, single-writer Hessian and transpose kernels, so this
  option applies only to the AgiBot benchmark.
* `--cache-search-panels` rebuilds the cooperative Cholesky stage with
  six upper panels in shared memory. Both layouts retain the ordered
  Modelica operations. This trades 7,504 for 9,408 shared bytes per block
  on the measured RTX 3090 build.

For a separate comparison of reduction order, run the same command
with a fresh build directory, omit `--estimate-time` and add
`--fused-scatter --cache-search-panels --compare-atomic-scatter --compare-warp-ordered`.
Keep `--compare-warp-default`. The output lists timings for deterministic
and atomic Rumoca, deterministic Warp, Warp with contact and constraint
sorting, and default Warp. Timings go to separate files. `atomic_ns.bin`
contains elapsed nanoseconds per update, like `native_ns.bin`.

To reproduce the 369-world, 24-decision comparison,
use the same options with `--rollout-decisions 24` in place of
`--compare-warp-ordered`. Keep the five PPO epochs in `paired_args`.
Divide 8,856 transitions by the median update duration in seconds to
obtain aggregate policy throughput. Each transition spans four physics
ticks. The timer includes rollout, advantage calculation, all five
full-batch optimizer steps and the final device synchronization.

Unordered additions can change the trajectory, iteration counts and
learned parameters. The atomic warmup reads every tick, reports drift
from the deterministic capture and independently recomputes PPO in Rust
using the observed transitions. After each timed sample, the host checks
the clock, fault flags, final state, controller history, finite learner
state and changes to the actor and critic. The atomic run never supplies
reference values or replaces a failed deterministic run.

New convex cubins advertise a family queue. A clear launch and an index
launch precede evaluation. Warps process compact groups of like pairs and
write results back to the original broadphase rows. Replaying an earlier
cubin without the marker keeps its five family launches. To measure a
different convex cubin, replace `--live-convex-contacts` in `paired_args`
with `--convex-cubin PATH`. Keep the PPO gradient block width fixed
between runs. Check the reported width before comparing throughputs.

The current convex build stages the mesh point and up to 17 ordered
neighbors as four-word records with position and ID. The Rust uploader
checks indices and the row limit. The Modelica support walk still visits
neighbors in order and accepts only strict improvements. Earlier cubins
continue to receive their original graph when the layout marker is absent.

With the input builds fixed, six launch flags and three possible PPO
widths give at most 96 configurations. The gradient, direct and fused
flags form a chain with four legal prefixes. The other three switches
are independent. With `--fit-scatter` the gradient flag is required,
leaving 72 before memory and numerical checks. The three capacities
come from a separate measured rollout. The training comparison above
keeps the gradient width fixed at 128 on both paths. These counts
describe the CLI settings and exclude compiler decisions inside kernels.

The earlier RTX 3090 result used `--convex-local-bytes 256`. For the
current dual-version kernel use `--convex-local-bytes 128` as shown under
[directed checks](#directed-convex-collision-checks). Supply that build
with `--convex-cubin "$BUILD/boxes/convex_gjk.cubin"` in place of
`--live-convex-contacts`.

For the smaller inertia deployment, build a separate cubin and check
its accelerations against the archived inputs.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-inertia \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/compact" \
  --toolkit-lib "$CUDA_TOOLKIT_LIB" --reference "$REFERENCE_DIR" --compact-inertia
```

Replace the value of `--euler-inertia` in `paired_args` with
`"$BUILD/compact/inertia_abi.cubin"`. Each lane reads the index for
its cell and calls the Modelica gather directly into the shared mass
matrix. The compiled module declares the required 15,408 bytes per
block in `SonicInertiaCompactBytes`. Both inertia launches validate
the layout at load time. The pinned module keeps its 30,304-byte
layout and remains available for `--require-machine-code` checks.

To reproduce the combined measurement, also build a separate
`cuda-binned` directory with `--aligned-bins`, point `--binned` at
that directory and rebuild the gradient using the new headers.
Use a fresh output directory and omit `--replay-cubin`.

#### Checking the deployment

Live paired captures record `force_transpose_threads` from Warp's
occupancy probe. The standalone runner uses this width for the initial
and iterative force transpose, with 16 bytes of dynamic shared memory
per thread. On the RTX 3090 the 24-world capture used 448 threads per
world and the 320-world capture used 192. Older archives without the
field use 448. Recapture at the intended batch size on the comparison
device before checking launch parity.

Profile a separate deterministic pair using the same builds and one
rollout sample. Use the unprofiled trials for timing.

```bash
nix develop .#ci-template-cuda --command nsys profile --trace=cuda --sample=none --cpuctxsw=none \
  --cuda-graph-trace=node --export=sqlite -o "$BUILD/hosted" \
  cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" "$BUILD/profiled" \
  "${paired_args[@]}" --replay-stages "$BUILD/paired" --rollout-samples 1
sqlite3 -readonly -header -column "$BUILD/hosted.sqlite" \
  < crates/rumoca-exec-cuda/examples/common/hosted_launch_audit.sql
```

The query isolates each process's last
graph-bearing interval between synchronizations. Conditional launches can
have a zero host correlation ID. Count them by time when comparing total
work. Use host correlation for the ordered prefix and learner slots.

Check 55 submissions per arm, zero phase errors and five Adam calls.
`calibration_probes` must be zero in the measured process. With
`--fit-scatter` a separate calibration process records extra snapshots
for verification. Its last interval has probes and a different sequence.
For a two-process trace, rerun with the fitted budgets and omit
`--fit-scatter`.
Each decision submits one actor graph, four physics graphs, three held
action graphs interleaved between ticks and one transition graph. The
last submission runs the complete PPO update. A physics slot needs 48
observations across the two processes and a learner slot needs two.
A single shape means equal grid, block and dynamic shared memory sizes.
Check entry order, register counts and instruction bytes separately.
For multiple updates, expect 55 submissions per update plus one device
reset graph between updates. With `--training-updates 3` both arms should
report 167 submissions, two resets, 15 Adam calls, zero phase errors
and no off-device copies.

For a profile recorded with `--rollout-decisions 24`, pass the expected
horizon to the audit independently of the observed launch count.

```bash
sqlite3 -readonly -header -column -cmd '.parameter set :agibot_decisions 24' \
  "$BUILD/hosted.sqlite" < crates/rumoca-exec-cuda/examples/common/hosted_launch_audit.sql
```

Each 24-decision episode has 217 submissions including its update.
Two consecutive episodes have 435 submissions including one reset.
Expect 192 physics, 48 decision, 144 held-action, 48 transition and
two PPO graphs per arm, with ten Adam launches at five epochs each.

#### Directed convex collision checks

The Newton and convex runners check every launchable entry in each
linked cubin before loading it, including on replay. The larger of the
entry frame and minimum stack must fit `--cuda-stack-bytes`
(default 4,096 bytes per thread). The `CUDA stack` log reports the peak
and its kernel. Missing or malformed stack metadata fails verification.

The convex kernel separately publishes its Modelica call frame stride
in `SonicConvexFrameBytes`. Both Rust launchers allocate one frame per
worker. `--cuda-frame-mib` sets the pool budget in MiB.
The default is 2,048 MiB.
The grid uses the smaller of the queue's block count and the number of
complete 64-thread blocks that fit. A smaller grid strides over the full
queue. A budget below one block fails before launch. A worker reuses
its frame across pairs. Independent graphs own separate allocations.

xtask checks the convex parameter layout. Only explicit replay of the
historical single-entry `SonicConvexPairContacts` cubin can exceed the
stack limit. It retains its original launch without a frame pool and
prints `Replaying unbounded baseline` when over budget. A missing stride
on a framed kernel always fails. To rebuild, use fresh output directories
and omit `--replay-cubin` for the directed check or `--replay-stages` for
the paired run.

Walking can launch a convex family without any candidates. Exercise
the box–box and box–mesh kernels separately with a Warp reference.
The Rust verifier can reuse the narrowphase built by the paired run.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/boxes" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDART_DIR" \
  --check --live-convex-gjk --compare-convex-boxes "$WARP_PYTHON" "$MJCF" \
  --replay-cubin "$BUILD/paired/convex-narrowphase/convex_gjk.cubin"
```

To generate a new cubin instead, replace `--replay-cubin` and its path
with `--convex-local-bytes 128` and use a fresh output directory. This
sets `cuda_local_arrays = true` in the generated CUDA Solve target
and `local_budget_bytes = 128` in its `[specialization]` table. Admission
and code generation use that same budget for typed C call owners.
Omitting the option preserves existing array placement. Always check
the linked stack separately, since the compiler can also spill registers.

The comparison process exercises all six box faces at two orientations
and includes a separated box–mesh control. The verifier compares GJK
simplexes, EPA witnesses and published manifold records by collision ID.
The first two use instrumented Warp functions. The last uses contacts
published by the stock narrowphase. Preserve all three checks. On a
rotated face, changing which product rounds before a fused multiply-add
can flip a near-zero support direction and select a different corner.

#### Methods and source adaptations

The shared AgiBot and MicroDuck learner uses Rumoca's Modelica equations
for the [PPO objective](https://arxiv.org/abs/1707.06347),
[generalized advantage estimation](https://arxiv.org/abs/1506.02438)
and [Adam update](https://arxiv.org/abs/1412.6980).

The physics ports include source adaptations of the
[MuJoCo Warp 4.1.0 solver](https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/solver.py)
and [NVIDIA Warp 1.20.1 deterministic reductions](https://github.com/NVIDIA/warp/blob/v1.20.1/warp/native/deterministic.cu)
under Apache 2.0. See [NOTICE](../../../NOTICE) for the adapted files.
The fold-three summation in `BinnedSum.mo` also carries the
[MIT notice for reproducible_floating_sums](../../../modelica/Rumoca/Benchmarks/MuJoCo/Resources/reproducible_floating_sums-LICENSE.txt).

### Paired GPU training

Use the pinned MuJoCo Warp environment with PyTorch and RSL-RL 5.0.1
available to the same interpreter. Build the Modelica policy signals
with the CUDA toolchain, then add the resulting cubin to the combined
collision rollout command above.

```sh
python "$B/training_rollout.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/policy-signals"
```

Append `--training-signals "$BUILD/policy-signals/generated/Agibot089PolicySignals.cubin"`
to the replay. The replay first checks the seeded physics rollout. It
then resets the stock and substituted physics graphs and trains each on
the same velocity-tracking task from the ordinary grounded pose with zero
velocity. `--self-contact` selects the preceding physics replay pose.
`Agibot089PolicySignals.mo` supplies
observations, rewards, termination, and bounded motor efforts. The learner
applies 29 motor commands with four physics substeps per policy decision.

Each pair uses the same seed and PPO configuration. The harness warms up
both graphs and alternates which graph runs first. The report includes
rollout and update timing, reward and fall counts, aggregate policy transitions per wall second,
and a bitwise comparison of the trained actor and critic. The candidate
uses the selected Rumoca-generated stages within the Warp physics graph.

### Stock MJLab CUDA training reference

Use the locked MJLab checkout at `ee7df0329cac999e9dec69415ee2346151fc9be9`
with its CUDA 13.0 extra. The benchmark uses its captured step and reset
graphs, flat velocity task physics settings and RSL-RL PPO preset. It loads
the SONIC 089 collision geometry and the same compiled Modelica task signals
used in the paired training replay. The stock physics configuration has four
5 ms substeps per policy decision and an implicit-fast integrator. The training
window includes synchronized rollout collection and PPO. Warmup and package
initialization are outside the window.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify mjlab-agibot \
  path/to/mjlab path/to/a3-089-assets path/to/Agibot089PolicySignals.cubin \
  --python path/to/mjlab-venv/bin/python --worlds 4 --rollout-steps 8 --repeats 2
```

This command measures the reference. Standalone Rumoca must complete the same
SONIC 089 task and learner workload before a throughput ratio can be reported.
Use `--rollout-steps 8 --repeats 1` for a short probe with actor inference,
physics, rewards and resets. This probe performs zero PPO updates. Its reported
rate counts 20 ms policy transitions across all environments.

On the RTX 3090 with MuJoCo Warp 4.2.0, one warmed eight-decision probe per
batch produced 28,058 transitions/s at 320 environments, 55,108 at 1,024, and
84,794 at 4,096. On the last physics substep of each probe, 5, 23, and 91
environments respectively reached the preset's ten-iteration Newton budget.
These probes exclude PPO updates and first-use CUDA graph preparation.
At four environments, two warmed probes measured 606 and 599 transitions/s.
Each probe collected 32 transitions. Their median rate was 603 transitions/s,
about 6.6 ms per policy step across four worlds. The last substep in each
probe had zero environments at the Newton iteration limit.

### Check the MJLab actor and critic

Record one update with the same checkout and SONIC 089 assets. Use fresh
output directories and a single batch of 4–32 worlds. The diagnostic
disables timing and saves little-endian binary32 tensors. Python hooks
run only in the external reference. Set `BLAS` to the directory containing
both `libcublasLt.so.13` and `libcublas.so.13` from the reference environment.
The measured configuration used PyTorch 2.14.0+cu130 and nvidia-cublas
13.1.1.3. No NVIDIA libraries are bundled.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify mjlab-agibot \
  path/to/mjlab path/to/a3-089-assets path/to/Agibot089PolicySignals.cubin \
  --python path/to/mjlab-venv/bin/python --worlds 4 --updates 1 --repeats 1 \
  --capture-policy "$BUILD/mlp-reference"

nix develop .#ci-template-cuda --command cargo xtask verify cuda-mjlab-policy \
  "$RUMOCA" "$BUILD/mlp-replay" --check --capture "$BUILD/mlp-reference" \
  --cublas-lt "$BLAS/libcublasLt.so.13"
```

The second command compiles [MjlabPolicy.mo](MjlabPolicy.mo) with the
shell's NVCC 12.9.86 for SM86. The target checks the Solve operations
and operands before mapping `row * x + bias` to TF32-enabled cuBLAS
and `exp(x) - 1` to `expm1f`. Physics retains its own NVCC pin.
Rust loads the initial weights once per network. Both normalizers start
with count zero, zero means and unit variances and deviations.
Both networks read one chronological observation buffer on the GPU. The
external inputs are the observations (including one critic bootstrap),
timeout-adjusted rewards, termination flags, standard normal draws and a
single permutation. The reference replays the draws from the saved
generator states and checks that they reconstruct the original actions.

The GPU computes [Gaussian actions and log probabilities](MjlabGradient.mo),
then [returns and normalized advantages](MjlabReturns.mo). One CUDA graph
gathers all nine minibatch inputs, evaluates the actor and critic,
backpropagates the PPO gradients and applies Adam with the [adaptive
learning rate](MjlabSchedule.mo). The parameters, optimizer state and
step counter stay on the device throughout five epochs. Captured
minibatch tensors serve only as comparison data.

This checks 24 rollout calls per network, a bootstrap call for the
critic and 20 minibatch calls per network. A missing call, incorrect
shape, nonfinite value or single different bit fails verification.
The replay checks the sampled actions, log probabilities, returns,
normalized advantages and gathered inputs. It also checks every gradient,
clipping result, Adam moment, updated parameter and learning rate after
each minibatch. After the last Adam step, both networks update their
running observation statistics from the chronological observations.
The check compares each mean, population variance, deviation and count
against RSL-RL. It synchronizes and reads back intermediate tensors for
verification. It excludes environment simulation and throughput measurement.

### Check MJLab motor commands and native physics

Add `--deterministic` to the `mjlab-agibot` capture command above. This
sets Warp 4.2.0 to `DeterminismType.ALL` before MJLab captures its CUDA
graphs. Repeat the `cuda-mjlab-policy` command with that new capture. The
following check also uses the four-world, 24-decision `implicitfast`
archive from [standalone GPU training](#standalone-gpu-training). The
archive supplies the SONIC 089 model and checks its batch shape. The
4.2.0 capture supplies the reset state, network parameters, Gaussian
draws, permutation and comparison tensors. Build the convex kernel with
the [directed check](#directed-convex-collision-checks) and the 128-byte
local array budget. The SM86 build with NVCC 13.4.92 reported 3,776 bytes
of stack per thread for the linked entry.

```bash
check_mjlab=(
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDART_DIR"
  --check --gradient --search --resident-hessian
  --radix "$BUILD/radix" --binned "$BUILD/binned"
  --euler-build "$FREE_PREFIX_BUILD" --euler-inertia "$INERTIA_BUILD/inertia_abi.cubin"
  --live-actuation --live-dynamics --live-contact-rows --live-contact-jacobian
  --live-contact-allocation --live-collision-geometry --live-contact-publication
  --live-constraint-prefix --convex-cubin "$BUILD/boxes/convex_gjk.cubin" --standalone-rollout
  --replay-stages "$BUILD/paired" --scatter-capacity 4096 8192 1024
  --warp-gradient --direct-scatter --packed-mass-gather --warp-contact-pack
  --fused-scatter --cache-search-panels --trace "$BUILD/long/reference.npz"
  --mjlab-update "$BUILD/mlp-replay" "$BUILD/mlp-reference" "$BLAS/libcublasLt.so.13"
)
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/motor-check" "${check_mjlab[@]}" --mjlab-recorded-physics
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/physics-check" "${check_mjlab[@]}"
```

The first command replaces each physics step with its recorded result to
isolate the policy and motor controller. Both commands run the generated
velocity task, including its binary32 quaternion calls. The actor's raw
Gaussian sample is retained for PPO. Only the command sent to the task
is clipped. Every decision holds for four ticks, with fresh motor efforts
computed from the state at each tick.

The second command runs native Newton from the initial state. It checks
the body poses, packed inertia, smooth force and acceleration, constraint
force, integrated state, warm start, solver iterations, active rows and
status flags on each tick. A mismatch aborts the run. Both checks require
one uninterrupted episode with no resets or overflow. They synchronize
and compare intermediate results and cannot be used for timing.

### Time a native first MJLab update

Use the same arguments and a fresh output directory. The ordered check
must succeed before the timed samples and the optional atomic process.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/mlp-timing" "${check_mjlab[@]}" \
  --mjlab-samples 7 --compare-atomic-scatter
```

Each process discards one warmup. Each sample starts from the same
checkpoint, zero Adam moments and reset state. The timed interval covers
the actor and critic at each decision, Gaussian sampling from device
noise, motor control, live physics, reward and observation collection,
critic bootstrap, returns, advantage normalization, 20 PPO minibatches,
both observation statistics updates and final CUDA synchronization.
Training and inference share device parameters. The clock excludes
initialization, reset, generating the random draws and permutation,
and reading back results. Each sample repeats the first update.

Ordered samples must match the final state, actions, returns, parameters,
moments and statistics bitwise. Unordered samples use ordinary FP32 atomics
for Hessian and generalized force accumulation. They check for finite
values, faults, completion and unexpected episode termination, and report
the largest absolute difference in a parameter or moment against the
ordered reference.

### Measure consecutive MJLab updates

Build the policy with `--curand-include "$CURAND_INCLUDE"` on the
`cuda-mjlab-policy` command above. Point it at the CUDA Toolkit directory
containing `curand_kernel.h`. Rebuild the convex cubin if caching it.
The MJLab run selects the Warp 4.2 face alignment and incident-edge rules in
[Agibot089ConvexManifold.mo](Agibot089ConvexManifold.mo). Standalone
4.1 checks keep the original polygon rule. An older convex cubin has
no version selector and fails the MJLab check.

Use the deterministic policy capture and `check_mjlab` arguments above.
Capture an independent sequence for verification, then time both native
reductions and the default MJLab trainer in separate processes.

```bash
reference=(
  path/to/mjlab path/to/a3-089-assets path/to/Agibot089PolicySignals.cubin
  --python path/to/mjlab-venv/bin/python --worlds 4 --updates 3
)
nix develop .#ci-template-cuda --command cargo xtask verify mjlab-agibot \
  "${reference[@]}" --repeats 1 --deterministic --capture-sampling "$BUILD/sequence"
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/continuous" "${check_mjlab[@]}" \
  --mjlab-samples 7 --mjlab-updates 3 --mjlab-check-sampling "$BUILD/sequence" \
  --compare-atomic-scatter
nix develop .#ci-template-cuda --command cargo xtask verify mjlab-agibot \
  "${reference[@]}" --repeats 7
```

Each sample starts from the original seed and checkpoint. Physics, previous
actions, normalizers, parameters, Adam state and the adaptive learning
rate carry across updates. The timed interval includes generating all
rollout draws and one new permutation per update, reward and fall totals,
the rollout boundary synchronization, PPO losses and final synchronization.
The sampler uses CUDA Toolkit Philox and CUB, following the pinned
[ATen permutation algorithm](https://github.com/pytorch/pytorch/blob/08187d9e0fba026dc8217405802ab5381dc88d90/aten/src/ATen/native/cuda/Randperm.cu).
It advances past RSL-RL's unused minibatch action draws without evaluating
them. The motor task and objective arithmetic stay in Modelica.

With `--mjlab-check-sampling`, both warmups check the draws and permutations.
For a deterministic capture the ordered warmup also checks each physics
tick and each rollout's rewards, dones, sampled actions, log probabilities,
returns, advantages, losses, updated weights, moments, learning rate and
normalizers. After the timer stops, the ordered run repeats the final
learner comparison and checks the position, velocity, warm start, time
and controls of each world, accounting for resets on the last decision.
The atomic run checks finite state, completed updates and changes to both
networks. Measure policy decisions across worlds per wall second, counting
each group of four physics ticks once.

The initial policy capture supports 4–32 worlds. The live path can check a
separate, wider deterministic sequence using the same initial checkpoint.
Each sample supports 1–41 updates.
The longest rollout stays below the 1,000-decision episode timeout.
The task resets fallen worlds on the
device. A run with zero falls provides no evidence for that branch.

### Measure a larger training batch

First run the ordered check above at the capture width. Reuse those
`check_mjlab` arguments and the corresponding trace, checkpoint and
initial physics frame. Build fresh learner modules including the sampling
kernel. The live run reads only the common initial state from the
physics capture. It rejects different starting states across lanes.
Each new world then samples its own actions and runs its own physics.

```bash
nix develop .#ci-template-cuda --command cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/live-8192" "${check_mjlab[@]}" \
  --mjlab-live-worlds 8192 --mjlab-samples 5 --mjlab-updates 2 \
  --mjlab-check-sampling "$BUILD/large-sampling" --compare-nondeterministic
nix develop .#ci-template-cuda --command cargo xtask verify mjlab-agibot \
  path/to/mjlab path/to/a3-089-assets path/to/Agibot089PolicySignals.cubin \
  --warp41-libraries "$WARP41" \
  --python path/to/mjlab-venv/bin/python --worlds 8192 --updates 2 --repeats 5
```

`--mjlab-live-worlds` takes 1–8,192 worlds. For the 4.1 comparison, use
the [pinned environment and sampling capture](../robot-rl.md#measure-the-same-work).
Set `WARP41` to the same overlay used for that capture.
The sampling capture must use the live width and update count.
With a deterministic sequence the ordered warmup checks
all physics ticks, rollout inputs, and updated learner state at the live
width. It also checks that the initial physics state agrees with the
sequence before the first action of every update. The seed capture
still supplies just a common pose and initial weights. At widths above
32, solver and line search iteration limits must agree bit for bit on
each tick in each world. Other error flags always fail the comparison.
The check will also fail if a reset clears a reference flag that remains
set in the native graph.

Omit `--deterministic` to capture the random stream and both sides of
the learner without allocating a deterministic physics workspace. Before
warmup the runner checks the initial parameters and replays all learner
updates on the recorded observations, rewards and termination flags. It
compares the policy outputs, returns, normalized advantages, losses,
weights, Adam moments, learning rate and normalization statistics after
each update. It then resets the networks and physics. The live comparison
checks the Gaussian draws and permutations. Older captures without the
initial weights and observation history support only this latter check.
On an RTX 3090 the pinned Warp 4.1 deterministic graph supports the
256-world example in [the training tutorial](../robot-rl.md), while the
8,192-world graph requested a 2,441,946,623-byte workspace and failed
Warp's signed 32-bit array dimension check before training.
For a full-width learner check on that device, use the
[untimed deterministic physics groups](../robot-rl.md#verify-a-large-policy-batch-in-smaller-physics-groups).
The 8,192-world case collects 196,608 transitions per update and
trains on 49,152 transitions per minibatch. Beyond 32 worlds the
sampler sorts random keys in tiles and merges the tiles across the
entire rollout. The CUDA generator reserves counters for the unused
minibatch samples and breaks ties in the random keys. Floating-point
reduction order can still differ. Both native modes check that the
permutation visits every row once, the networks update, and the
rollout and Adam state stay finite. The live run reports worlds
that hit the solver or line search iteration budget. Other status
errors still fail. The smaller replay rejects all overflow flags.

The live launches divide strided work among instances using the
occupancy of each compiled kernel. The original trace still bounds
launch widths. A measured batch size is not a GPU capacity estimate.

## Run locally

Prepare the MSL 4.1.0 source root and a directory with the inputs listed in
[SHA256SUMS](SHA256SUMS). The MuJoCo file and collision meshes are from the
[SONIC 089 deployment](https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1).
The Modelica rig and collider records are upstream-derived assets prepared
with the importers described in the
[AgiBot Modelica documentation](../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/README.md).
Keep the upstream licenses with the assets. The gate checks the rig,
collider table, XML and loaded mesh archive before compiling either scene.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify agibot-speed \
  target/msl-fast/rumoca path/to/MSL-4.1.0 path/to/a3-089-assets target/new-agibot-run \
  --python path/to/reference-venv/bin/python --core 12
```

The reference environment contains MuJoCo 4.1.0, MuJoCo Warp 4.1.0 and Warp
1.20.1. Python only runs the reference engines. The Rumoca executable
renders the production CUDA kernel from Solve IR, and the native harness
calls those generated physics functions. Use `--backend cpu` to run
without CUDA. Both scenes must beat the reference for the command to pass.
The report and raw timings are written even if a case fails.

Pass `--baseline previous-run/gate.json` to also reject a slower
Rumoca-to-reference ratio in any checked case. Collect both runs on the same
machine. With `--regression-only` the previous result is the speed limit even
if it is still behind MuJoCo.

## CI

The AgiBot native speed workflow shares the `MICRODUCK_GPU_RUNNER` label.
Set `AGIBOT_BENCHMARK_ASSETS` and `AGIBOT_BENCHMARK_MSL` to the prepared
directories on that runner. Optionally set `AGIBOT_BENCHMARK_CORE` to its
dedicated benchmark core. A manual run requires both backends to beat the
reference. The workflow also runs on main and same-repository pull requests.
Set `AGIBOT_SPEED_BASELINE_REPORT` to a report on the same runner to enforce
that baseline on pushes and pull requests while working toward parity.

The existing [MicroDuck native speed gate](../microduck_gate/README.md)
continues to run its pinned CPU and GPU replays.
