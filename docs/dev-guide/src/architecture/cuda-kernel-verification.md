# What can Rumoca verify before launching a GPU kernel?

*Research note, 27 December 2026. The example below runs independently
of Rumoca. No change to the supported targets or build dependencies is
implied.*

The [execution-time model](./execution-time-model.md) ranks ways to run
one computation. It needs a separate test for which schedules preserve
that computation. A legal schedule might be slow, and a very fast one
might quietly skip the last three joint velocities of a robot.

**Recommendation.** Keep Modelica as the source of the equations, the
Rust compiler as the owner of the schedule, and the existing CUDA target
as the reference backend. Start with independently checkable claims about
the memory addresses and synchronization of each schedule. Use them to
prune the search *before* fitting a timing model or benchmarking. Preserve
the distinction between a proven property of a schedule and a property
of the executable that implements it.

## Two programming models in NVIDIA CUDA Rust

[NVIDIA CUDA Rust](https://github.com/NVIDIA/cuda-rust) includes host
bindings, buffers, streams and graphs, plus two device programming models.
It is distinct from the [community Rust CUDA project](https://github.com/Rust-GPU/rust-cuda).

| Component | Useful property | Where I would test it |
|---|---|---|
| [CUDA Oxide](https://nvidia.github.io/cuda-rust/cuda-oxide/) | Explicit threads, masks, shuffles, barriers and shared memory. The compiler lowers Rust through MIR and Pliron to LLVM and PTX. | Irregular contact selection, packed factorizations and tree reductions where lane assignment matters. |
| [cuTile Rust](https://arxiv.org/abs/2606.15991) | Express operations on tiles and give each worker a disjoint mutable output. Elibol et al. prove race freedom for the safe surface under the Tile IR memory model. | Dense policy layers and batched matrix operations. Compare the compiler's tile choices with the scheduler's measured candidates. |
| [cuTile bounds-check placement](https://nvidia.github.io/cuda-rust/cutile/latest/guide/bounds-check-placement.html) | Prove static bounds first. Move launch-dependent facts to a host check where possible. Report checks left inside the loop. | Repeated graph replays with fixed device allocations and variable world counts. Recheck whenever an address, stride, extent or launch dimension changes. |

On the RTX 3090, compute capability 8.6, [Oxide supports the
architecture](https://nvidia.github.io/cuda-rust/cuda-oxide/getting-started/installation.html)
and [cuTile lists CUDA 13.2 for Ampere](https://github.com/NVIDIA/cuda-rust/blob/92b68869333f8dc16146657942d95db292932b78/cutile-rs/README.md).
Blackwell-specific tensor memory and cluster examples do not transfer
to this device. The cuTile paper's B200 and RTX 5090 measurements do
not predict robot training speed on Ampere.

## What a successful check means

[Oxide's Lean preview](https://nvidia.github.io/cuda-rust/cuda-oxide/gpu-safety/verified-kernels.html)
checks selected obligations for a subset of the kernel representation
after memory promotion. Rust provides host-side ownership guarantees,
a launch contract supplies dynamic preconditions, and Lean checks such
properties as bounds, unique writes, coverage, race freedom and barrier
uniformity. Shared-memory race checks depend on uniform barrier phases.
Unsupported operations fail verification. A kernel that compiles without
requesting verification carries no such evidence.

The [documented trust boundary](https://github.com/NVIDIA/cuda-rust/blob/92b68869333f8dc16146657942d95db292932b78/cuda-oxide/oxide-proofs-preview/README.md)
includes the MIR importer, memory promotion, translation into Lean and
downstream code generation. An Oxide certificate cannot be attached
directly to CUDA C++ emitted by another compiler. Even a fully covered
indexing proof says nothing about the sign of a force, the treatment of
a contact at a clamp, rounding order, convergence or elapsed time.

## A checked example from a packed solve

A warp handles a right-hand side of length `n`. Each lane handles its
own row and, if present, the row 32 places later. The linear row index
is `32 * pass + lane`. The logical pass plays the role of the first
coordinate in the Oxide access model. Physical CUDA blocks index separate
worlds. The result below applies within one world.

The G1 has 35 velocity components. A single pass misses rows 32–34.
A stride of 31 would let two different lanes write row 31. For the
matrix read, the packed lower triangle uses `i * (i + 1) / 2 + j`.
The proof uses natural numbers. The caller must establish the guard
`j <= i < n`, the layout, the allocated lengths and representability.
For `n <= 64` even the largest intermediate product is at most 4160.

```lean
import CudaOxide.Proofs.Bounds
import CudaOxide.Proofs.Launch

open CudaOxide.Mir CudaOxide.Contracts
open CudaOxide.Proofs.Bounds CudaOxide.Proofs.Launch

namespace PackedSolve

-- The first coordinate is a logical pass, not the CUDA world index.
theorem lanes {n : Nat} (limit : n ≤ 64) :
    NoOobIdx 32 0 n n ∧ DisjointWrites 32 0 ∧ WritesAllElems 2 32 n :=
  ⟨no_oob_idx_of_same_len, disjoint_writes_1d,
    writes_all_elems_1d (by decide) limit⟩

theorem triangle {j i n : Nat} (col : j ≤ i) (row : i < n) :
    i * (i + 1) / 2 + j < n * (n + 1) / 2 := by
  have step := Nat.mul_le_mul row (Nat.succ_le_succ row)
  change (i+1) * (i+1+1) ≤ n * (n+1) at step
  rw [Nat.mul_succ (i+1) (i+1), Nat.add_mul, Nat.one_mul] at step
  omega

theorem missingTail : ¬ WritesAllElems 1 32 35 := by
  intro covered
  obtain ⟨pass, lane, hp, hl, hi⟩ := covered 32 (by decide)
  unfold globalIndex at hi
  omega

theorem writerCollision :
    ∃ a b : Nat, a < 2 ∧ b < 2 ∧ a ≠ b ∧
      globalIndex 31 a 31 = globalIndex 31 b 0 := by
  exact ⟨0, 1, by decide, by decide, by decide, by decide⟩

#print axioms lanes
#print axioms triangle
#print axioms missingTail
#print axioms writerCollision

end PackedSolve
```

### Reproduce the check

Use the [NVIDIA source revision](https://github.com/NVIDIA/cuda-rust/tree/92b68869333f8dc16146657942d95db292932b78)
and Lean 4.33.1. Save the Lean block as `PackedSolve.lean` in
`cuda-oxide/oxide-proofs-preview`. From that directory run

```sh
lake build
lake env lean PackedSolve.lean
python3 check.py
```

The last command runs NVIDIA's standalone reference checks. It is
independent of the Rumoca toolchain. The example uses theorem interfaces
from the [Apache-2.0 licensed library](https://github.com/NVIDIA/cuda-rust/blob/92b68869333f8dc16146657942d95db292932b78/LICENSE).
The local check accepted all four theorems. The first three used
`propext` and `Quot.sound`. The collision example used no axioms. The
upstream model suite passed and rejected all 35 negative cases for
the expected reasons. This runs the Lean models. The experiment did
not run the Rust-to-MIR exporter or verify a compiled Rumoca kernel.

## What the research changes in the compiler design

| Evidence | Implication for Rumoca |
|---|---|
| [GPUVerify, OOPSLA 2012](https://www.doc.ic.ac.uk/~afd/papers/2012/OOPSLA.pdf) and [Faial, CAV 2021](https://link.springer.com/chapter/10.1007/978-3-030-81685-8_19) separate memory access and synchronization from most numerical work. | Extract per-buffer access relations from the scheduled operations. A compact description of conflicting thread pairs is more useful during search than rerunning a solver over all physical equations. |
| [Descend, PLDI 2024](https://michel-steuwer.github.io/files/publications/2024/PLDI-2024.pdf) tracks ownership and lifetimes across GPU execution resources. | Give read-only, exclusive and collective regions different types. Require a reason that two mutable regions are disjoint or ordered before allowing fusion or concurrent streams. |
| [SentryWard](https://arxiv.org/abs/2611.33817) and [TensorRace](https://arxiv.org/abs/2612.03145) study synchronization, asynchronous work and resource lifetimes. | Model a copy's issue and completion separately. An issued transfer alone cannot authorize consumption of a tile or reuse of its scratch space. |
| [TensorLean](https://arxiv.org/abs/2612.05654) compares compiled PTX to tensor specifications and derives floating-point error bounds. [CuVerFlo](https://arxiv.org/abs/2612.29125) combines a trusted arithmetic and execution model, Verus proofs, instruction checks and an independent oracle. | Check the artifact as well as the schedule. Record precision, rounding, contraction, reduction order and exceptional-value assumptions. Start with a small reduction or a triangular solve. Neither study demonstrates the whole contact solver. |

The recent preprints describe approaches worth testing. Their coverage and
timing measurements are specific to their own workloads.

## A practical rollout

1. **Start with the existing grid partitioner.** The scheduler already
   rejects split teams and overflowing padded indices. Have a checker
   reconstruct the active lanes, offsets and strides for each
   `rumoca-phase-schedule` candidate from its declared inputs. Include
   world offsets and allocation lengths. For data-dependent contacts,
   require a checked capacity and a guard on every indirect index.
2. **Bind a proof to the graph that actually launches.** Check the argument
   count and types, alias ranges, scratch capacity, phase transitions and
   predecessor edges before the unsafe CUDA driver call. Bind the result to
   the kernel, compiler settings and shape. An unchecked schedule remains
   ineligible for a transformation that depends on that evidence. Keep
   a previously validated implementation available.
3. **Keep two arithmetic contracts.** A deterministic reduction also
   needs a specified operation order. An unordered atomic reduction can
   be race-free yet return different low bits. Check each against its own
   numerical contract, including degenerate contacts, directional
   differences, long rollouts and training updates.
4. **Measure cost separately.** Cache reusable theorems by schedule family.
   Measure proof generation, fresh model compilation through cubin, graph
   construction and steady-state training separately. Include any proof
   work performed on a cold user build in the ten-second budget. Compare
   one world and a full deployment with identical observations, rewards,
   optimizer updates and reset rules. A kernel proof alone supplies no
   speed ratio.

This is a candidate experiment for the
[hybrid graph search](./hybrid-expression-graphs.md). The highest-value
first test is to mutate the emitted stride, buffer extent or synchronization
edge and require the checker to reject that specific change. If changing
the emitted kernel cannot break a proof, the connection between the
model and the artifact still needs work.
