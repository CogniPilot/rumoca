# Target template layout proposal

Keep the template catalog organized by exported artifact. Share the checked
numerical program across exports and native execution. Keep `cuda-ode` as the
CUDA source target and let NVIDIA's compiler turn the emitted `.cu` into
device code.

## Compiler ownership

```text
AST → Flat → DAE → Solve IR
                       │
              checked target preparation
                       │
              prepared execution plan
                ┌──────┴─────────┐
          artifact printers   native emitters
          and package files    and loaders
```

| Responsibility | Owner | Boundary |
|---|---|---|
| Establish semantic facts at the earliest IR with enough evidence | Compiler phase crates | Resolve shape, ownership, effects, ranges, and exact arithmetic once. |
| Select deployment and build the checked plan | Solve phase and target preparation | Issue storage placement, worker geometry, operation order, and launch dependencies. |
| Emit text and package files | Target manifests and templates | Print the issued operations, interfaces, metadata, and filenames. |
| Produce or load native code | Execution adapters | Consume the same prepared plan and bind its buffers, status interface, and entry points. |

For NVIDIA, `cuda-ode` prints CUDA C++ and `nvcc` selects device instructions.
The CUDA loader in `rumoca-exec-mlir` can bind the compiled entry points.
A future in-memory native lowering can use LLVM/NVVM if measurement justifies
skipping the CUDA frontend. CPU execution and generated C or Rust consume the
same Solve facts, with each using its own target layout and ABI.
[NVIDIA CUDA Compiler Driver](https://docs.nvidia.com/cuda/cuda-compiler-driver-nvcc/#ptx-ptx)

WGSL can consume the same shape, ownership, and independence facts. Its target
preparation still checks that WebGPU can express the selected arithmetic and GPU
scheduling. A device-bound NVIDIA operation needs a separately admitted WGSL
implementation before a WebGPU result can be compared against a CUDA replay.

## Proposed directory shape

Keep the manifest entry directories flat, as the current built-in target
discovery expects. Give shared partials and assets one owning directory. Group
the public catalog by product between the CLI and documentation.

```text
templates/
  base-modelica/       # Base Modelica interchange
  flat-modelica/       # flat source projection
  dae-modelica/        # checked DAE source projection
  c-ode/               # portable C source
  rust-ode/            # Rust source and shared Rust rendering
  rust-fixed-ode/      # fixed-size Rust manifest and product-specific surface
  cuda-ode/            # CUDA artifacts and launch metadata
  wgsl-ode/            # WebGPU shader and layout
  mlir/                # textual MLIR and its declared assets
  casadi-ode/          # CasADi API projection
  jax-ode/             # JAX API projection
  fmi2/                # FMI 2 interface and container
  fmi3/                # FMI 3 interface, container, and shared FMI rendering
  fmi-ls-dae/          # FMI 3 DAE profile manifest and profile-specific files
  fmi-ls-wasm/         # FMI 3 Wasm profile manifest and profile-specific files
  fmi-ls-wasm-kernel/  # FMI 3 Wasm profile compiling the shared FMI 3 C kernel
  galec/               # eFMI Algorithm Code container
  galec-production/    # eFMI Production Code container
  embedded-c-galec/    # standalone embedded C with the checked block interface
```

| Targets | Proposed disposition |
|---|---|
| `base-modelica`, `flat-modelica`, `dae-modelica` | Keep all three. They expose different source contracts and compiler stages. |
| `c-ode` | Keep portable C as a source product. |
| `rust-ode`, `rust-fixed-ode` | Share the operation printer. Preserve the fixed-size contract as a selectable Rust profile and migrate the public name only after its guarantees and consumers are covered. |
| `cuda-ode` | Keep one public CUDA target. Print `.cu` from the prepared plan and use NVIDIA's toolchain for device-code generation. |
| `wgsl-ode` | Keep a distinct shader export. Browser execution uses WebGPU's data layout and binding model. |
| `mlir` | Keep the textual export for inspection and tooling. Migrate its current runtime consumers before changing the template interface. |
| `casadi-ode`, `jax-ode` | Keep distinct framework interfaces. Share preparation and capability proofs for operations they both support. |
| `fmi2`, `fmi3` | Keep the versioned manifests and external contracts. Share the numerical renderer. |
| `fmi-ls-dae`, `fmi-ls-wasm`, `fmi-ls-wasm-kernel` | Group them as FMI 3 profiles. Retain their specific manifests and artifacts while their contracts differ. |
| `galec`, `galec-production`, `embedded-c-galec` | Keep distinct deliverables under the same eFMI and embedded family. Derive Production Code and standalone C from the same checked Solve algorithm block. |

`-ode` describes an ODE evaluator product, typically a right-hand-side
function for an integrator. The sampled MicroDuck plant owns its contact solve
and state advance, so its host needs a scheduled step entry point. Keep one
target per device backend with the entry points its checked program supports.
`rhs` and `step` describe those entry points. FMI Model Exchange and
Co-Simulation name standard interfaces. A future device target name such as
`cuda` can cover continuous and clocked models as well as spatial workloads
such as CFD. Keep the established identifiers while qualifying the shared
execution path.

## Migration and evidence

1. Inventory target names, capability tables, exported files, and consumers.
   Make sharing changes within existing directories first.
2. Extend the CUDA prepared plan from callable stages to a complete model
   step. Qualify state updates, contacts, faults, parameter changes, and
   initialization through the existing `cuda-ode` output and CUDA compiler.
3. Consolidate the Rust printers with fixed-size and ordinary ownership
   profiles. Verify that the fixed profile exercises its allocation-free path
   and retains its interface and evaluation order.
4. Move FMI and eFMI shared rendering behind their existing versioned and
   profile-specific wrappers. Validate complete package contents and runtime
   calls under each supported standard.
5. Measure stage time, full-step time, and cold build time separately. Keep
   inputs, arithmetic, stopping rules, launch counts, and hardware fixed.

The MicroDuck prepared-solver build measured about 5.2 seconds for Rumoca
export and 6.1 seconds for C-to-cubin. A handwritten PTX experiment for one
packed gather assembled in roughly 30 ms and matched the standalone C
kernel bit for bit across 1,024 worlds. The experiment covers one stage and
does not estimate the build time of a complete native solver.

## Adversarial review

| Challenge | Consequence | Resolution |
|---|---|---|
| A shorter directory list could be mistaken for a simpler compiler. | Each invocation already chooses one manifest. Moving directories can break registry and relative-asset discovery. | Keep the flat registry. Measure reduced semantic duplication and compile time rather than directory count. |
| One CUDA target could advertise a complete model while emitting only a callable gather. | A successful compile could yield an artifact incapable of taking a step. | Identify stage coverage explicitly and require whole-step admission for the ODE product. |
| A shared plan can erase target-specific details. | GPU reductions, address spaces, and fault publication differ from CPU execution. | Share semantics and proof identities. Derive each specialization once under its arithmetic, layout, and status contract. |
| A handwritten PTX emitter could grow into a second compiler. | Tensor decisions, GPU scheduling, and low-level instruction maintenance would fork. | Use NVIDIA's compiler for CUDA C++. Evaluate compiler-backed native lowering separately if needed. |
| Fixed Rust could become an ordinary Rust emitter with a different label. | Embedded users could lose the no-allocation guarantee or see a different interface. | Keep the fixed profile as a checked contract and release gate. Require native execution tests as well as source snapshots. |
| FMI and GALEC products could be merged by file similarity. | Versioned ABIs, logical data mapping, and archive contents would regress. | Consolidate the numeric rendering. Preserve externally specified wrappers, schemas, and validation. |
| Textual MLIR could be moved as though it had no executable consumers. | The current MLIR adapter renders that built-in template for execution. | Move consumers to the prepared native path first, then change the export organization. |
| The gather result could be reported as full GPU parity. | A single stage hides contact iteration, launch overhead, and state updates. | Publish both stage-specific and whole-step evidence with separate scope labels. |
| Public target names could be treated as incidental folder names. | Existing scenarios, scripts, bindings, and extension templates can depend on them. | Inventory consumers before changing a name. Migrate an entire product and retire its old implementation together. |

The review supports a first change in ownership and reuse. It calls for
leaving the public directory registry flat, keeping the product contracts
explicit, and qualifying full CUDA coverage through the existing target.

## References

- [Compiler crate and rendering boundaries](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0029_CRATE_BOUNDARIES.md)
- [Target and asset ownership catalog](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0041_CRATE_OWNERSHIP_CATALOG.md)
- [Draft target refinement and prepared products](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0048_TARGET_REFINEMENT_AND_PREPARED_PRODUCTS.md)
- [Current targets and templates](https://cognipilot.github.io/rumoca/user-guide/codegen/targets.html)
