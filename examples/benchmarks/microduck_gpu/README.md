# MicroDuck CUDA free-step replay

Rumoca compiles `MicroDuckSparseEuler.mo` through Solve IR and exports one
`cuda-ode` module. The target extends the shared CUDA template and replaces
its periodic execution block with the archived Float32 free-step schedule.
The shared template supplies initialization and the clock schedule. A
32-thread block advances one world. The ancestry, state layout and rig
tables come from Solve IR. The pose, force, factor and integration bodies
come from the archived MicroDuck replay.

This specialization is for the fixed MicroDuck rig and its 5 ms
direct-action free-flight model. The clock rejects nonzero contacts, a
different step size and policy-position mode. Use the standard packed
CUDA target for the detected-contact scene.

## Run

Build the compiler in Nix, then invoke the benchmark with a Modelica
Standard Library 4.1.0 source tree and a new output directory.

```sh
nix develop .#ci-template-wasm --command cargo build --locked --profile msl-fast -p rumoca --bin rumoca
nix develop .#ci-template-cuda --command cargo xtask verify microduck-cuda \
    target/msl-fast/rumoca path/to/ModelicaStandardLibrary-4.1.0 path/to/new-output
```

The runner records cold export time in `export.log`, NVCC resource usage in
`nvcc.log` and ten warmed CUDA event timings in `replay.tsv`. The Rust
runner reads the generated ABI, allocates resident state and scratch, and
builds the reset and sequence CUDA graphs. Each timed sequence advances
1,024 worlds through 24 steps. The runner also executes the individual
clock ticks, checks every world's results, compares the final state with
the fused launch and verifies all 24 frames of position, velocity and
acceleration bit for bit against `reference.f32`.

The pinned arithmetic and reference trace come from
`1fa1cd5f9:benchmarks/microduck-warp-4.1/microduck-warp-4.1-free-10.40x.tar.gz`.
Three alternating RTX 3090 trials of the Rust-hosted replay measured
18.69 µs per batch step versus 218.34 µs for MuJoCo Warp 4.1.0. The
median paired speedup was 11.65×. The generated run matches the archived
Rumoca trajectory byte for byte. Across all three Warp pairs, the maximum
absolute position and velocity differences were 5.96e-8 and 4.77e-7.
The cold Modelica export took 36.8 s.

The earlier two-module implementation measured 18.82 µs per step on an
RTX 3090, compared with 20.22 µs for the archive's handwritten CUDA and
217.88 µs for MuJoCo Warp in three paired runs with the same actions.
