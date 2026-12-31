# MicroDuck CUDA physics replays

These benchmarks time 24 resident physics steps at 5 ms each. Every world
receives the same preloaded command sequence. The measurements exclude
policy inference, PPO, rendering, compilation and reset. Neither comparison
below detects collisions. For a detected sphere–plane contact, use the
[two-scene speed gate](../microduck_gate/README.md).

## Free-step kernel

Rumoca compiles `MicroDuckSparseEuler.mo` through Solve IR and exports one
`cuda-ode` module. The target extends the shared CUDA template and replaces
its periodic execution block with the archived Float32 free-step schedule.
The shared template supplies initialization and the clock schedule. A
32-thread block advances one world. The ancestry, state layout and rig
tables come from Solve IR. The pose, force, factor and integration bodies
come from the archived, hand-coded [CUDA kernel](free_step.cuh). The
compiler supplies the model bindings and schedule around that implementation.

This specialization is for the fixed MicroDuck rig and its 5 ms
direct-action free-flight model. The clock rejects nonzero contacts, a
different step size and policy-position mode. Use the standard packed
CUDA target for the detected-contact scene.

## Run the standalone replay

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

## Reproduce the Warp comparisons

Use Bash from the repository root. Set `POLLEN_PYTHON` and `WARP41` as in
[the reference setup](../rl-reference-setup.md) or use an interpreter with
MuJoCo 4.1.0, MuJoCo Warp 4.1.0 and Warp 1.20.1 already installed. In the
latter case set `POLLEN_PYTHON` to that interpreter and `WARP41` to an empty
string. The runner uses NVIDIA device 0. The measurements below used
an RTX 3090 with driver 595.71.05 and
NVCC 13.4.92. Set `nvcc` to the absolute path of that compiler to pin it.

```bash
compiler="$PWD/target/msl-fast/rumoca"
msl="$PWD/target/msl/ModelicaStandardLibrary-4.1.0"
nvcc=nvcc
run=$(mktemp -d)
echo "Replay outputs in $run"

compare_microduck() {
    local out=$1
    shift
    nix develop .#ci-template-cuda --command env \
        MUJOCO_GL=disable PYTHONPATH="$WARP41" \
        cargo xtask verify microduck-cuda "$compiler" "$msl" "$out" \
        --nvcc "$nvcc" --compare-warp --python "$POLLEN_PYTHON" "$@"
}

compare_microduck "$run/free" --free-scaling
cat "$run"/free/free-*/scaling.tsv
```

### Free-flight scaling

The [Rust replay](../../../crates/rumoca-exec-cuda/examples/microduck_free.rs)
times fixed groups of 24, 4 and 1 ticks per launch. For `selected` it first
measures each divisor of 24 five times, then
[`sequence::select`](../../../crates/rumoca-phase-schedule/src/sequence.rs)
partitions the ticks using median cost per launch. This choice controls
where to split a known sequence. The kernel arithmetic stays fixed. Each
`rumoca-*.plan` records the selected spans. All five 1,024-world trials
chose one launch. At 8,192 worlds three chose one launch and two chose
two 12-tick launches.

To also tune register pressure for the native GPU, use a fresh output directory.

```bash
compare_microduck "$run/tuned" --free-scaling --launch-bounds
cat "$run"/tuned/free-*/launch-bounds.tsv
cat "$run"/tuned/free-*/scaling.tsv
```

Each grid size starts with the unmodified compiler default and a
`threads-only` control declaring the sequence entry's 32-thread block size.
The [scheduler](../../../crates/rumoca-phase-schedule/src/worksharing.rs)
uses device limits, compiled resource counts from both controls and the grid
tail to propose minimum blocks per SM that can reduce the estimated wave
count. These appear as numeric values in the `launch_bound` column. It assumes
four register partitions per SM, eight-register allocation units per thread,
a 255-register limit and 128-byte shared-memory allocation units. The report
records actual driver occupancy and resource use for each build. Local memory
includes stack storage. Each distinct bound compiles once across both grids.

Each candidate, including the default, runs ten warmed calibration samples
with 24 ticks per launch. The replay starts from reset for every prefix of
length 1 through 24 and checks all worlds against the archived output.
The lowest median time per tick wins, with ties favoring the default.
`launch-bounds.tsv` identifies the chosen cubin by SHA-256. All five
paired trials then use that cubin for every fusion width. Calibration samples
are excluded from `scaling.tsv`. The historical measurements below used
the default build.

Times are median microseconds per batch step. Speedup is the median of
five paired Warp/Rumoca time ratios with alternating run order. Each pair
uses ten warmed CUDA event samples per implementation. The paired median
can differ from dividing the two displayed medians.

| Worlds | Warp `nconmax/njmax` | Warp | Rumoca, 24 ticks | 4 ticks | 1 tick | Selected | Selected speedup |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1,024 | 1/8 | 207.185 | 18.901 | 20.715 | 25.984 | 18.901 | 11.0361× |
| 1,024 | 0/0 | 163.147 | 18.901 | 20.715 | 25.984 | 18.901 | 8.6463× |
| 8,192 | 1/8 | 606.080 | 124.352 | 130.304 | 151.508 | 125.269 | 4.8372× |
| 8,192 | 0/0 | 546.389 | 124.352 | 130.304 | 151.508 | 125.269 | 4.3723× |

Against the zero-capacity control at 1,024 worlds, one tick per launch
gave 6.2824× and 24 ticks gave 8.6346×. The difference measures the
benefit of batching ticks on this fixed input. A controller that needs
fresh observations between actions limits how many ticks can be grouped.

The [Warp replay](../microduck_gate/warp_replay.py) runs Newton with
collision detection disabled. The second control removes all contact and
constraint capacity. Both controls use the same Rumoca timings. Warp must
report zero contacts at every tick. The comparison checks the first world's
24 position and velocity frames against Warp with absolute tolerances of
`1e-5` and `1e-4`. The bitwise check above is against the archived Rumoca
trace. The scaling diagnostic leaves the two-scene speed gate unevaluated.

### Prescribed contact from the archive

This comparison requires the original external `microduck-newton` directory,
its sibling `microduck-mujoco` and a compatible NixOS runtime on an RTX 3090.
The free-motion tarball alone lacks the contact artifacts. The
[archive checker](../../../crates/xtask/src/benchmark_cmd/microduck_cuda/archive.rs)
pins the SHA-256 digests of the host, SM86 cubin, reference driver, fixtures
and traces. It runs the historical executable and cubin directly. Changes
to the current compiler cannot affect that candidate's code.

The environment settings below belong to the external executable. Use a
new output directory for the trace pass and reuse it for timing. The host
checks for the presence of its trace variable, so unset it for timing.

```bash
(
    set -e
    archive="$HOME/.local/share/rumoca-trainer/hobie-optimization/microduck-newton"
    export RUMOCA_FUSED_CONTACT=1 MICRODUCK_PROBE_CONTACT=1
    export RUMOCA_POSE_STAGE=1 RUMOCA_SEQUENCE_SIZE=24
    export RUMOCA_REPLAY_TRACE=1
    compare_microduck "$run/contact" --archived-contact "$archive" --archive-trace
    unset RUMOCA_REPLAY_TRACE
    compare_microduck "$run/contact" --archived-contact "$archive"
)
```

Each world has one prescribed contact with four constraint rows. The
archive host checks every lane's status and compares the states of the
first, middle and last lanes. The CSV must match all 25 archived frames
including the initial state. Timed runs check the final state. Warp's
first-world position, velocity and acceleration errors are checked against
the archived bounds. The runner leaves traces, candidate timings and Warp
logs in `contact-1024/` and `contact-8192/` beneath `$run/contact`.

| Worlds | Archive µs per batch step | Warp µs per batch step | Median paired speedup |
|---:|---:|---:|---:|
| 1,024 | 63.041 | 329.707 | 5.2711× |
| 8,192 | 518.338 | 944.405 | 1.8274× |

There are five alternating pairs. The historical host keeps six timed
samples per pair and Warp keeps ten, each after two warmups.

## Earlier free-motion measurements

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
