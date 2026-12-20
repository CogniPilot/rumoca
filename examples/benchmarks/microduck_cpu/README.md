# MicroDuck CPU replay

This benchmark compares Rumoca's generated FMI 3 C with MuJoCo 4.1.0 on a
Binary64 walking replay. Both engines run 64 initial states with 24 recorded
effort inputs per state. The model uses Euler integration, Newton contact
solving, and eight eligible sole spheres. State resets and model loading
happen outside the timed intervals.

## Run

Prepare a clean Rumoca checkout and build the compiler in Nix. For the
published compiler changes, use the revision named on the pull request.
Install the MuJoCo 4.1.0 Linux package, which supplies the C headers and
shared library. The runner uses Clang, LLD, Python 3.10 or later, Linux CPU affinity and
`perf` with access to the user-space cycles and instructions counters.

```sh
nix develop .#ci-template-wasm --command cargo build --locked --profile msl-fast -p rumoca --bin rumoca
python3 -m venv target/mujoco-python
target/mujoco-python/bin/python -m pip install --target target/mujoco-wheel 'mujoco==4.1.0'
nix develop .#benchmarks --command env CC=clang LLD=ld.lld CORES="9 13" \
  PYTHON="$PWD/target/mujoco-python/bin/python" \
  bash examples/benchmarks/microduck_cpu/run.sh \
  target/msl-fast/rumoca target/mujoco-wheel/mujoco target/microduck-cpu 11
```

Choose cores available on the machine. The last required argument is the
core for the same-process benchmark. Supply the executable built from
`27e886ff4` as the fifth argument to reproduce the historical three-engine
rotation and check the two Rumoca replays byte for byte. Supply another
output directory for each run.

The runner checks the fixture hashes, extracts the Modelica library and FMI
headers from a pinned Git revision, and applies the checked-in benchmark
overlay. Each compiler runs the ordinary `--target fmi3` export. The runner
builds the generated Rumoca C and both C drivers with `-O3 -mavx`, ThinLTO,
and floating-point contraction disabled. It links the prebuilt
`libmujoco.so.4.1.0` from the wheel, which has its own build flags. It records
executable and library hashes, tool versions and CPU details with the raw repeats.

The same-process benchmark also runs the replay with each initial state raised
2 m. That run checks for zero contacts and compares positions and velocities
with MuJoCo after every step before measuring free motion.

The report compares paired elapsed times and checks the contact-count
histogram, convergence and final positions and velocities. The separate
processes use 92,160 timed steps per run. Their hardware counters cover the
whole processes, including setup and the native reference validation pass.
The same-process benchmark alternates engine order and measures elapsed
time and thread CPU time separately. Both reports compute the median of
the individual Rumoca/MuJoCo ratios.

## Historical measurement

See [individual timings](results) and the
[linked assembly comparison](results/assembly-comparison.txt).
Recompute the paired statistics directly from the archived rows.
Across 18 separate-process pairs, Rumoca used 7.14% less elapsed time at
the median and was faster in 15 pairs. The 12 same-process pairs show no
measurable difference. The observed median favored Rumoca by 2.18% and
Rumoca was faster in eight pairs.

```sh
python3 examples/benchmarks/microduck_cpu/report.py \
  --historical examples/benchmarks/microduck_cpu/results
```

The ordinary compiler export at source tree
`846fad5b124f7a8d6b322c157b4ae06ef087bcfb` produced a replay trace with
SHA-256 `65ff5130faddb433a41c423c2126465654f576a9aaf30ab90b99bf85de9b0611`.
The optimization preserved the previous Rumoca replay bit for bit.
The observed final numerical differences against MuJoCo were at most
1.78e-15 in position and 3.20e-14 in velocity. Timings varied between
cores and measurement setups.

To inspect the same hot assembly in a new benchmark output, disassemble the
linked replay and the installed MuJoCo library.

```sh
llvm-objdump -d --no-show-raw-insn \
  --disassemble-symbols=rmc_rank_update_57_reads_0_1,rumoca_pure_129,rumoca_pure_51_reads_0,rumoca_pure_227_reads_0_3_b17_1_b18_0_b21_1_packed14 \
  target/microduck-cpu/rumoca/run/replay
llvm-objdump -d --no-show-raw-insn --disassemble-symbols=mju_cholUpdate,PrimalEval \
  target/mujoco-wheel/mujoco/libmujoco.so.4.1.0
```

The assembly table compares the four-row loop bodies, including their back
edges. When checking a rerendered build for equality, ignore linked
addresses and RIP-relative displacements while preserving the opcodes,
register operands and symbolic call targets.

The replay file is little-endian Binary64 and holds the initial positions,
initial velocities, effort series and native final states in that order.
The fixture uses the pinned MicroDuck Web gait data and parameters. Its
MJCF adapts the original model to a free-floating robot, one floor plane and
eight sole spheres. The repository license applies to the benchmark sources.
[MicroDuck Web source revision](https://github.com/CogniPilot/microduck_web/tree/f567b8c452d5c759436a568ffad5632dc1046916).
[Upstream license](https://raw.githubusercontent.com/CogniPilot/microduck_web/f567b8c452d5c759436a568ffad5632dc1046916/LICENSE).
