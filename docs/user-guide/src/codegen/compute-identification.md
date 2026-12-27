# Calibrate a CPU or GPU before deployment

The same equation can run faster with a different number of workers or a
different processor. Rumoca can time small workloads on your machine, fit a
cost model and use it to rank choices for a Modelica graph. This experimental
workflow estimates execution time. It cannot bound the worst case.

Choose the measurement that matches your decision.

| `--device` | Decision | What the probe measures |
| --- | --- | --- |
| `cuda` | How many lanes and threads should a map use? | Binary32 pointwise arithmetic at different batch sizes and launch layouts |
| `cpu` | Which cores and memory access patterns merit a closer look? | Linux CPU affinity, cache access and binary64 maps |
| `workstation` | Is moving a stage across the host link worthwhile? | Binary64 CPU and GPU maps, host memory access, uploads and downloads |

## Measure once

Run from the repository root. For CUDA, use the `nix develop .#ci-template-cuda`
shell on a machine with a working NVIDIA driver. Select the desired device
with `CUDA_VISIBLE_DEVICES`. Close competing workloads and keep the power
settings you expect to use in deployment. The following commands use a
compiler built from this checkout and a fresh directory for each result.

```bash
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
RUMOCA="$(realpath "${CARGO_TARGET_DIR:-target}/msl-fast/rumoca")"
out="$(mktemp -d)"
cargo xtask compute identify --device cuda --compiler "$RUMOCA" \
  --output "$out/gpu" --repeats 11 --capture-only
```

The recording includes the hardware description and the raw measurements.
Keep the whole directory. Without `--capture-only`, identification also
writes a fit under `fit/`. To check compilation away from the device, use
`--compile-only --cuda-arch sm_86` in place of `--capture-only` for an
RTX 3090. A compile-only run has no timing evidence.

## Price a graph offline

Fit the recording and estimate two dependent maps in 64 copies of the
[RowPipeline example](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/cuda_map_stages/RowPipeline.mo).
The first map combines each row of a matrix. The second uses those results
and the original matrix. Both maps have 64 rows per copy.

```bash
graph=examples/benchmarks/cuda_map_stages/RowPipeline.mo
cargo xtask compute fit --input "$out/gpu" --output "$out/layout" \
  --compiler "$RUMOCA" --modelica "$graph" --worlds 64
```

Open `layout/summary.tsv` under the output directory. For each workload,
the slowdown is the measured time at the recommended layout divided by
the time of the best measured layout. A value of 1.05 means the choice
cost 5% extra time. Compare the geometric mean and the 95th percentile.
A small average error in nanoseconds can still select the slower layout.

The fit compares a fixed layout, a parametric predictor, a neural predictor
and a hybrid that learns the residual of the parametric estimate. Use
`model.toml` to inspect the selected method. The CUDA study uses the
clock and dispatch assumptions in
`examples/benchmarks/compute_identification/rtx3090.toml` by default.
Pass a numeric TOML file with `--profile` to change those assumptions.
The device measurements and the assumed operating point both matter.

For eligible maps the fit emits a `[cuda_maps]` table in `cuda_maps.toml`.
Review the table and merge its settings into your CUDA target's
`target.toml`. Keep the rest of the target, including its templates.
Recompute the table after changing the graph, batch width or device.
Measure the resulting program and check its outputs before using the
schedule. The probe does not time the full robot or its policy update.

## Tune a coupled pair of CUDA stages

The [G1 example](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/unitree_g1/README.md#tune-the-solver)
shows how to measure the stage that constructs a mass matrix together with
the stage that consumes it. This experiment fits its cost model on checked
runs of that specific graph. The chain probe above cannot predict how often
a contact solver will reuse a matrix.

For an eligible tree deployment, `mass_product` in `[cuda_maps.pair]` selects
how each warp reads a symmetric mass matrix.

| Setting | Work per matrix–vector product |
|---|---|
| `packed` (default) | Read the stored triangle and its reflection for every column. |
| `sparse_panels` | Skip columns outside the combined structural support of the warp's rows. |
| `cached_panels` | Apply the same skips and retain the first panel's coefficients across iterations. |

The sparse settings require an ordered parent table and a producer that
checks the ancestry of the rows it writes. A branching tree can have zero
entries between limbs. A serial chain can keep every column. A warp that
owns even one fully coupled row still needs all columns. The factorization
keeps its full triangle because constraints and elimination can introduce
additional entries.

Check the generated register count and the measured time. Reuse can help
a long solve and cost more on a short solve. Include both batch sizes when
you need one target to serve both, then verify on separate inputs.

### Tune active blocks on the compiled kernels

For the coupled launch, `min_blocks_per_sm` gives the CUDA compiler a
register budget through launch bounds. The runtime can also limit how
many blocks share a streaming multiprocessor (SM) while keeping the
compiled instructions fixed. Both settings are arrays in producer,
consumer order under `[cuda_maps.pair]`.

For example, keep `min_blocks_per_sm = [12, 12]` and add
`max_blocks_per_sm = [10, 0]` to the same pair. The runtime reserves
the smallest amount of dynamic shared memory that permits at most ten
producer blocks per SM. A grid of ten blocks or fewer already satisfies
this limit and needs no reservation. Zero leaves the consumer unrestricted.
Omit `max_blocks_per_sm` to use the original launches. The driver reports
an error if a required ceiling is unreachable within the kernel's existing
shared memory allowance.

Add `--profile-residency` to the G1 `--tune` command to identify these
limits on the GPU you will deploy to. Calibration varies one stage at a
time and records intact graph times. The Modelica model predicts the
change in graph duration from the number of waves, their final partial
wave, scheduler load and each stage's share of time. The tuner replays
the proposed pair and the original on the same binary. Check
`residency-verification.tsv` for the decision. Use the resulting
`deployment.toml` on a separate rollout before accepting a speedup.
Changing occupancy can change the order of floating-point atomics in
other graphs. This experiment requires bitwise replay on the supplied
fixtures and leaves the reduction algorithm unchanged.

## Check a CPU and GPU together

Use these commands on Linux in the same shell. The calibration uses the
current affinity. Add `--cpus 12-17` to `identify` only if those logical
CPUs are available to your process and are the deployment cores. Use
`--device cpu` for a CPU-only measurement and omit the placement steps.

```bash
cargo xtask compute identify --device workstation --compiler "$RUMOCA" \
  --output "$out/machine" --repeats 7 --capture-only
cargo xtask compute fit --input "$out/machine" --output "$out/placement" \
  --compiler "$RUMOCA" --modelica "$graph" --worlds 64
cargo xtask compute verify-placement --input "$out/machine" \
  --output "$out/check" --compiler "$RUMOCA" --repeats 12
```

Inspect `placement/fit.tsv` for the method selected per measurement family,
`placement/cache-curves.tsv` for access time versus working set and
`placement/model-placement.tsv` for the predicted stage and transfer costs.
Follow the input and output locations through the graph. A fast GPU stage
may lose its advantage when the next stage needs the result back on the CPU.

The verification command runs a separate two-stage probe on the measured
machine. It rotates through CPU–CPU, CPU–GPU, GPU–CPU and GPU–GPU in groups
of four. In `check/placement-results.tsv`, `regret_pct` measures the extra
time paid by the selected placement over the fastest measured placement.
The compiler does not automatically move the user's model across devices.

Use validation workloads to choose a model. Repeat the acquisition in a
new directory and pass it to `fit` with `--replay` to check drift. Reserve
`--test` for a frozen selection. If a new device, driver or workload changes
the ranking, collect a fresh calibration and validate it again.
