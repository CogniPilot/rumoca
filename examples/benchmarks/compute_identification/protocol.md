# Compute identification experiment

The primary endpoint is time lost to the scheduler's choice on new shapes.
The secondary endpoint is accuracy in nanoseconds. These probes exercise
one strided map with an adjustable dependency chain. They cannot establish
performance on a solver, a training run, or arbitrary GPU kernels.

## Design

Compile a single Modelica chain with separate binary32 multiply and add.
Time each legal mapping on the same device and inputs. Verify finite,
bit-identical results for every mapping before timing. Run two or more
independent acquisitions, keeping the GPU free from other compute jobs.
Publish the device limits, precision, generated kernel resources, toolchain,
sample order, launch count per interval and clock trace. Include all intervals
from completed, valid runs. In each acquisition use the median of 11 CUDA
event intervals per layout divided by the launch count. A graph interval
includes serialization between repeated launches of that kernel. Exclude
host work, allocation and transfers.

Assign **whole** (groups, points, depth) workloads to sets in this order.
All depths, launch geometries and repetitions of a given shape stay together.

1. Test if the group count is 7 or 8192, or the point count is 35 or 129.
2. Otherwise validate if there are 257 groups or 31 points.
3. Fit on the remainder.

This gives 112 fit, 48 validation and 120 test cases per acquisition.
Use the first acquisition's fit portion for coefficient estimation, validation
for model selection, and keep test timings sealed until the decision rule is
fixed. Report transfer to repeat acquisitions with the original coefficients.
Keep a separate solver check to test transfer across kernel families.

## Comparisons

Compare the raw resource model, calibrated parametric model, single hidden
layer regressor and resource model with a learned residual. Use the same
timings and candidate set. The fixed control is the single mapping with the
lowest geometric mean slowdown across **fit** workloads. Break equal
scores in candidate order. For each workload divide the measured time of
the chosen mapping by the best measured time among eligible mappings.
Report geometric mean, median, 95th percentile and worst slowdown, plus
absolute percentage errors across all layouts. Measure fitting and scoring
cost separately. Prefer the lowest validation geometric mean slowdown.
A repeated run estimates sensitivity to clock drift and measurement noise.
It does not increase the number of independent workloads.

## Reproduce the CUDA comparison

Use an empty directory and a compiler built from this checkout. The first
loop needs a CUDA device. For offline replay, set `out` to the directory
containing the three captures and skip that loop.

```sh
out="$(mktemp -d)"
for n in 1 2 3; do
  cargo xtask compute identify --device cuda --compiler "$RUMOCA" \
    --output "$out/device-$n" --repeats 11 --capture-only
done
cargo xtask compute fit --input "$out/device-1" --output "$out/validation" \
  --compiler "$RUMOCA" --diagnostics
```

Review `summary.tsv` and the fit-only axis holdouts in `residuals.tsv`.
After freezing the estimator, score all three captures with one fit.

```sh
cargo xtask compute fit --input "$out/device-1" --output "$out/final" \
  --compiler "$RUMOCA" --diagnostics --test \
  --replay "$out/device-2" --replay "$out/device-3"
cmp "$out/validation/model.toml" "$out/final/model.toml"
```

The generated host tests also run offline with the same Rust toolchain.

```sh
(
  cd "$out/final"
  rustc --edition=2024 -O --test generated/main.rs \
    --extern rumoca_phase_schedule=librumoca_phase_schedule.rlib -o service-tests
  ./service-tests
)
```

## Replay compiled kernels offline

For different builds of the same stage, see [compiled stage timing](footprint/README.md).
This separate experiment compares a measured anchor, a Modelica instruction
count estimate and a learned correction on held-out schedules.

## RTX 3090 map results

Three acquisitions used 82 SMs, 32 lanes per warp, driver 595.71.05,
NVCC 13.4.92 and `sm_86` with `--fmad=false`. The probe used 13 registers per
thread, zero shared bytes and zero local bytes. The 11 layouts rotated one
position per round. Each interval contained 32 launches below 4,096 items
and eight otherwise. At 90% or higher GPU utilization the sampled clocks
were 1,980–1,995 MHz on the SMs and 9,501 MHz on memory. The estimator used
the unchanged `rtx3090.toml` assumptions of 1.9 GHz and 1,000 ns dispatch.

The loop contains an integer-to-float conversion of its 64-bit counter
(`I2F.S64`). That instruction alone does not establish which pipeline
limits throughput. `ChainGrid` prices a second case in which scheduler
partitions contend for service. It separates the final wave, counts setup
for warps that exit immediately, and estimates the extra memory pressure
when several strided teams share a warp. The fit learns the weight of
the log time ratio between this case and the original resource model.
The direct neural projection and the raw resource control stay unchanged.

The table gives geometric mean slowdown, 95th percentile and worst
slowdown across workloads, then mean and 95th percentile absolute
percentage error across all layout times. Median slowdown was 1.00000
for every row. Validation on capture 1 selected the hybrid. Runs 2 and 3
reused the coefficients from capture 1.

| Split | Estimator | Geomean | p95 | Worst | MAPE | p95 error |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Validation 1 | Parametric | 1.00619 | 1.03571 | 1.06250 | 4.58% | 12.60% |
| Validation 1 | Hybrid | 1.00588 | 1.03571 | 1.06250 | 4.41% | 12.10% |
| Test 1 | Parametric | 1.01163 | 1.06763 | 1.14502 | 5.27% | 16.00% |
| Test 1 | Hybrid | 1.01131 | 1.07076 | 1.15210 | 5.17% | 15.67% |
| Test 2 | Parametric | 1.01276 | 1.07018 | 1.22344 | 5.40% | 16.95% |
| Test 2 | Hybrid | 1.01197 | 1.07285 | 1.26757 | 5.28% | 15.96% |
| Test 3 | Parametric | 1.01203 | 1.07018 | 1.18283 | 5.49% | 17.01% |
| Test 3 | Hybrid | 1.01230 | 1.07051 | 1.24718 | 5.39% | 16.51% |

The earlier parametric basis from `1f590fb0e` had 2.60–2.78% excess time
and 8.35–8.65% MAPE on the same test captures. The earlier hybrid had
2.05–2.19% excess time and 8.13–8.35% MAPE. Some individual choices
regressed. For example, the worst hybrid slowdown on capture 2 rose
from 1.237 to 1.268. In `paired.tsv`, all three 95% bootstrap intervals
for hybrid versus the revised parametric model included zero. These
30 shape families do not resolve a speed advantage for the neural residual.

The median of 31 host trials for the final fit was 2.28 ms for the
parametric model and 4.63 ms for the hybrid including its parametric fit.
Building 528 feature vectors took 0.76 ms and ranking 48 workloads using
the hybrid took 0.15 ms. These machine-dependent host times exclude
compilation and device sampling.

## Portable timing comparison

The [opt-in timing experiment](ablation/README.md) uses CPU maps or Lab
profiles to test parametric and neural corrections on held-out sizes. It
scores completed durations separately from the CUDA mapping experiment.
