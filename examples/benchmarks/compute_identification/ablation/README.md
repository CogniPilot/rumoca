# Timing prediction on unseen sizes

This opt-in experiment checks whether a residual neural network improves the
same calibrated parametric fit. It reads primitive measurements, prints a
tab-separated report to stdout and leaves placement and stored profiles
unchanged. Run from the repository root.

## Collect a native CPU comparison

```sh
cargo run --release --locked --manifest-path crates/rumoca-lab/Cargo.toml \
  --no-default-features --features hardware --example compute_ablation -- \
  --rounds 3
```

Each acquisition uses the warmed Lab processor timer and the generated
binary64 Modelica chain at depths 1, 4, 16 and 64. At each power of two from
32 through 32768, train on multiples 1, 1.25 and 1.5 and withhold 1.75.
Include 65536 in training. The 34 training sizes per depth run before the
11 withheld sizes. Order within each phase is shuffled deterministically.
A full map sweep takes one input through all dependent updates at each point.
The default three acquisitions produce 44 distinct held-out size/depth pairs.
Keep other workloads quiet and record CPU affinity, clocks, hardware and
toolchain when comparing runs.

## Replay independent Lab captures

```sh
cargo run --release --locked --manifest-path crates/rumoca-lab/Cargo.toml \
  --no-default-features --features hardware --example compute_ablation -- \
  --profile /tmp/first.json --profile /tmp/second.json --profile /tmp/third.json
```

Use independently collected Lab hardware profiles with matching host metadata
and processor or device arrays. The first file supplies training durations.
Later files supply only held-out durations. In ascending size order, withhold
indices 1, 4, 7 and so on, starting at zero, retaining the largest size and at
least five training sizes. The harness reports how many layouts have too few
sizes to compare. It rejects repeated paths, changed hosts and missing test
sizes. Verify that the files represent distinct acquisitions on the same
physical hardware, runtime and precision.

Each fit covers one operation and layout. CPU sweep time is the measured
per-item duration multiplied by the actual access count. Device and transfer
rows use ready time including the host wait for completion. A GPU kernel
timestamp, a single dispatch with a wait and a batch with one final wait
measure different work. Keep those series separate.

## Replay a custom split

Replace the profile options with `--input /tmp/measurements.tsv`. Supply five
whitespace-separated columns without a header. Lines beginning with `#` are
comments.

| Column | Meaning |
| --- | --- |
| Route | One runtime and device, such as `native`, `v8`, `gpu`, `upload` or `readback` |
| Layout | A stable identifier for the kernel, precision and mapping |
| Split | `train` or `test` |
| Count | Positive work units, such as mapped elements or transferred bytes |
| Duration | Positive completed wall milliseconds for that count |

Repeat a row for each acquisition. Keep all repetitions of a size together.
Each route/layout needs at least five different training sizes bracketing
every test size. Exclude no valid completed intervals. A zero or nonfinite
measurement invalidates the comparison. If a timer rounds a short operation
to zero, acquire longer batches and divide by the number of repetitions.
Use the same synchronization boundary for both sets.

## Interpret the report

* `endpoints` uses the Modelica `WorkloadFeatures` setup and throughput
  estimated from the two training endpoints. `physical` uses the workstation
  `MapFeatures` model for contiguous maps. The latter's raw prediction uses
  the model's launch and issue assumptions independently of measured
  durations. Its fitted features also account for L2 pressure.
* The Linux CPU probe reads the allowed cores' private L2 capacities using the
  workstation detector. On mixed or unknown geometries the physical comparison
  is skipped. For a replay, supply the measured value from the captured host
  with `--l2-bytes`. CPU maps use `native`, `v8` or `cpu` and `depth_D`.
* GPU maps use `gpu` and `width_W_depth_D` for contiguous binary32 work.
  Supply `--gpu-l2-bytes`, `--gpu-width` and `--gpu-resident-lanes` together
  only when occupancy is known for that kernel and width. The physical model
  scales the binary64 cache coordinate to preserve the fraction occupied by
  binary32 streams. Generic WebGPU adapter metadata cannot establish occupancy.
* `prior_pct` scores the raw prediction. `linear_pct` interpolates the two
  nearest training medians. `parametric_pct` adds calibrated log-linear
  weights. `hybrid_pct` corrects that same fit with the fixed hidden layer
  and learned residual weights. Both calibrated methods fall back to linear
  interpolation outside the two neighboring durations.
* The inner validation split holds out every odd interior training index
  and picks regularization from 0.001, 0.03 and 1 using only the parametric
  model. Refit on all training sizes before applying the correction at the
  same penalty. The external test set never tunes the fit.
* Each distinct test size contributes its median completed duration once.
  The score is `100 × (exp(mean(abs(log(predicted / measured)))) − 1)`.
  Totals weight sizes equally across the included layouts. Check coverage
  before comparing totals from different bases.
* `residual` compares hybrid and parametric errors. The default `--tie-pp 1`
  marks differences within one percentage point as `unresolved`, including
  equal timer ticks. This descriptive tolerance carries no confidence
  guarantee. Inspect multiple acquisitions and report variability before
  claiming improvement. Scheduling decisions require independent task-level
  checks, including transfers and synchronization.
