# GPU robot dynamics review draft

Build the nine-page paper with TeX Live. Run the following in this directory.

```sh
mkdir -p build
pdflatex -halt-on-error -output-directory=build paper.tex
pdflatex -halt-on-error -output-directory=build paper.tex
```

The draft reports the December 26, 2026 RTX 3090 measurements.
It is a snapshot of the experimental builds. The repository also contains
newer changes. Rerun the acquisition on the publication revision.

## Inspect the evidence

- Table 2 and Figure 4 use `data/{agibot,microduck}-samples.tsv` and the
  corresponding `-rates.tsv` files. The primary modes are `warp_default`
  and `rumoca_nondeterministic`. Group durations by task, width, seed,
  engine order and mode. Take the median of five before computing rates.
  For each seed take the geometric mean of both order ratios. The table
  gives the geometric mean across seeds. The intervals use the seed
  bootstrap in `cargo xtask verify training-study`.
- Table 3 uses `data/*-errors.tsv` at 8,192 worlds. Group the rewards by
  task and update. Average `rms_delta` across the two comparisons ending
  in `-first` and across seeds. Compute each within-engine average from
  the corresponding `-repeat` rows. Take the largest cross-engine
  `max_abs_delta` separately.
- Table 4 uses `data/g1-{development,validation}-{1,4096}.tsv`. Take
  the median seconds per call within each engine, case and block. Use
  the geometric mean over blocks. Divide world count by this time for
  throughput. The split deployment is recorded in `g1-deployment.toml`.
  The two stages together had binary identifier
  `f5df2eb10c74e90d35f67348c9056aadfff45047886de3cbc9005470afc18505`.
  The pinned NablaEngine library SHA-256 was
  `2e3a6c7cea234da89f046f4dfb3d6cfaa49e8a6f09a823d452f99ae86ff605e4`.
- Table 5 uses `g1-ppo-samples.tsv` and `g1-ppo-rates.tsv`. Keep
  series A and B separate. For each width, seed, block and engine,
  divide `transitions` by the median of the five `wall_seconds`.
  Each pair of reversed blocks then contributes one log ratio. Use
  the estimator above with NablaEngine in the denominator. The
  starting network was fixed. The eight seeds vary the sampling stream.
  A compares the first build on CPU cores 12–17. B uses revised
  projection and Cholesky helpers on cores 16–17 with GPU monitoring.
  A later replication (C) uses B’s physics, the same core affinity and
  a shared fused ELU and bias pullback on both arms. C is supplied for
  follow-up analysis. Table 5 reports the two earlier series. All three
  use the launch settings in `g1-deployment.toml`. Compare backends
  within a series. Hardware load changed between acquisitions.
- `g1-ppo-inputs.tsv` identifies the starting tensors, external library,
  captured references and compiled modules. `g1-ppo-checks.tsv` records
  matched SHA-256 digests, including a digest of the whole list of 379
  files. The two backends in all three series gave the same list for the
  same width and seed. The summary also records the reward, falls,
  maximum parameter change and flag count checked across all 40 timed
  samples for each width and seed.
- Figure 5 uses `g1-ppo-profile.tsv`. An independent Nsight Systems
  run kept two updates after two warmup updates. Starting at the third
  sampling launch, group the GPU kernel events by function and sum
  their durations. The matrix group includes Kernel2 and the Ampere
  SGEMM kernels. The gray segment adds the ELU and bias rows. These
  percentages exclude host overhead and unscheduled time.
- Table 6 transcribes the four endpoint checks in
  [the solver and contact sensitivity study](../robot-comparisons.md#g1-solver-and-contact-sensitivity).
  The three-engine trajectory check failed. Do not infer a Warp speedup
  from that study.
- `g1-search.tsv` describes a separate tuning experiment. Row zero
  is its reference. The result in Section 3 uses the smallest
  `duration_ratio` among rows with a nonzero trial number.

The [AgiBot and MicroDuck protocol](../paired-training.md),
[G1 PPO protocol](../unitree_g1/README.md) and
[G1 protocol](../robot-comparisons.md#g1-validation-protocol)
describe the raw captures required for a fresh run. The small tables
here let reviewers check summary calculations. They do not include
model weights, binaries, proprietary assets or the full replay tensors.
