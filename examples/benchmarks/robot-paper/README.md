# GPU robot dynamics review draft

Start with the [current acquisition protocol](STUDY.md) for the three
robots and two training methods. The [RTX 5090 handoff](RTX-5090.md)
contains the commands for a second machine.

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
  a shared fused ELU and bias pullback on both arms. These three use
  `g1-deployment.toml`. Replication D uses `g1-cached-panels.toml` for
  Rumoca and the same arithmetic-aware projection on both learners. The
  learner keeps the tensor-core path when cuBLAS selects TF32. With
  4,096 worlds, D measured 464,251 transitions/s for Rumoca and 437,465
  for the NablaEngine backend (1.061×, paired 95% interval 1.047–1.080).
  With one world the corresponding rates were 1,330 and 1,251 (1.063×).
  Replication E kept D’s learner and used the scheduler selection
  in `g1-jacobian-cache.toml`. It stores the leading 12 groups in shared
  memory and reads any remaining groups from the full Jacobian.
  At 4,096 worlds E measured 517,001 versus 472,089 transitions/s
  (1.095×, paired 95% interval 1.071–1.114). At one world it measured
  1,333 versus 1,242 (1.074×, 1.066–1.082).
  Replication F retained E’s launch policy and enabled compact Integer
  deployment. Two identical collision lookup tables fell from 16,064
  to 2,008 bytes in total. At 4,096 worlds F measured 530,894 versus
  482,643 transitions/s (1.100×, 1.092–1.107). At one world it measured
  1,326 versus 1,222 (1.085×, 1.057–1.107). All 16 trajectory manifests
  still matched E. Those intervals measure the difference between
  backends, so the change from E to F needs its own paired experiment.
  Replications G and H use CPU cores 12–17 and share the same learner.
  G permits warp votes on common decisions and leaves the consumer
  register budget to the compiler (`g1-votes.toml`). H also drops the
  producer's minimum block count and buffers its full queue
  (`g1-paired.toml`). Across 4,096 worlds, G measured 495,725 versus
  449,687 transitions/s (1.102×, paired 95% interval 1.101–1.104).
  H measured 495,602 versus 447,181 (1.108×, 1.104–1.112). The
  corresponding one-world ratios were 1.119× and 1.122×. The two
  Rumoca rates at full width are almost identical. Neither series
  times the separate simulator-gradient learner.
  Replication I uses the same cores and learner as H. Its separate
  18-build search selected `g1-packet.toml`. At 4,096 worlds, Rumoca
  measured 502,887 transitions/s and NablaEngine measured 444,940
  (1.130×, paired 95% interval 1.127–1.133). With one world, the rates
  were 1,480 and 1,295 (1.142×, 1.140–1.146). These short PPO runs
  checked update throughput. Both engines recorded two falls per
  world over the six updates. No walking threshold was tested.
  J repeats I with one optimizer worker per concurrently compiled
  stage. Repeated builds now produce identical instruction hashes for
  both stages on this toolchain. J measured 503,913 versus 445,817
  transitions/s at 4,096 worlds (1.130×, paired 95% interval
  1.129–1.132) and 1,468 versus 1,290 at one world (1.139×,
  1.132–1.144).
  Table 5 reports A and B. C through J are follow-ups. Compare backends
  within a series. Hardware load and the shared learner changed between
  acquisitions, so cross-series differences cannot isolate a layout effect.
- `g1-ppo-inputs.tsv` identifies the starting tensors, external library,
  captured references and compiled modules. `g1-ppo-checks.tsv` records
  matched SHA-256 digests, including a digest of the whole list of 379
  files. The two backends gave the same list for the same width and
  seed across all ten series. The summary also records the reward,
  falls, maximum parameter change and flag count checked across the
  20 timed samples per series, width and seed.
- `g1-paired-search.tsv` records the separate 16-build tuning run for H.
  Each proposal in trials 1–15 uses only earlier measurements. The input
  set comprises three fixed fixtures at each width and six intervals
  from a separate rollout with seed 991. The reference in row zero uses
  `g1-jacobian-cache.toml`. The mass product codes 0, 1 and 2 mean packed,
  sparse panels and cached panels. The two predicted time fractions
  sum to `predicted_ratio`. The measured ratio uses the uninterrupted
  graph with interleaved reference replays. Trial 12 measured 0.9353
  against that reference with worst fixture 0.9527. This is the cost of
  the physics section on tuning inputs. Use the separate PPO measurements
  for training throughput.
- `g1-packet-search.tsv` records the tuning inputs, predictions and
  outcomes for I. Use [the rollout protocol](../unitree_g1/README.md#calibrate-with-a-policy-rollout)
  with the same seed 991 calibration and reference as H. The search
  added lane-local update fusion and aligned compact stores with one,
  two or four columns. Trial 13 combined the best isolated changes to
  each stage. Trial 16 also changed the queue size. Its predicted time
  ratio was 0.9233, the measured ratio was 0.9205, and the slowest
  relative fixture was 0.9481. Trial 17 was predicted to improve on
  trial 16 but measured 0.9264. Selection used observed complete graph
  timings and required no regression on any tuning fixture. The
  independent PPO test used the winning binary for both grid sizes.
- `g1-heldout-plans.tsv` gives the 64 schedules used to test time
  prediction. The first 18 are the tuning sequence for I. We fixed
  the remaining 46 before timing them. Trials 18–51 sample a broader
  range of schedules and 52–63 vary the incumbent locally. We fit
  the estimator once per calibration budget, using trials with index
  less than `calibrated`. Compare both budgets on trials 32–63.
  The files `g1-heldout.tsv`, `g1-heldout-grids.tsv` and
  `g1-heldout-resources.tsv` report pooled graph durations relative
  to trial 0, predictions for each deployment size and stage resource
  counts. Only the diagnostic `compiled_ratio` uses measured resource
  counts for unseen trials.

  | Calibration builds | Mean absolute percentage error | Correctly ranked pairs | Chosen trial | Time above best |
  | ---: | ---: | ---: | ---: | ---: |
  | 18 | 2.75% | 429/496 | 63 | 2.56% |
  | 32 | 1.75% | 444/496 | 61 | 0.17% |

  Predicting the reference time on every trial gives 7.21% error.
  Trial 52 has the lowest observed time in this subset. For the 12
  nearby schedules the two fits rank 50 and 60 of 66 pairs correctly.
  These results test schedule transfer on the same GPU, model and
  calibration scenes. A small measured timing difference can fall
  within run-to-run variation. The holdout measures the simulator
  graph alone. Use the separate series above for PPO throughput.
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
