# GPU robot dynamics review draft

Build the eight-page paper with TeX Live. Run the following in this directory.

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
- Table 5 transcribes the four endpoint checks in
  [the solver and contact sensitivity study](../robot-comparisons.md#g1-solver-and-contact-sensitivity).
  The three-engine trajectory check failed. Do not infer a Warp speedup
  from that study.
- `g1-search.tsv` describes a separate tuning experiment. Row zero
  is its reference. The result in Section 3 uses the smallest
  `duration_ratio` among rows with a nonzero trial number.

The [PPO protocol](../paired-training.md) and
[G1 protocol](../robot-comparisons.md#g1-validation-protocol)
describe the raw captures required for a fresh run. The small tables
here let reviewers check summary calculations. They do not include
model weights, binaries, proprietary assets or the full replay tensors.
