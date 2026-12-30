# Compare compiled versions of one GPU stage

Use this offline check to see whether compiled instruction counts improve
a schedule shortlist on a specific deployment. Rumoca compiles
`Rumoca.Compute.Identification.StageFootprint`, `InitializeFit`, `FitStep`
and `PredictStep` to Rust. The host evaluates those functions without
opening a GPU context. The check leaves the live scheduler unchanged.

From the repository root, try the synthetic fixture with a compiler from
this checkout. The output directory must be new.

```sh
out="$(mktemp -d)/replay"
cargo xtask compute replay-footprint --compiler "$RUMOCA" \
  --input examples/benchmarks/compute_identification/footprint/example.tsv \
  --output "$out"
cat "$out/scores.tsv"
(cd "$out" && rustc --edition=2024 --test generated/main.rs -o tests && ./tests)
```

## Replay the measured RTX 3090 example

Substitute [rtx3090-gradient.tsv](rtx3090-gradient.tsv) for `example.tsv`
in the command above. This file records the split gradient stage of one
4,096-world carry update. Each of its 256 launches used one 32-thread
block per world. The builds used nvcc 13.4.92 for SM 86 with
`--fmad=false`. Durations average four warmed updates for the anchor
and the five fitting rows, and six for each of the two held-out variants.

| Predictor | Mean absolute percentage error | Cost of the selected variant above the fastest |
| --- | ---: | ---: |
| Reuse the measured anchor | 11.14% | 12.11% |
| Compiled instruction counts | 9.77% | 1.75% |
| Counts and fitted local traffic | 0.91% | 1.75% |

The fitted model still selected `point_nvcc` over the faster
`triple_nvcc`. The two compiles have identical local traffic features.
Timing the shortlist resolves this tie. This small retrospective test
measures variation within a single stage and launch shape. Validate on
new stages and shapes before using these errors as a scheduling margin.

## Build the input

Copy the header of [example.tsv](example.tsv). Use tabs, nonempty identifiers
without spaces and unsigned 32-bit counts. Take one observation per variant.

| Columns | Meaning |
|---|---|
| `device compiler precision problem stage exposure` | Exact family key. Include GPU, toolchain and floating-point options, workload and input distribution, kernel identity, loop exposure and counting policy. |
| `variant split` | Unique deployment ID within the family and one of `anchor`, `fit`, `holdout`, `forecast`. |
| `blocks threads launches` | Grid blocks, threads per block and launches per timing interval. All three must match the anchor. |
| `resident registers shared_bytes` | Resident block limit per SM for this launch, registers per thread and static plus dynamic shared bytes per block. |
| `slots fp32 int32 shared local global control special` | Instruction slots and seven subsets counted consistently on the compiled entry. The example policy below uses reciprocal and reciprocal-square-root instructions for `special`. |
| `fixed_ns elapsed_ns` | Independently measured fixed component shared by the family and total duration of the interval in nanoseconds. Use zero fixed cost for summed device kernel durations. Use `-` for the elapsed time of a forecast. |

Require one measured anchor and at least one holdout or forecast in every
family. Reserve whole schedules before fitting. Collapse repeated measurements
of a schedule to one median and keep independent repeats for noise estimates.
Measure warmed, equivalent work on the same stream. Verify outputs before
timing. For Nsight Systems use the kernel activity grid dimensions, block
dimensions, register count and shared allocation. Derive residency with the
device occupancy API or the matched `WarpGrid` model. Sum kernel durations
over the same integer launch count for every candidate.

For one NVIDIA entry point, set `cubin` and `symbol` and run the following
reference counter. It counts every decoded slot once, including predicated
instructions and padding NOPs. A class count is a subset, so some slots are
only counted in the total.

```sh
index=$(readelf -Ws "$cubin" | awk -v sym="$symbol" '
  $4=="FUNC" && $5=="GLOBAL" && $NF==sym {print substr($1,1,length($1)-1)}')
nvdisasm -ndf -c -fun "$index" "$cubin" | LC_ALL=C awk '
/^[[:space:]]*\/\*[[:xdigit:]]+\*\//{
 op=($2~/^@/ ? $3 : $2)
 if(op!~/^[A-Z]/)next
 if(op~/^MUFU\.(RCP|RSQ)/) div++
 sub(/\..*/,"",op)
 if(op~/^(FADD|FFMA|FMUL|FSEL|FSET|FSETP|FMNMX|FCHK)$/) fp++
 if(op~/^(I[A-Z]|SHF|LOP|LEA|PRMT|SEL)/) integer++
 if(op~/^(LDS|STS|LDSM|LDSU|LDGSTS)$/) sh++
 if(op~/^(LDL|STL)$/) local++
 if(op~/^(LDG|STG|ATOM|RED)$/) global++
 if(op~/^(BRA|CALL|RET|BSSY|BSYNC|BREAK|YIELD|EXIT)$/) flow++
 n++
}
END{OFS="\t";print n+0,fp+0,integer+0,sh+0,local+0,global+0,flow+0,div+0}'
```

Keep both the source and disassembly for auditing. A static count measures
neither executed instructions nor runtime traffic. Check helper inlining,
dynamic paths and iteration counts before assigning a common exposure.
For a changed unroll factor, different grid, split kernel or new workload,
start another family with its own anchor or use comparable work counts
weighted by expected region visits. The table alone cannot verify those
assumptions. Never use holdout counters or elapsed times as predictors.

## Interpret the replay

The prior scales the variable part of the anchor by the ratio of instruction
slots. The fit uses the existing recursive least squares model with a 0.2
ridge penalty on changes in instruction shares and log residency. It learns
the logarithmic correction to variable time from `fit` rows only. Each
family gets a fresh fit in variant ID order. With no fit rows, predictions
use the prior.

`predictions.tsv` contains the anchor, prior, fitted duration and probe flag
for each holdout or unmeasured candidate. The flag highlights resource or
memory changes. Always time the selected schedule, including cases with
unchanged counts but altered dependencies. `scores.tsv` reports mean
absolute percentage error on holdouts by family. Selection compares the
anchor and holdouts using predicted times, keeping the anchor on a tie.
Regret measures the percentage extra time the selected variant took over
the fastest measured option. Forecasts never enter scores or fit. Recheck
the complete workload for overlap, launch and transfer costs before
making throughput claims.

## Predict another grid size

When the same stage variants have been measured at a different block
count, use their relative timings to estimate the cost of a new grid.
Only the control needs a measurement at the new size for a forecast.

```sh
cargo xtask compute replay-footprint --compiler "$RUMOCA" \
  --input target.tsv --reference-grid measured.tsv --output "$out"
cat "$out/grid.tsv"
```

Use the same TSV format for both files. Keep the problem ID independent
of the block count. For each target family and its measured `anchor`,
supply the same `anchor` and exactly one measured `fit` row per target
`holdout` or `forecast` in the reference file. Keep the family key, variant
IDs, per-variant resource and instruction counts, optional traffic fields,
and fixed cost unchanged. Only the grid size, split and measured time can
change. Use stable build IDs and verify the binaries separately. Matching
counts alone cannot establish that two instruction streams are identical.

The compiled `LaunchCurve` model scales the target control's variable time
by the measured candidate-to-control ratio at the reference grid. It
restores the fixed cost once. `grid.tsv` compares that estimate (`ratio_ns`)
with scaling the candidate's variable time by the number of blocks
(`linear_ns`) and reusing its reference time (`constant_ns`). The target
candidate time appears only as an optional label. A large change in
spill traffic can preclude fitting a local correction. It still permits
a measured grid contrast when that binary's traffic counts match between
the two grids. The usual same-grid
reports are unchanged. Treat this as a diagnostic and measure the chosen
grid, especially across occupancy changes or a different workload mix.

To reproduce a prospective check, use [the 4,096-block measurements](rtx3090-4096.tsv)
as `--reference-grid` and [the 2,560-block measurements](rtx3090-2560.tsv)
as `--input`. Each row averages eight warmed updates in an Nsight Systems
trace on the same RTX 3090. The two programs used the same inputs within
each size. The control used the original pair, solve and reverse placement.
The candidate changed pair prefetch, triangle loading and lane ownership
in the forward and reverse passes. We froze the predictions after measuring
the 2,560-block control and before running the candidate at that size.

| Stage | Predicted ms per update | Measured ms per update |
|---|---:|---:|
| System assembly | 63.137 | 62.502 |
| Forward solve and record | 147.997 | 147.710 |
| Reverse solve | 14.847 | 15.190 |
| Reverse gradient | 88.158 | 88.233 |
| Sum | 314.139 | 313.635 |

Mean absolute percentage error across the stages was 0.89%. Scaling only
by block count predicted 299.333 ms in total. Errors can cancel in the
total, so inspect the stages separately. This check covers one grid
transfer and excludes network fitting and the other parts of the update.
It does not establish an error bound for new stages.

## Rank a serial sequence of stages

Use `--rank-serial` to decide which complete deployment to measure first.
Each variant must identify the same build across all stages. Declare
exactly one deployment context (device, compiler, precision and problem),
one exposure per stage and the same variants and splits for every stage.
Use this mode only for disjoint work on the critical path. Kernel times
cannot simply be added when streams overlap.

The [RTX 3090 captures](serial/) contain 15 physics builds of one G1
box-carry workload at three grid sizes. Each variant is the first 16
hex digits of the CUDA binary's SHA-256 hash. `nvdisasm-1` denotes the
static counts above. Each duration sums all calls to one stage and
averages eight warmed updates in Nsight Systems. We checked that reward,
terminations, active counts and both losses matched the control at each
grid size over all nine updates. This fixture replays one offline study.
It excludes network and task kernels.

```sh
study=examples/benchmarks/compute_identification/footprint/serial
tmp=$(mktemp -d)
for pair in 2560-4096 4096-5632; do
  reference=${pair%-*}
  target=${pair#*-}
  sed 's/holdout/fit/' "$study/rtx3090-$reference.tsv" > "$tmp/fit.tsv"
  cargo xtask compute replay-footprint --compiler "$RUMOCA" \
    --input "$study/rtx3090-$target.tsv" --reference-grid "$tmp/fit.tsv" \
    --rank-serial --output "$tmp/$target"
  head -n 4 "$tmp/$target/serial.tsv"
done
```

`serial.tsv` ranks the control and all alternatives by the sum of
their predicted stage times. A tie favors the control. The `prior`
uses the compiled footprint. The `fitted` model uses any target fit
rows and coincides with the prior in this example. The `ratio` model
requires the reference grid. The ranking excludes target fit rows.
A probe costs one new measurement of a complete deployment. The
control is already measured, so it competes for best time from the
start. Regret reports the percentage extra time of the best build seen
so far over the fastest measured build. A forecast hides the best-time
and regret columns for the entire ranking.

| Reference → target blocks | Prior MAPE | Ratio MAPE | First ratio choice, predicted / measured | Fastest measured |
|---|---:|---:|---:|---:|
| 2,560 → 4,096 | 2.12% | 0.60% | 455.801 / 454.359 ms | 454.359 ms |
| 4,096 → 5,632 | 2.72% | 2.00% | 617.136 / 625.966 ms | 623.655 ms |

The errors average the absolute percentage errors of the four-stage
totals over 14 alternatives. Both rankings tried `df86d61ac9596220`
first. We froze the 5,632-block predictions before timing those
alternatives. The first probe was 0.37% slower than the control there.
Keeping the measured winner gave zero regret after one probe on both
grids. A close prediction is a reason to benchmark both choices.

## Optional local memory correction

When local memory is a suspected bottleneck, append five tab-separated
columns to the header and every input row in this exact order.

```text
loads	load_bytes	spill_stores	spill_loads	loop_loads
```

The first two counts are local load instructions and the sum of their operand
sizes in bytes per thread in the same disassembly. Obtain `spill_stores` and
`spill_loads` in **bytes** from the matching entry's `ptxas -v` report. These
compiler counts differ from runtime traffic and from the stack frame size.
Always provide actual counts. Missing data must remain in a basic replay.

For Ampere disassembly, the example below prints `loads`, `load_bytes` and
`loop_loads` for the same symbol index used above. It marks the union of
intervals from a backward branch target through its branch instruction.
This static heuristic can include non-loop paths and miss indirect branches.
Use one tool version and check instruction suffixes and labels manually.

```sh
nvdisasm -ndf -c -fun "$index" "$cubin" | LC_ALL=C awk '
/^\.[A-Za-z_][A-Za-z_0-9]+:/ { name=$1; sub(/:$/,"",name); label[name]=n+1 }
/^[[:space:]]*\/\*[[:xdigit:]]+\*\// {
  op=($2~/^@/ ? $3 : $2)
  if(op!~/^[A-Z]/)next
  n++
  if(op~/^BRA/) {
    target=$(NF-1); sub(/^.*\(/,"",target); sub(/\).*$/,"",target)
    if(target in label && label[target]<n)last[label[target]]=n
  }
  if(op~/^LDL(\.|$)/) {
    load[n]=1; count++
    bytes+=(op~/\.128/?16:op~/\.64/?8:op~/\.[US]8/?1:op~/\.[US]16/?2:4)
  }
}
END {
  for(start in last)for(i=start;i<=last[start];i++)inside[i]=1
  for(i in load)if(i in inside)loops++
  printf "%d\t%d\t%d\n", count, bytes, loops
}'
```

Extended rows train `StageLocalTraffic` in place of the instruction-share
correction. Its six features are the relative changes per slot of local
instructions, local loads, load bytes, total spill bytes, spill-load bytes
and local loads in backward-branch intervals. The anchor denominator includes
one count to handle absent operations. A normalized change outside [−1, 1]
requires a new measurement. The replay rejects out-of-range fit rows and
returns the unchanged prior with a probe flag for such holdouts or forecasts.
The `correction` column identifies `shares`, `traffic` or `prior`.

For validation, freeze the anchor and mark a whole family of related edits
as holdouts. Refit on the remaining edits, rotate the held-out family and
aggregate errors by schedule. Validate any choice of features again on
fresh binaries. In particular, an unchanged local count can conceal a
change in dependency depth or reuse.
