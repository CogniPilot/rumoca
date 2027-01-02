# MSL Quality Gate

Rumoca's main MSL baseline is the MSL 4.1.0 root-example set selected by
`Modelica.*.Examples.*`. Helper packages under `Examples` such as `Utilities`,
`BaseClasses`, `Internal`, and `Interfaces` are excluded.

Run the gate with:

```bash
cargo xtask verify msl-parity
```

The raw test command is:

```bash
cargo test --release --package rumoca-test-msl --features msl-full-test \
  --test msl_tests balance_pipeline::balance_pipeline_core::test_msl_all -- --nocapture
```

The gate writes the current run to:

- `target/msl/results/msl_quality_current.json`
- `target/msl/results/msl_package_pass_rates.md`
- `target/msl/results/msl_package_trace_accuracy.md`
- `target/msl/results/mls_contract_coverage.md`
- `target/msl/results/omc_simulation_reference.json`

Local full runs also generate OMC compile/flatten reference data in
`target/msl/results/omc_reference.json` unless
`RUMOCA_MSL_SKIP_OMC_COMPILE_REFERENCE=1` is set. CI sets that flag because
cold GitHub runners repeatedly reload MSL for the compile reference; the CI
gate still checks Rumoca stage counts and OMC simulation trace parity.

CI compares the current run against the resolved MSL quality baseline.
`cargo xtask verify msl-parity` downloads the latest promoted
`msl_quality_baseline.json` from the stable `msl-quality-baseline` GitHub
release asset when available, caches it under `target/msl/baselines/`, and
falls back to `crates/rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json`
for offline runs.
The stage checks are cumulative over the fixed root-example denominator:
parse/IR-AST, flatten/IR-flat, DAE/IR-DAE, solve/IR-Solve,
initial-condition solve, and simulation. Increasing an early-stage pass count
is always treated as an improvement; the gate fails when any cumulative stage
count drops below the committed baseline for the same target set.

`msl_quality_current.json` also records release review metadata:

- `omc_version` records the OpenModelica build used for OMC trace parity; the
  quality gate compares the upstream release version and tolerates distro
  package rebuild suffix drift.
- `mls_contract_coverage` groups per-model stage, Solve-IR, balance,
  simulation, and error-code counts by MLS contract category (`ARR`,
  `CONN_STRM`, `FUNC`, `EQN_ALG_SIM`, `CLK_SM`, `DECL_TYPE`, `PKG`, `OTHER`).
  The same data is written as `mls_contract_coverage.{json,md,txt}` so release
  reviews can inspect category coverage without manually querying the quality
  snapshot JSON.

On pull requests, CI also generates
`target/msl/results/msl_pr_comment.md` with `cargo xtask repo msl pr-comment` and
publishes it as a sticky PR comment. The comment embeds the package pass-rate,
MLS contract coverage, and OMC trace-accuracy markdown tables so reviewers can
inspect the MSL gate without downloading artifacts first. Its top summary also
shows deltas against the resolved MSL quality baseline.

The **Simulation Outcomes** table under the summary splits the completed
simulations (`Simulated`) into verified (strict-high against OMC), excepted (a
typed trace exception, counted by kind), and unclassified (the soundness roster),
and states how many compiled models did not complete a simulation. The split
comes from the band table and must sum to the completed count; the comment says
so when it does not. `Simulated` always counts completed runs and never a parity
rate; strict-high parity is the `High` column. Every table defines its columns
in a legend directly under it, rendered from the same column list as the header. A pull request
from a fork runs CI with a read-only token, so CI cannot comment on it. The same
summary is written to that run's job summary instead, and the full report is in
the `msl-compatibility-report` artifact.

When a full main CI run improves every ratcheted metric without regressions, the
MSL Baseline Ratchet workflow publishes the new baseline to that release asset.
The ratchet (`cargo xtask verify msl-ratchet`) reads the quality
schema from the checked-in baseline of the same commit and refuses a snapshot
under any other schema. A promoted asset at an older schema is crossed only
through the reviewed reference boundary chain the gate resolves it through: the
snapshot's `reference_boundary_migration` must equal the checked-in chain, the
chain must step down one boundary at a time to exactly the asset's version, and
the asset must declare the boundary the chain names for that version. A crossing
lowers no floor, so every ratcheted metric is still compared against the asset.

Initial-condition deviations, state-set disagreements, and runtime speedups
accrue on every compared model whatever its trace band, so a run that compares
more models raises those totals and moves those medians without any model
getting worse. The ratchet therefore compares them over the models both the
asset and the run measured:

| Metric | Compared over |
|---|---|
| initial-condition deviation and severe channels, violation mass | models compared by both, from `trace_model_evidence` |
| state-set rumoca-only and OMC-only states, exact matches | models with a state-set comparison in both |
| runtime system and wall speedup medians | the asset's `runtime_ratio_cohort_models`, from the run's `runtime_model_ratios`; at least 90% of that cohort must still be timed and the median may fall at most 35%, the quality gate's own rule |

Every snapshot records `trace_model_evidence` (per compared model) and
`runtime_model_ratios`; a snapshot whose per-model records do not sum to its own
totals, or do not give its own medians, is refused. An asset from before those
records existed is read through its `certified_strict_high_models` when that
roster is its compared set: the run must then hold every one of those models and
is compared against the asset's totals. Any other combination compares the
recorded totals and whole-run medians, as before. Strict-high trace channels
carry no deviations, so trace channel totals, trace violation mass, and every
higher-is-better count stay raw: a newly compared model can only raise them by
being non-high, which the unexcepted roster already refuses. A model that leaves
the compared set is refused by the gate's certified-roster check before the
ratchet runs. The baseline resolver applies the same rule when a checked-in
baseline replaces an older promoted asset; both use xtask's one cohort
comparison, whose cases are in
`crates/xtask/src/verify_cmd/msl_quality_baseline/testdata/cohort-cases.json`.

`cargo test -p xtask ratchet` runs the ratchet's tests, including one that
crosses from every version the tracked baseline's chain reaches.

### Certification moves only on a frame-speed run

A run decides a model's certification only when its shard ran within 1.25x of
the frame, either way (`CERTIFYING_FRAME_WINDOW` in `rumoca_msl_quality::speed`).
The gauge divides rumoca's stage times by OMC's slowdown, and rumoca scales
with runner speed almost as OMC does, but not model by model: a few models
scale far less, so their share reads too small on a slow runner and too large
on a fast one. The hosted runners come in classes at about 1.0, 1.44 and 2.6,
and every certification that flipped between full runs had a measurement off
the frame.

Each model state records `certified_at`, the shard speed of the run that
decided its certification. A run off the frame, or with no shard speed,
decides nothing:

- A model still scored strict-high keeps the certification the baseline holds
  and the speed that decided it. It is neither gained nor lost.
- A model the baseline does not certify stays uncertified. It appears in
  `timing_margin_models` with the shard speed, and its share may be within the
  margin.
- A model that left strict-high is not carried, and a run whose speed gauge
  was not trusted is still inconclusive (re-measure), as before.

The snapshot a run writes already holds these decided states, and its
`certified_strict_high_models` and `timing_margin_models` are derived from
them, so the PR gate, the promotion ratchet and the promoted baseline all read
one decision. A baseline never records a certification decided off the frame,
so promotion needs no separate hold.

A certification lost on a frame-speed run is judged by where it was decided.
Decided in the frame, the loss is a regression. Decided off the frame, it is a
correction: neither a regression nor an improvement, listed under its own
heading, `certification corrections`, as
`certification corrected (it was decided off the frame)`, and written by the
promotion, also when nothing else changed; `promote-quality-baseline` lets only such a model leave the
certified roster. A baseline from before gate version 16 records no
`certified_at`; each of its certifications is read as decided by its own run,
at that run's shard speed. A certified record with neither a `certified_at`
nor a shard speed of its own run has no gauge to vouch for it, so a frame-speed
run that loses it corrects it.

The cost is that a certification change registers only when a frame-speed
shard measures the model, and that a PR's real loss on an off-frame shard
surfaces on a later frame-speed run.

### A model's error is ranked only outside a band

The accuracy ratchet does not compare a run's mean channel error with the
baseline's bit for bit. A change that alters arithmetic in the last bit moves
the error: by parts in 1e13 where the model does not amplify that bit, and by
up to 22% where it does (a switch whose instant shifts, a tank that empties, a
six-body orbit). That is neither a gain nor a loss of accuracy.

Each model state records `ranked_mean_channel_bounded_l1`, the error it was
last ranked at: its anchor. A run's `mean_channel_bounded_l1` is ranked against
the anchor (`rumoca_msl_quality::ranking`):

- **Risen**: above 2% over the anchor (`RANKING_BAND`) and above the ranking
  floor (`RANKING_FLOOR`, 1e-4: 1% of the mean channel error a high-agreement
  model may have). It must be stated in `msl_accuracy_changes.json`, with the
  anchor as its earlier value.
- **Improved**: below 2% under an anchor that is above the floor.
- **Unranked**: anything else. Under the floor a model is at the reference's
  own resolution.

A ranked change moves the anchor to the run's error. An unranked run carries
the anchor unchanged, so changes inside the band do not add up: the second one
is ranked against where the first started. A baseline from before gate version
16 records no anchor; each model is anchored at its own error.

A model's violation mass is ranked by the same rule against its own anchor,
`ranked_trace_violation_mass`, in the two places that compare it: the floor
over the models scored in both runs, and the crossing from one gate version to
the next. A model inside its band holds that floor where it was. There is no
other tolerance on a single model's movement. The ranking floor was chosen for
the mean channel error; applied to the mass it means a violation mass under
1e-4 is never ranked.

Both constants are engineering choices, not measurements. A model that
amplifies a last-bit change by more than the band is still listed, and the
statement is how such a change is accepted.

### A channel one tool computes as exactly zero

A quantity whose true value is zero comes out of a simulator either as an exact
`0.0` or as roundoff of the operands that cancel, and Rumoca and OpenModelica
do not agree on which. The comparator scores such a channel as no error when
one trace is `0.0` at every compared sample and the other never exceeds 1e-3 of
the channel's normalization scale, and marks it `exact_zero` in
`sim_trace_comparison.json`. A real value against the other tool's zero is past
that bound and stays a full disagreement. A channel that is exactly zero in
neither tool is scored as before.

### Two-sided event pulses

An ideal switch can produce a short power pulse many orders of magnitude
above its ordinary load. On a continuous channel, the comparator recognizes
an isolated peak using the same height test as for a reference spike.
A pulse requires both the incoming and settled observations at the jump
in both tools. OMC must supply both rows at one timestamp. Rumoca’s rows
must describe one event instant under the host timing rule. The next
observation must be at the same time in both tools. An extra observation
between the openings, a missing pulse or a different return time keeps
the ordinary scoring rule.

For a complete pairing, the comparator splits the original integral into
the background and each opening through its return. It divides the pulse
integral by the reference jump height and duration. It also measures the
relative peak and timing errors separately. The incoming and return
values and the background retain the original channel scale. The largest
of these errors decides the band. The model’s `event_pulse_channels`
records the raw integral, percentiles and scale alongside the times, peak
values, and errors for every pulse. No row is shifted or dropped.

### Reviewed stage drops

A model that the watchdog still kills after its stage is re-measured with a
raised budget has dropped a stage. That fails the per-model gate, the
promotion ratchet and the PR-vs-main loss check, unless
`crates/rumoca-test-msl/tests/msl_tests/msl_reviewed_stage_drops.json` lists
the model. This standing list is the one home for accepted stage drops; a
reference boundary's `reviewed_changes` cannot carry them. All three checks
read it at every version, not only while a boundary is crossed:

```json
{ "schema_version": 1, "stage_drops": {
  "<model>": { "phase": "Sim", "cause": "<public issue/PR or short cause>" } } }
```

- `phase` is the killed stage: `Solve`, `SimBuild`, `IC` or `Sim`. A kill in
  another stage, a drop that is not a watchdog kill, or a missing result still
  fails. The loss check excuses only the stages that kill costs.
- `cause` is required. It names a public issue or PR, gives a short plain-text
  cause, or is `legitimate: OMC reference` or `legitimate: noise` for a cause
  rumoca cannot fix. Internal tracker ids are refused.
- The list is a burn-down list. An entry whose model now finishes its Sim
  stage within half its budget is refused as stale until the entry is
  deleted.
- `"runner_class": true` (optional, `Sim` entries only) says that whether the
  model completes depends on the runner's CPU class, not its speed: with the
  same work it completes on one class and is killed on another. The speed
  gauge reads OMC, which does not see such a cliff, so a run on the class that
  completes would otherwise make the entry stale and fail the gate there. The
  stale rule skips the entry; everything else about it is unchanged (only a
  final `Sim` kill of that model is accepted). Such an entry does not expire
  by itself: delete it by hand when its cause is fixed.
Do not promote focused subsets or one-off explicit target files as the baseline.
Promotion requires a full-run snapshot with non-empty `omc_version` metadata.

Focused debugging runs can use `RUMOCA_MSL_SIM_MATCH`,
`RUMOCA_MSL_SIM_LIMIT`, `RUMOCA_MSL_SIM_TARGETS_FILE`, or
`RUMOCA_MSL_TARGET_SCOPE=committed-targets`, but those runs are not baseline
updates.

For commit-to-commit regression diffs, run both worktrees with the same focused
target JSON, then generate machine-readable buckets with:

```bash
cargo xtask repo msl parity-manifest \
  --rumoca-results-file <worktree>/target/msl/results/msl_results.json \
  --omc-simulation-reference-file <worktree>/target/msl/results/omc_simulation_reference.json \
  --output-file <worktree>/target/msl/results/parity_fail_manifest.json
```

Compare `msl_quality_current.json`, `parity_fail_manifest.json`, and the
per-model `[sim_*]` log lines before inspecting emitted IR artifacts.

## Simulation soundness and typed trace exceptions

The rule the gate enforces is that a model that compiles simulates correctly.
Every model that completes a simulation must be strict-high against OMC or be
covered by a typed trace exception row. A completion that is neither (near,
deviation, fallback, a missing trace on either side, a comparator failure, or a
pointwise non-identifiable trace without a row) is unexcepted, and the target
count of unexcepted completions is zero.

Until that count is zero, the baseline names each unexcepted completion in
`unexcepted_non_high_models`. The quality gate fails when a current completion is
outside that roster, and the baseline ratchet refuses a promotion that adds to
it, so the roster only shrinks. The PR comment's **Simulation Soundness Roster**
section lists the current roster grouped by triage package (the first three name
segments, such as `Modelica.Electrical.Analog`) and marks any entry that is not
in the baseline roster as `new`.

Exceptions live in `crates/rumoca-test-msl/tests/msl_tests/msl_trace_compare_exclusions.json`
under schema `msl_trace_exceptions_v2`. Every row is typed and evidenced:

```json
{
  "model_name": "Modelica.Electrical.Analog.Examples.OpAmps.ControlCircuit",
  "kind": "comparator_limitation",
  "reason": "At the 0.1 s input step, OMC records the pre-event PIA resistor loss powers at t=0.1 and the post-event values at t=0.1000000001100004 ...",
  "evidence": {
    "facts": [
      "281/283 channels strict-high",
      "OMC records pre-event values at t=0.1 and post-event values at t=0.1000000001100004; Rumoca records post-event values at t=0.1"
    ]
  },
  "retired_by": "event_instant_alignment"
}
```

| Kind | Meaning |
|---|---|
| `impure_source` | the model draws from a random or otherwise impure source, so traces are not pointwise comparable |
| `reference_failure` | the OMC reference is not converged or not accurate enough for the compared observables |
| `model_issue` | a documented property of the model (chaos, a discontinuity wrapped in `noEvent` by design, an observable the model leaves underdetermined) |
| `nonidentifiable` | a reviewed proof that pointwise comparison cannot identify the model |
| `comparator_limitation` | the comparator cannot identify the channels; `retired_by` names the improvement that retires the row |

The remaining `comparator_limitation` rows name `event_instant_alignment`.
A converged reference resolved the period aggregate discrepancy without
changing the scoring scale. An improvement that has landed is
removed from the list with the last row it retired: a channel whose flat
reference carries an event is now scaled by that event (the excursion rule), so
`near_zero_channel_scaling` no longer exists. Angle
and power-factor channels compare under the phasor rule (SPEC_0050) and need no
row. The end state is fewer exceptions through a better comparator.

The loader refuses an unknown kind, an empty reason, evidence with no stated
fact, a malformed commit (at least seven hex digits), a repository artifact
without the commit that recorded it, and a `retired_by` that is missing, unknown,
or on a row of another kind. Only an `msl:` artifact, which names MSL
documentation, is its own record. There are no free-form allowances: an
exception is reviewed like code. The band table records the file's SHA-256, and the
quality gate fails unless it equals the digest the reviewed baseline boundary
pins, so adding or changing a row also needs a new reviewed boundary with its
evidence. Where a whole model class is known to simulate
incorrectly, the compiler refuses it at construction with a diagnostic instead
of producing a wrong trace.

An OMC reference run that stops on a Modelica assertion leaves no reference for
that model, and the gate refuses it unless the model has a `reference_failure`
row whose evidence records the failure; any other assertion model refuses.
`omc_assertion_failures.models` in `omc_simulation_reference.json` lists every
such model and `model_count` counts them; a sharded run's merge keeps every
shard's list. A run that lists fewer models than it counts refuses, and so does a
payload, or a shard in a merge, without that block, its count or its list, rather
than being read as having no assertion failures.

## Cohort pinning: the per-model band table

Aggregate band counts (`agreement_high`, `agreement_minor`,
`agreement_deviation`) do not pin the population behind them. A model that stops
simulating disappears from the comparator's `models` map, and the headline count
can stay flat while the compared set moves underneath it — which is how
`DCPM_Start` went from strict-high to `sim_solver_fail` between two
certifications with neither run naming the departure.

A run therefore writes `msl_band_table.json` next to `sim_trace_comparison.json`,
derived from that run's comparator output and stamped with the run's scope
(`full` for a cohort certification, `partial` for a focused or sharded run). The
table has one row per model in the run's `sim_target_models` roster — the cohort,
not the compared set — so a model that was never simulated is a row with a
reason, not a gap:

| Field | Meaning |
|---|---|
| `band` | `high` / `near` / `deviation` for a compared model, `absent` otherwise |
| `exit_reason` | mandatory on `absent`: `sim_failed`, `not_attempted`, `rumoca_trace_missing`, `reference_missing`, `trace_missing_side_unrecorded`, `comparator_failed`, `no_comparable_samples`, `trace_nonidentifiable`, `excluded`, `not_compared` |
| `exit_detail` | the solver status + error code, the phase the run stopped at, the OMC message, or that exclusion's own rationale |
| `run_scope` | `full` for a cohort run, `partial` for a focused one |
| `source.trace_comparison_digest` | content hash of the comparator output the rows came from — the table's run identity |
| `git_commit` | the certification's own commit, read from its `msl_results.json` |
| channel counts, `max_channel_bounded_normalized_l1`, `bounded_normalized_l1_score` | the per-model evidence behind the band |

Each exit reason names the boundary that stopped the comparison, and the
comparator decides it where the knowledge is: `sim_trace_comparison.json` records
`{kind, detail}` per entry in `skipped` and `missing_trace`, so a comparator
crash is never filed as a policy exclusion and our own missing trace is never
filed as a missing OMC reference. Exclusions come from the typed rows of the
tracked `msl_trace_compare_exclusions.json`, and the row records its kind and
reason.

### Rotation and run scope

Rotation is keyed on run identity, not on call count: persisting is idempotent,
so re-running the tool over an unchanged results directory rewrites the same
table and leaves `msl_band_table_previous.json` alone. Only a new comparator
output rotates. A focused (Tier 1) run derives its reading and writes nothing —
its 20-model table is not the cohort's — and `persist_band_table` refuses outright
to rotate a `full` table aside for a `partial` one. `cargo xtask verify msl-parity
--clean-results` preserves both tables for the same reason: wiping them would make
every run a first certification, with no diff and no departures.

### Acceptance contract

A certification artifact is **comparable** only when its band table carries: the
`msl_band_table` schema at a version this build reads; a comparator-output digest
binding it to a run; at least one row; at least one compared row; a unique
`model_name` per row; every banded row with channel counts and no exit reason;
and every `absent` row with a named exit reason. Anything else is rejected
outright — consumers report "not comparable" rather than diffing against a
partial table.

The table is also checked against **itself**: its declared counts and its row
digest are recomputed from the rows, and the row count is held to the recorded
`cohort_roster_models`. A hand-edited band, a count edited upward, and a row set
that is not the cohort are all refused.

Reading a table as a *directory's* evidence adds the binding check: its digests
must match the `sim_trace_comparison.json` and `msl_results.json` sitting beside
it. A well-formed table copied in from another run, or left behind when the
comparator re-ran, is refused rather than quoted as this run's band population.
The exclusion list that attributed the `excluded` rows is recorded by digest too,
so which policy list produced a reading is on the artifact rather than ambient.

The quality gate reads the persisted table for its strict-high accounting and
refuses to quote a number when the table and the OMC reference disagree about the
compared, strict-high, near, or deviation counts (one of the two artifacts is
stale). Its summary states either the cohort movement or the named reason it
could not be computed — never zeros standing in for "we could not tell" — and
lists every model that left the compared set with its exit reason and every model
still compared over fewer channels than before, because a band is a *share* of
the compared channels and coverage can collapse under a band that never moves.

Two movement readings fail the gate on a full-cohort run: a model that held the
strict-high band and is no longer compared, and a certification with no
predecessor table to diff against at all. The second is deliberate — the rules
that read movement are inert without a predecessor, and a run must not pass with
them silently switched off. CI restores the previous certification's table as
`msl_band_table_previous.json` before the gate; `--clean-results` preserves both
tables so a local re-run keeps its predecessor.

```bash
# Persist / re-derive the table for a results directory (--check validates only,
# including that the table on disk belongs to that directory). With no
# --results-dir, the tool reads the directory the parity config names.
cargo xtask repo msl band-table --results-dir target/msl/results

# ENTERED / LEFT / BAND-CHANGED / COVERAGE-DROPPED between two certifications.
# Directories written before the artifact existed are still diffable: the table is
# derived on the fly from sim_trace_comparison.json + msl_results.json.
cargo xtask repo msl transition-diff \
  --before target/msl/results-baseline \
  --after  target/msl/results
```

## OMC reference pool and compile-speed comparison

`cargo xtask repo msl omc-simulation-reference` generates the OMC simulation baseline
(`omc_simulation_reference.json`) that the trace gate compares rumoca against,
and emits the rumoca-vs-OMC compile-speed report. It runs a pool of persistent
`omc --interactive=zmq` worker sessions (the OMC analogue of the rumoca warm
worker): each worker loads the MSL once, pulls per-model jobs, and is killed +
respawned (with its whole process group, so hung simulation grandchildren are
reaped) on a per-model timeout.

| Concern | Behavior |
|---|---|
| Pool size | One worker per physical core, minus headroom on large hosts (`--workers 0` = auto); each worker pinned to a core. |
| Per-model timeout | `--model-timeout-seconds` (wall, compile+simulate). Kept equal to the rumoca per-model budget so timing is fair. |
| Caching | Results are reused while the OMC version and MSL source are unchanged (`cache_key` in the JSON). `--force` re-runs everything. |
| Scope | All targets by default (so models that later pass rumoca already have a baseline); `--rumoca-sim-ok-only` is the CI fast subset. |
| Subsetting | `--model-regex '<re>'` scopes a run to matching models — the fast path for local iteration. |

### Checking OMC reference accuracy

The tracked [reference settings](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-test-msl/tests/msl_tests/msl_omc_reference_tolerances.json)
use qualified class names across OMC versions. Each row names one observable,
a reason and an investigation destination. A `tolerance` selects a tighter
comparison. The destination is a hypothesis. It does not decide the score.

Run a focused study after changing OMC, MSL or a proposed tolerance.

```sh
cargo xtask repo msl omc-simulation-reference \
  --audit-reference-tolerances --use-experiment-stop-time \
  --workers 2 --omc-threads 1 --model-timeout-seconds 180
```

This command defaults to the tracked classes and writes under
`target/msl/reference-audit/`. Pass `--reference-tolerances-file study.json`
to try a different policy. Pass `--target-models-file models.json` with a JSON
array of qualified names to study specific models, including failed OMC
compilations without overrides. Use a separate `--results-dir` per OMC
build to retain side-by-side evidence.

The original OMC attempt supplies the speed measurements and the grid.
After timing, OMC runs again with a tighter tolerance when the original is
looser. A newer tool that already meets the requested tolerance keeps its
original trace. A missing or mismatched rerun leaves a missing reference.
`omc_simulation_reference.json` keeps the original settings, diagnostics,
trace and timing beside the selected `comparison_reference`.
`sim_trace_comparison.json` records the override on each affected score.

An `openmodelica` investigation can select one solver profile on untimed
reruns when the original experiment uses DASSL with no simulation flags.

| Policy field | Effect on the independent OMC run |
| --- | --- |
| `"jacobian": "internal_numerical"` | Request `-jacobian=internalNumerical`. |
| `"integration": "dassl_hybrid"` | Keep DASSL and request OMC's hybrid nonlinear equation solver with `-nls=hybrid`. |
| `"integration": {"dassl_hybrid_max_step_seconds": 1e-4}` | Use the hybrid nonlinear solver with DASSL and bound its internal step in seconds. Verify both settings and keep the output grid unchanged. |
| `"integration": {"max_step_seconds": 2.5e-6}` | Set `-maxStepSize` to a finite positive value in seconds. The requested output grid stays fixed. |
| `"integration": "gbode"` | Request OMC's GBODE solver with `method="gbode"`. |
| `"integration": {"gbode_max_step_seconds": 1e-4}` | Use GBODE with a maximum internal step in seconds. Keep the same output interval and verify both the method and step limit. |

The harness verifies the reported method, flags, tolerance and output
grid. Omitting `tolerance` preserves the timed trajectory for scoring
and applies the setting only to the independent confirmation. The OMC
report includes same-tolerance control commands with the original solver
settings. Keep those controls separate from MSL proposals.

If the timed simulation reaches its deadline, OMC returns no
`simulationOptions`. A reviewed `openmodelica` entry can use
`integration_after_timeout` with a value from the `integration` rows above.
The harness leaves the timeout in the timing record and requests
`getSimulationOptions(model)` in a fresh session with the same libraries.
This requires `--use-experiment-stop-time`. The saved `timeout_experiment`
contains the original reply. An inconsistent grid or a reply for a different
model cannot supply a reference.

The rerun explicitly sets the integration method. It uses the experiment's
tolerance or the tighter `tolerance` in the entry. A separate run at one
hundredth of that tolerance must retain the same signals. Both traces must
cover the full finite grid and include the affected channel. Neither run
provides a speed measurement. A successful timed run on a newer OMC version
automatically bypasses this setting.

For a failed OMC attempt, a reviewed `openmodelica` row can request one
`compiler_workaround`. The original diagnostic must match that setting.

| Value | Required OMC failure | Independent compilation |
| --- | --- | --- |
| `disable_simplify_if_equations` | Internal error in `makeEquationToResidualExp` | Disable `simplifyIfEquations`. |
| `legacy_instantiation` | Simulation terminated on the event iteration limit | Use `-d=-newInst`. |
| `omc_tearing` | A nonfinite iterate at time zero followed by failure of the same nonlinear system and equidistant global homotopy, or successful initialization without homotopy followed by a single nonlinear system failure during the experiment | Use `--tearingMethod=omcTearing`. |

OMC emits a generic assertion footer when an exception escapes initialization.
The report identifies a solver failure only when the complete sequence matches,
including the residual and system numbers. A separate assertion, an unknown
diagnostic or an incomplete sequence prevents this classification and the retry.
The timed attempt remains an error and keeps its full log in `omc_diagnostics`.

OMC can also report success with an unusable trajectory. For these cases,
`legacy_instantiation_for` requests an untimed `-d=-newInst` compilation
only when the recorded channel and the original OMC log agree.

| Value | Required evidence from the original run | Independent run |
| --- | --- | --- |
| `nonfinite_channel` | A missing or nonfinite sample and a NaN lower-bound warning for the same channel | Retain the solver and tolerance. |
| `no_time_advance` | Only initial samples over a positive interval and a zero-over-zero diagnostic naming the channel at the start | Retain the original settings or request `"integration": "gbode"` with an optional tighter tolerance. |

Both the selected trace and its 100-fold tighter confirmation must contain
every nominal output time and finite values on every channel, including
event samples. The two compilations must preserve the signals shared with
Rumoca. A complete, finite original trace on a newer OMC build retires the
retry automatically. A different failure requires a new investigation.

An initialization investigation can instead request
`"initialization": "actual_first"`. This requires two rejected nonlinear
solver trials, failure of a numbered system at time zero and the complete
equidistant homotopy failure sequence. An extra assertion or unrecognized
diagnostic blocks the retry. OMC runs the same experiment with
`-noHomotopyOnFirstTry`. The independent run must explicitly confirm
initialization without homotopy and successful simulation without assertion
failures. Until that trace is available and validated, the gate retains the
original assertion evidence. The audit uses the same initialization method
for the tighter confirmation.

The new compilation uses exactly the reported solver, tolerance, time
range and interval count. It cannot override solver settings. The worker discards
the modified OMC session after the run. The primary error stays in the
manifest and supplies no speed sample. Only a successful independent run
can supply the comparison trace. A newer OMC that succeeds on the first
attempt bypasses the workaround.

### Checking an OMC angle on the negative real axis

An `openmodelica` investigation can specify `negative_axis` with the
`real` and `imaginary` signal names for an angle recorded in `channel`.
Use this only for a known `atan2(imaginary, real)` with no phase offset.
The timed OMC trace must contain a strictly negative real component with
zero imaginary component and report a zero angle at every such sample.
If the compiler already gives the correct angle, the timed result stands.

For this defect, the independent compilation preserves evaluated parameters
with `--replaceEvaluatedParameters=false`. The pinned CSV writer omits
continuous variables that become aliases of parameters. The independent
run uses MAT output to retain those signals. The reader streams the stored
columns and keeps signed aliases and both sides of events. The comparison
rejects a change to the set of channels shared with Rumoca. It also
requires at least one negative-axis sample and an angle of +π or −π on
every such sample. Reruns never replace the original timing or raw trace.

The audit records the counts from all three OMC runs and lists any
compiler-generated signals unique to either compilation. If the same
example also has a grid or tolerance issue, the solver controls use the
same compiler option and MAT format. This keeps the effect of changing
the integrator separate from the compiler defect.

### Confirming a reference

The audit requests an independent OMC confirmation at one hundredth of
the selected tolerance, including for models with a trace exception. It
compares successive maximum absolute changes at the same regular grid
points, reports how many ambiguous event instants it omitted and leaves
all samples in the scoring traces. A smaller second change is evidence of
convergence on that observable. It does not prove the equations correct.

When several samples match a requested time, the audit also bounds the
largest change over the full grid. At each time it takes the range of
each run's values. The gap between the first two ranges (zero for overlap)
is a lower bound on the original change. The farthest endpoints of the
second and third ranges give an upper bound on the confirmation change.
Comparing the maxima of those bounds can show a reduction for every
possible choice of event sides. The pointwise table still omits those
ambiguous times.

If an OMC run misses a requested output time, the audit records the gaps
per tolerance in the OpenModelica report. It declines the three-way
convergence claim even when extra event samples fill the expected row
count. When both refined grids are complete it also reports their largest
difference at unambiguous output times. The audit never fills a gap by
interpolation or uses a missing output as evidence for an MSL edit.
The ordinary excursion check also uses the selected tolerance as its base.

Review the files under `omc_reference_audit/` before reporting upstream.

- `audit.json` records the OMC and MSL versions, commands, measured changes,
  source of the tolerance and investigation destination.
- `msl.md` proposes an experiment edit only when the source declares the
  observed tolerance, the policy requests MSL review and refinement reduces
  the change. Check the cost and accuracy with another tool before submitting.
- `openmodelica.md` contains internal compiler errors and explicitly requested
  solver investigations. A missing MSL annotation alone establishes neither.
- `unresolved.md` collects other cases, including incomplete evidence.

Drafts stay local. Run the reproduction commands from the MSL cache directory
containing the library folders named by the script. Retiring a trace
exception still requires an independent comparator run and a reviewed
reference boundary. The study leaves Rumoca's solver, channel thresholds,
and the target cohort unchanged.

### Compile-speed artifacts

Restricted to models where the OMC and rumoca traces **agree** (high/near band),
so only matching results are timed:

- `msl_speed_comparison.json` — the single data contract. Its `_about` block
  defines every metric (OMC compile = `timeTotal - timeSimulation`; `speedup =
  omc_compile / rumoca_compile`, >1 = rumoca faster; scaling binned by
  `scalar_equations`, the flattened system size — not states, which are 0 for
  most MSL examples).
- `msl_speed_scaling.html` — a self-contained **local** scatter plot (one point
  per model, x = scalar equations, y = compile seconds, rumoca vs OMC) rendered
  with the same embedded uPlot backend as `plot-compare`. Open it in a browser.

Speed is reported in two places:

- **Local**: `omc-simulation-reference` writes `msl_speed_scaling.html` (uPlot).
- **PR comment**: `cargo xtask repo msl pr-comment` renders the **Speed vs OMC**
  section from the run's results, OMC reference, and band table: totals, time to
  runnable (JIT vs C toolchain), and simulation, each by system size.

### Fast local subset

```bash
# Scope to a regex; reuses cached OMC + existing rumoca traces, then writes
# msl_speed_comparison.json + msl_speed_scaling.html for just that subset.
cargo xtask repo msl omc-simulation-reference \
  --model-regex 'Mechanics\.Translational\.Examples'
```
