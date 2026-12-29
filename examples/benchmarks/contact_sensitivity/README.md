# Timing contact inside a control interval

Run from the repository root with OpenModelica on the executable path.
Choose a fresh directory for the generated executable and measurements.

```sh
cargo xtask verify contact-sensitivity /tmp/contact-timing
```

The command times one CPU thread running
[the Modelica example](../../models/ContactSensitivity.mo) compiled by
OpenModelica. Each interval lasts 20 ms. The workload is a gravity-compensated
point mass moving vertically, independent of the G1 training benchmark.

- **Fixed** samples the contact mode on a uniform grid, advances the exact
  smooth flow in that mode and records the choices for the reverse sweep.
  Both mode times stay on the sampling grid under a small perturbation.
- **Events** takes one flight step when a bound guarantees separation.
  Otherwise it locates touchdown by gap, checks release by force, and
  propagates event-time derivatives through both transitions.

Both methods use the same spring, damper and smooth flow equations. The
fixed schedule can retain the loaded mode past zero force. Compare both
the time and the error for each resolution.

## Workloads and timing

The flight case starts 30–31 mm above the floor. The contact case starts
3–4 mm above it. Approach speeds range from 0.95 to 1.05 m/s. Sample the
101 gap bins at their midpoints to avoid exact ties with tick boundaries.
The same 101 input pairs repeat `--cycles` times per batch (default 100).
Each case runs forward alone and then forward with a reverse pass seeded by
`{1, 0.01, 0.2, −0.1}` on final gap, final speed, touchdown and release.

All cases include the four-tick schedule and event localization. The
contact case with the reverse pass also sweeps finer grids.

| Schedule | Tick spacing |
|---|---:|
| `fixed-4` | 5 ms |
| `fixed-20` | 1 ms |
| `fixed-80` | 0.25 ms |
| `fixed-200` | 0.10 ms |
| `fixed-220` | 0.09091 ms |
| `fixed-400` | 0.05 ms |

The harness reads the generated executable's initialization timer. It
includes the full batch, generating inputs, accumulating six means and
fixed initialization work. Process launch and model compilation take
place outside that timer. Each method runs in a fresh process. The
first method rotates over `--rounds` rounds (default seven). This puts
each of the seven contact schedules in every timing slot once. Use
14 rounds to balance the two-method cases too. The rows in `samples.tsv` keep the
trajectory and gradient outputs observable. For less scheduler variation,
pin the command to one available core.

These timings include the generated code's array handling. For example,
OpenModelica revision `a96aa1a-cmake` allocated a two-element temporary
for each sampled state and adjoint update. A compiler that keeps those
values in registers could give a different timing ratio. Use the
accuracy check independently of the CPU timing.

## Compare at a common accuracy

Before timing, the harness evaluates the original 101 starts against an exact
solution and saves their errors in `errors.tsv`. For contact with the reverse
pass it also evaluates two untimed sets, reported separately in `held-out.tsv`.

- **Phase sweep** crosses 256 uniformly spaced gap midpoints from 3 to 4 mm
  with approach speeds of 0.95, 1 and 1.05 m/s, giving 768 starts.
- **Release boundary** starts at 3.48214 mm and approaches at 1 m/s. The
  exact force reaches zero at about 12.799988 ms. The 200-tick trajectory
  stays loaded until 12.9 ms, missing the 0.1 ms tolerance by about 12 ns.
  The original starts and the phase sweep both miss this narrow case.

In both tables the first six errors are means of absolute differences.
The `max_` columns give the worst absolute errors. Each row passes the
illustrative `state_time_pass` criterion if every start in that row has

- final gap error at most 0.1 mm,
- final speed error at most 0.01 m/s, and
- touchdown and release errors at most 0.1 ms each.

The reported ratio divides the median time of the fastest grid that passes
**all applicable sets** by the event method's median time. The timed batch
always uses the original 101 starts. If no tested grid passes, the harness
prints the timings without a ratio. The tests cover free flight and an
isolated touchdown that releases within 20 ms. They give no error bound
for arbitrary states, repeated impacts or a contact that persists across
the control boundary. **The ratio compares state and timing accuracy.** Inspect
`max_gap_grad` and `max_speed_grad` separately for loss gradients with
respect to starting gap and speed.

## Why the sampled gradient can stay wrong

For the loaded mode the damped frequency is `ω = sqrt(k − b²/4)`. Solving
the first force zero analytically gives contact duration
`D = atan2(b ω, b²/2 − k)/ω`. With `e = exp(−b D/2)`, initial gap `x` and
velocity `v`, the terminal speed is `−e v` and the terminal gap is
`−e (x + v (0.020 − D − b/k))`. In uninterrupted flight the expected state
follows the constant initial speed, and both event times use the fixed
20 ms boundary as an absent-event marker.

An additional untimed reverse pass seeds only terminal speed. The
`max_dspeed_dgap` column measures the error in its derivative with respect
to starting gap (1/s). Changing the gap shifts the whole contact in time,
so the physical derivative is zero. The sampled derivative holds the
chosen mode sequence fixed. For a sampled loaded duration `L`, this gives
`−k exp(−b L/2) sin(ω L)/ω`. As `L` tends to `D`, this tends to
`−b e ≈ −68.61` per second.

To check the reverse implementation, the harness perturbs the starting
gap by ±1 nm, checks that both sampled transition times stay unchanged,
and requires the corresponding centered slope to agree with the sampled
reverse pass within 0.0001 per second. This verifies a derivative of the
discrete trajectory even when it differs from the physical derivative.

## Timing on CUDA

Use a Rumoca executable built from this checkout. The default target is
`sm_86`. Change `--arch` to compile for a different GPU.

```sh
cargo xtask verify cuda-contact-sensitivity /tmp/contact-cuda \
  --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --compile-only
cargo xtask verify cuda-contact-sensitivity /tmp/contact-cuda --replay \
  > /tmp/contact-cuda/timings.tsv
```

The benchmark compiles [ContactGrid.mo](ContactGrid.mo) with the same
Modelica flow, event locator and reverse sweep as the CPU test. NVCC uses
binary64 with fused multiply-add contraction disabled. Each sampled
module has its own static tape length. One lane advances a complete 20 ms
interval and computes both components of the seeded gradient.

- `event-32` and `event-128` execute the complete event path with 32 or
  128 threads per block. Certified free flight needs no root search.
- `compact-32` and `compact-128` first clear a counter. A 128-thread dispatch
  pass finishes free flights and packs candidate indices using one atomic
  reservation per participating warp. A second pass with 32 or 128 threads
  resolves those indices directly into the original rows. The timings
  include the clear, classification, queueing and indexed reads and writes.
- `grid-K-T` uses K equal ticks and T threads per block. Decreasing the tick
  size improves state convergence but leaves the sampled gradient tied to
  the selected mode sequence.

For each input layout, ten warm-up rounds precede 48 timed rounds. Each
round rotates the first method, covering all 16 starting positions three
times. Each observation uses CUDA events around a graph that repeats
the same independent batch 16 times in series. `median_ns` is the median
divided by 16. `time_over_event_32` is elapsed time relative to direct
execution with 32 threads. Measurements exclude compilation, graph setup,
host copies and untimed checks. Sorting is free only for the two layouts
that already store neighboring contacts together. The corresponding mixed
layouts permute exactly the same starting states.

The checker verifies all six values against the closed form for events,
checks every queued index, and requires identical event results before and
after compaction. It checks the discrete velocity gradient by centered
differences on a fixed mode sequence. `state_ok` includes the 768 extra
phase checks and one release-boundary case for any batch containing
contact. The per-row error maxima describe the timed inputs. The extra
accuracy results go to standard error. A passing state and timing test
does not imply a passing physical derivative.

### RTX 3090 pilot

These are microseconds per batch including the reverse pass, with 32
threads in the solve kernels. The CPU and GPU use separate timers.

| Intervals | Contacts | Direct | Compacted | 4 ticks | 220 ticks |
| ---: | --- | ---: | ---: | ---: | ---: |
| 1 | All | 26.04 | 28.93 | 4.03 | 92.86 |
| 4,096 | None | 2.50 | 4.16 | 5.06 | 140.29 |
| 4,096 | Every 16th | 33.02 | 32.70 | 5.12 | 145.38 |
| 4,096 | All | 32.90 | 36.22 | 5.06 | 142.21 |
| 65,536 | Every 16th | 332.96 | 48.16 | 48.25 | 2,106.37 |
| 65,536 | Half mixed | 368.54 | 190.75 | 48.32 | 2,125.31 |
| 65,536 | All | 349.09 | 378.65 | 48.22 | 2,050.59 |

The four-tick grid failed the contact tolerances. At 200 ticks the
boundary case missed the release tolerance by about 12 ns. The 220-tick
grid passed the state and timing criteria but its worst terminal speed
derivative error on the additional cases was 70.93 per second. For events
the error was below 4.3 × 10⁻¹⁴ per second. Compaction helped large
interleaved batches. Already grouping the same 1-in-16 contacts at
65,536 intervals took 39.17 µs directly and 41.73 µs with the queue.

This workload has exact smooth flows and at most one touchdown followed
by release. It does not measure the cost of a robot contact solve, friction
mode changes, simultaneous impacts, or training. The sampled implementation
records a Boolean per tick. Other implementations can trade tape traffic
against recomputation.
