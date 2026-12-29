# F-16 flight surrogate

This experiment compares two implementations of the same Modelica game
vehicle. Full is the default. Surrogate is a reduced rigid-body plant with a
direct sideslip lookup, standard flight controls and the same state and output
layout. All references here are simulations. These tests measure agreement
with the full game vehicle and say nothing about real aircraft performance.

## Refit and check the plant

Use Bash, Rust and Python 3.10+ with NumPy. From the repository root, in
the Python development shell (`nix develop .#python`), run

```sh
cargo build --locked --profile msl-fast -p rumoca --bin rumoca --example session_replay
bash examples/benchmarks/f16_surrogate/run.sh
```

The script prints its output directory. An optional argument selects an
empty directory to keep the files in. Set `RUMOCA`, `SESSION_REPLAY` or
`PYTHON` to use an existing compiler, replay executable or interpreter.
The script leaves the package untouched.

1. `TrainLoads.mo` exports the full and reduced Modelica load functions.
   The script compiles both to Rust and builds a batch sampler for each.
2. `fit.py` samples 4,096 states at each of 12 incidence angles. It
   removes dynamic pressure and reference dimensions, then solves a
   least-squares problem for each force and moment coefficient. The 41
   fitted gains at each angle are interpolated linearly. The sparse
   basis captures the piecewise linear tables closely enough to make a
   neural network unnecessary for this response.
3. The script writes the experimental fit to `LoadFit.mo` in the scratch
   directory. It checks the fit and the compiled reduced plant on separate
   sets of 20,000 held-out states, then checks exact agreement on another
   20,000 outside the fit region. Both game variants read `Tables.mo`
   directly. The reduced plant indexes the central sideslip cells without
   searching when the angle is within ±10°.
4. `ControlledFlight.mo` supplies four flight variants, all with stability
   augmentation. `evaluate.py` compares seven 20-second flights at 25 Hz
   covering cruise, throttle, roll, pitch, yaw, combined commands and
   steps. It checks state, velocity, quaternion angle, loads and actuator
   response. Each JSON file has per-maneuver errors. `session_replay`
   times the **same** combined input trace seven times per variant with
   four inputs and 32 outputs. Timing excludes startup, IPC and rendering.

The fit covers intact wings, tail and fin at the reference center of
gravity, incidence from −10° through 45° and sideslip within ±10°. Both
plants reuse the same incidence and control intervals across the load terms.
Angular acceleration and body translation use the single rigid body's
equations directly in the reduced variant. The major speed gains come
from that simplification and fixed-step integration.

### Example native replay

Ryzen 9 5950X, Linux x86-64, msl-fast. Rates vary with system load.
Each error is the largest difference from Surrogate across the seven
flights. Matching the integrator separates solver error from model error.

| Flight case | Integrator | Median speed | Airspeed (m/s) | Attitude (°) | Position (m) |
|---|---|---:|---:|---:|---:|
| Full, adaptive | RK45 | 174× | 0.112 | 0.034 | 1.56 |
| Full, interactive | RK4 20 ms | 441× | 0.087 | 0.066 | 1.10 |
| Full, matched | RK4 40 ms | 1,287× | <1e−8 | <1e−8 | <1e−8 |
| Surrogate | RK4 40 ms | 2,146× | — | — | — |

The matched-step maximum includes all samples. The script fails if the
largest matched difference across reported quantities exceeds 1e−4 or
the median reduced replay falls below 100×. These short, open-loop tests
do not measure divergence over an entire match.

## Measure a rendered flight

Use a served simulation site with the Purdue Airport sessions for both
fidelities, the dependencies in `packages/lab` and a Playwright-compatible
Chromium browser. The URL should point to the site's simulation directory.
Set `PLAYWRIGHT_CHROMIUM_EXECUTABLE` to use a local browser and
`PLAYWRIGHT_CHROMIUM_ARGS` for additional space-separated flags.

```sh
node packages/lab/bench-match.mjs --url http://localhost:8000/sim/ \
  --model surrogate --speed 20 --quality high --seconds 188 --stages \
  --output /tmp/flight.json --screenshot /tmp/cockpit.png
```

Repeat with `--model full`. The default start is airborne. Add
`--spawn runway10` to start the engine, release the brake and hold
throttle up. Check `heightGain` and `peakAirspeed` in the report.
Both runs use four seats, a cockpit camera, recorded speech and muted
output. Add `--profile /tmp/page.cpuprofile` to inspect main-thread work.
`--stages` samples CPU frame stages and GPU draws if the WebGL timer
extension is available. GPU work can overlap the CPU. It checks the
active models, requested speed and WebGL renderer. It measures the clock
visible at animation frames, ending at the first loss or the requested
simulation time. The warm interval starts three simulated seconds into
the flight. A loss cutaway deliberately plays at normal speed.

In an all-surrogate match, the arena still advances every 40 ms. The
pilots and new damage commands update every four ticks. At high playback
rates the workers can execute four ticks per message. Mixed and full
matches update each tick. This distinction matters for closed-loop
comparisons.

### Example Three.js runs

Linux, Chromium 157, RTX 3090 via Vulkan, 1280 × 720, High, 20×,
three runs per row with stage sampling. Columns show medians. The
visible rate uses animation frames. Worker rate uses timestamps at
publication. Clock sampling, packet boundaries and bounded catch-up can
move either estimate around the requested value.

| Start | Four vehicles | First live frame (s) | Speed from first frame | Warm speed | Warm FPS | Worker speed |
|---|---|---:|---:|---:|---:|---:|
| Runway | Full | 5.57 | 19.32× | 19.98× | 49.7 | 19.99× |
| Runway | Surrogate | 4.60 | 20.00× | 20.11× | 45.4 | 20.09× |
| Airborne | Full | 5.02 | 19.56× | 20.18× | 53.5 | 20.16× |
| Airborne | Surrogate | 4.35 | 19.97× | 20.06× | 49.4 | 20.09× |

Before the performance pass the full airborne match ran at 6.29× and
34 FPS. Across these six full-model runs, warm speed ranged from
19.31× to 20.18×. The full runway frame averaged 6.8 ms of CPU work.
Rendering took 4.1 ms, instruments and effects 1.3 ms and camera work
1.0 ms. A separate WebGL trace during takeoff counted 311 indexed draws
in place of 1,165 after omitting subpixel detail on distant aircraft.

The physics budget is 2 ms per 40 ms tick at 20×. On the runway the
four concurrent workers took 1.53 ms per tick, including 1.32 ms for
the longest solve. Committing to the arena added 0.06 ms. The surrogate
workers took 0.97 ms including 0.85 ms for the longest solve, plus
0.05 ms for the arena. Faster solves leave headroom at the same playback
limit. A software-only SwiftShader run reached 20.18× in the workers
but showed only 1.19 FPS.

Check the actual GPU string in the report. A headless browser can select
software rendering even on a machine with a GPU. The native replay,
worker speed, and displayed frame rate answer different questions.
