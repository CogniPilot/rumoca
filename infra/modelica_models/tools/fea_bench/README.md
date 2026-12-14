# ACA01 cantilever benchmark

Compare the four published OpenJFEM SOL 101 cantilever decks with the existing Rumoca Euler–Bernoulli beam, using the same clamped 2 m beam and +0.1 N tip force. The OpenJFEM solver and decks live in a separate checkout at the pinned revision. [Published ACA01 decks and reference](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA01) · [Rumoca FEA library](../../../../modelica/Rumoca/FEA/README.md)

See the [full OpenJFEM case inventory and Rumoca coverage](./COVERAGE.md) for the remaining published analyses.

## Native startup

On the 32-element case, a fresh Rumoca process with a prepared dependency selection returned the first checked result in **0.568 s**. A fresh OpenJFEM/Julia process with a prepared package depot took **10.975 s** in the same-core comparison. In a separate matched-build test with an empty Rumoca compiler cache, the median fell from **9.634 s to 7.485 s** across three fresh processes per build. All six first-run attempts checked the full library root and matched the signed results and diagnostics.

## Historical CPU benchmark

Both solvers passed ACA01's 0.5% tolerance on the 4-, 8-, 16- and 32-element meshes. They agree to the displayed precision at +1.142857 mm tip displacement, +0.857143 mrad tip rotation and −0.200000 N·m root reaction. The largest absolute relative error across those outputs was about 0.0000015%. OpenJFEM rounds the deck load to single precision during parsing.

Each cell is the median with the minimum and maximum in parentheses. Both tools ran on one logical core of an AMD Ryzen 9 5950X under Linux. Rumoca 0.11.1 used Cranelift in an optimized Cargo development build on `4c8df60d8964`. OpenJFEM used its reference parity backend on `010de94a81ef` with Julia 1.13.1 and its bundled precompile workload. [Rumoca revision](https://github.com/CogniPilot/rumoca/tree/4c8df60d8964b3b4284c1e3da412cd9d0e25b445) · [OpenJFEM revision](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1)

| Elements | Rumoca cold, s | OpenJFEM cold, s | Rumoca load update, ms | OpenJFEM load update, ms |
|---:|---:|---:|---:|---:|
| 4 | 10.52 (8.46–12.60) | 7.44 (7.40–7.89) | 0.100 (0.096–0.122) | 2.515 (2.056–3.680) |
| 8 | 8.61 (8.37–9.72) | 6.22 (6.00–6.96) | 0.301 (0.160–3.087) | 2.711 (2.523–3.063) |
| 16 | 10.49 (9.33–11.65) | 7.24 (7.21–7.26) | 0.438 (0.353–0.562) | 3.722 (2.622–129.820) |
| 32 | 10.16 (8.32–11.52) | 7.28 (6.97–8.28) | 0.637 (0.606–1.326) | 6.526 (4.528–154.707) |

Cold time measures launch to the first checked result over three new processes per tool at 4, 8 and 32 elements, and two per tool at 16 elements. It includes loading, model preparation and the first solve. Both runs reuse available on-disk caches. Installation and one-time Julia package precompilation happen beforehand.

Load-update time measures 50 requests after eight warm-ups in an existing process. Each request changes the tip force and verifies the response. Rumoca reevaluates the prepared Modelica session. OpenJFEM reuses the parsed deck and calls its general SOL 101 API, which assembles the sparse system, applies constraints, factors it and recovers fields. Both times include sending the request and reading the three values. At 32 elements the Rumoca session returned a changed-load result in 0.637 ms versus 6.526 ms for OpenJFEM. OpenJFEM reached the first result sooner at every mesh size.

In the 32-element warm run, OpenJFEM reported medians of 2.656 ms for sparse assembly and 3.398 ms for the static case including recovery. Its separately instrumented CLI reported 0.508 ms in factorization and 0.069 s in model construction after reading the deck. A separate `rumoca sim bench` run measured 12.90 s for source loading and translation and 0.339 s for solver preparation. Rumoca's Modelica evaluation includes assembly and the banded solve in the same function. These phase measurements come from the tools' own clocks.

The benchmark covers planar linear static bending and these two tool workflows. Both projects' general-purpose capabilities extend beyond this small beam case.

The historical native Rumoca executable has SHA-256 `386a685bf49cea789e15a95547ed72b17e6f1bd657c9f1a01ffcb3180e9b18e1`. The official x86-64 Julia archive has SHA-256 `0f2e18c8dea60a2c8711d089cd9612f7a8df394b89e5208096fe5867647e0908`. [Deck and Julia lockfile checksums](./openjfem-inputs.sha256)

The earlier guide measurement used the persistent CPU WebAssembly configuration. After setup, 50 Chromium slider updates measured a median of **0.85 ms** for setting the input and reading the solved nodal values (0.50–1.30 ms). The complete input handler through drawing the contour took **1.10 ms** (0.80–1.70 ms). Observing the rendered update after two animation-frame callbacks took **33.10 ms** (32.80–33.40 ms). The visible compute-time readout measures the first interval. The 0.637 ms value in the paired table is the native CLI round trip for three requested values.

## Historical startup and source loading

A separate 32-element profile timed the same first-result request on the same CPU. The table gives medians in seconds over three instrumented processes. Phase medians are computed independently.

| Phase | Rumoca full root | Rumoca five-file source set | OpenJFEM |
|---|---:|---:|---:|
| Launch to compiler or script entry | 0.034 | 0.040 | 0.203 |
| Load library root or Julia packages | 6.070 | 0.040 | 4.788 |
| Parse the Modelica entry or parse and build the BDF | 0.001 | 0.001 | 0.708 |
| Translate the reachable Modelica model to DAE or solve and recover SOL 101 fields | 2.679 | 0.048 | 1.700 |
| Prepare session and compute initial result, or extract and encode Julia results | 0.492 | 0.389 | 0.305 |
| Return values | 0.000301 | 0.000301 | 0.000179 |
| Launch to first checked result | **9.266** | **0.491** | **7.848** |

The full Rumoca library spent most of its time restoring and registering the source root and translating the reachable model to DAE. The focused run used the same executable and the same `cantilever` and `solveBandedSPD` functions. It returned identical signed displacement, rotation and reaction. It supplied only the package declarations and the two functions ACA01 needs. This reduces setup for the small model. OpenJFEM's dominant measured startup phase was loading its Julia packages.

In the separate Rumoca preparation profile, DAE-to-Solve lowering took 0.120 s and backend construction took 0.213 s. The normal CLI combines session preparation and initial evaluation before its protocol handshake. The staged measurements above retain that boundary. The main table uses the full library root.

Two additional runs used five fresh processes per command on the same CPU. Every process checked the same three signed outputs. The first-result comparison stops when the controller reads the three outputs from each tool. The scenario command includes simulation to the end of its 1 ms window, CSV export and reading back its first row.

| ACA01 n32 launch path | Standalone entry experiment, s | Checkout scenario experiment, s |
|---|---:|---:|
| Rumoca first-result session, five source files | 0.897 (0.421–1.193) | 1.670 (1.504–1.742) |
| Julia / OpenJFEM first result | 10.344 (7.622–12.350) | 12.464 (11.846–16.315) |
| Rumoca five-file scenario through CSV readback | 1.143 (0.780–1.362) | 1.418 (0.974–2.443) |

The standalone session ran an isolated copy of ACA01 with the CLI's default solver selection. In that run it returned the first result 11.5× sooner than OpenJFEM. The checkout run used the scenario's `rk-like` setting and the model in its original directory, which the CLI treats as a compile unit with neighboring sources. The first-result session was 7.47× faster in that run. The ordinary CSV commands were 9.05× and 8.79× faster in the two runs. Both runs used an existing Rumoca artifact cache and Julia's shipped system image and prepared package depot. Installation and package precompilation were outside the timer. The checkout run overlapped a docs cache build on other cores.

## Rerun on Linux x86-64

Run from the Rumoca checkout with a native `rumoca` CLI on `PATH`. The historical measurements use commit `4c8df60d8964b3b4284c1e3da412cd9d0e25b445` and Rumoca 0.11.1. Set `RUMOCA_BIN` to that executable to match the historical compiler. The Nix shell pins Julia 1.13.1 and its archive hash. The setup script fetches OpenJFEM commit `010de94a81ef92e822404dd8467a87a68df564e1` into the temporary run directory, instantiates its committed Julia manifest and loads its standard precompile workload. The first setup takes several minutes.

```sh
export FEA_BENCH_RUN="$(mktemp -d)"
export RUMOCA_BIN="$(command -v rumoca)"
nix-shell infra/modelica_models/tools/fea_bench/shell.nix --run '
  tools=infra/modelica_models/tools/fea_bench
  bash "$tools/prepare-openjfem.sh" "$FEA_BENCH_RUN"
  RAYON_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 taskset -c 2 "$RUMOCA_BIN" sim \
    --source-root modelica/Rumoca --cache-dir "$FEA_BENCH_RUN/rumoca-cache" \
    examples/models/ACA01.mo --model ACA01 --t-end 0.001 --dt 0.001 \
    -o "$FEA_BENCH_RUN/cache-prime.csv"
  python3 "$tools/compare.py" \
    --rumoca "$RUMOCA_BIN" --source-root modelica/Rumoca \
    --julia "$(command -v julia)" --depot "$FEA_BENCH_RUN/depot" \
    --openjfem "$FEA_BENCH_RUN/OpenJFEM" --cache "$FEA_BENCH_RUN/rumoca-cache" \
    --out "$FEA_BENCH_RUN/paired" --cpu 2 --cold 3 --warmups 8 --requests 50
  python3 "$tools/summarize.py" "$FEA_BENCH_RUN/paired/samples.jsonl"
'
```

Choose a logical CPU allowed by `taskset -pc $$`. Use `--meshes 32 --cold 1 --requests 2` for a quick verification after setup. The driver stores every signed result, load, timing and solver reply in `samples.jsonl`. It stops if either solver exceeds ACA01's 0.5% tolerance. The checked values include tip displacement, tip rotation and the external root reaction.

To repeat the 32-element startup profile, use the same prepared directory in the Nix shell. The recorded profile used CPU 2. The profiler logs tool phase boundaries and first-result timestamps. `rumoca sim bench --json` separately reports the compiler and solver preparation timers.

```sh
tools=infra/modelica_models/tools/fea_bench
python3 "$tools/profile-phases.py" \
  "$RUMOCA_BIN" modelica/Rumoca "$FEA_BENCH_RUN/rumoca-cache" examples/models/ACA01.mo \
  "$(command -v julia)" "$FEA_BENCH_RUN/OpenJFEM" "$FEA_BENCH_RUN/depot" \
  "$FEA_BENCH_RUN/startup-profile"
RAYON_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 taskset -c 2 "$RUMOCA_BIN" sim bench \
  --json --source-root modelica/Rumoca --cache-dir "$FEA_BENCH_RUN/rumoca-cache" \
  examples/models/ACA01.mo --model ACA01 --t-end 0.001 --dt 0.001
```

The pinned OpenJFEM repository supplies the decks and its `Project.toml` and `Manifest.toml`. It remains an external AGPL-3.0 checkout. The Modelica model and benchmark driver are independent Rumoca code. [OpenJFEM license](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/LICENSE) · [Euler–Bernoulli beam formulation](https://teachbooks.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

To repeat the five-file checkout comparison, use the prepared directory and Julia shell above. This benchmark configuration exercises the focused source set. Pass `examples/simulation/rumoca-scenario.aca01.toml` to measure the native benchmark's full-library configuration.

```sh
tools=infra/modelica_models/tools/fea_bench
python3 "$tools/compare.py" \
  --scenario "$tools/rumoca-scenario.aca01-focused.toml" \
  --rumoca "$RUMOCA_BIN" --julia "$(command -v julia)" \
  --openjfem "$FEA_BENCH_RUN/OpenJFEM" --depot "$FEA_BENCH_RUN/depot" \
  --cache "$FEA_BENCH_RUN/rumoca-cache" --out "$FEA_BENCH_RUN/focused-startup" \
  --cpu 2 --cold 5 --requests 0
python3 "$tools/summarize.py" "$FEA_BENCH_RUN/focused-startup/samples.jsonl"
```

## Run the upstream validation protocol

In the same Nix shell after setup, expand the checkout for the representative reference suite and retain its results in the run directory. The upstream default runs 24 representative analyses and checks 44 quantities. The full analytical mesh sweep and the original uCRM-9 cases have separate upstream entry points. [Upstream replay instructions](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/README.md#reproduce-the-comparisons)

```sh
checkout="$FEA_BENCH_RUN/OpenJFEM"
git -C "$checkout" sparse-checkout add validation/analytical validation/references validation/cases
JULIA_DEPOT_PATH="$FEA_BENCH_RUN/depot" OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 \
  julia --startup-file=no --threads=1 --gcthreads=1 --project="$checkout" \
  "$checkout/validation/run_public_suite.jl" --verbose --output-dir "$FEA_BENCH_RUN/public-suite"
```
