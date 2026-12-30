# DE440s ephemeris benchmark

The Rust `xtask` runs Rumoca's Modelica parser and evaluator compiled with OpenModelica, followed by Ephemerides.jl 1.2.1 on the same pinned DE440s kernel. It can also measure the Rumoca-generated native evaluator. It checks the kernel SHA-256 and compares all six state components at 33 epochs spanning roughly 63 years. Maximum allowed component errors are 1 mm for position and 10 nm/s for velocity. Timed workloads also compare checksums.

The repository's `.#julia` and `.#full` shells provide Julia 1.11. The full shell also provides OpenModelica and a native C toolchain. The benchmark uses the Julia project in this directory because Ephemerides.jl 1.2.1 requires PreallocationTools 0.4, while the templates pin 1.1.2. Instantiate this project's lockfile and run from the Rumoca workspace.

```sh
nix develop .#julia --command julia --compiled-modules=existing \
  --project=examples/benchmarks/ephemeris -e 'using Pkg; Pkg.instantiate(; allow_autoprecomp=false)'
nix develop .#full --command cargo xtask verify ephemeris-benchmark
```

To opt into the Rumoca-generated `rust-ode` evaluator, pass a built Rumoca CLI. The performance gate includes the time to read and decode the record window, amortized over all 20,000 queries, and compares it to the warmed Julia query. Printed results also give the native time with the already decoded window.

```sh
nix develop .#full --command cargo xtask verify ephemeris-benchmark \
  --msl-root /path/to/msl --rumoca /path/to/rumoca --require-faster
```

OpenModelica needs Modelica Standard Library 4.1.0. Use `--msl-root` if Modelica and ModelicaServices are outside the compiler's search path, and `--omc` or `--julia` for explicit executables. An equivalent non-Nix environment can run the same commands with Julia 1.11 or newer. The command uses existing Julia precompile caches where available and warms up the reference before timing it. On Linux, `taskset -c <core>` can pin both runs to the same core. The benchmark uses a POSIX monotonic clock for Modelica and Julia's elapsed timer for the reference.

Index times average 256 opens with a warm filesystem cache. Both query workloads use the Moon relative to the Earth–Moon barycentre in J2000, with 20,000 increasing TDB epochs spaced 600 seconds apart. The report uses the median of five query runs. It excludes compilation and runtime startup. Modelica's uncached query reopens the file and decodes a record every time. Its cached query reuses the current decoded record until the epoch crosses into a different record. Julia queries its already-open, memory-mapped provider. These scopes show the cost of record reuse and compare the two steady-state query paths.

The native query uses Modelica's `Type2StateQuery` block with the DE440s lunar coefficient count. Rust binds the generated input and output slots and selects records from the preloaded window. The Modelica parser and native evaluator exchange record data through benchmark-only text, whose serialization and loading are outside the timers. The native arithmetic comes from Rumoca's C export compiled with `-O3 -march=native`.

On one Ryzen 9 5950X logical CPU, Rumoca 0.11.1, OpenModelica `a96aa1a-cmake`, and Julia 1.11.9 measured the following. Across the 33 states, the largest component differences were 0.18 µm in position and 3.4 × 10⁻¹³ m/s in velocity. The native evaluator passed `--require-faster`.

| Measurement | Time |
| --- | ---: |
| Index load, Modelica parser | 106 µs |
| Index load, Ephemerides.jl | 1,209 µs |
| Cached query, Modelica compiled with OpenModelica | 1,318 ns |
| Uncached query, Modelica compiled with OpenModelica | 28,266 ns |
| Cached query, Ephemerides.jl 1.2.1 | 179 ns |
| Cached query, previous Rumoca-generated C evaluator | 79 ns |
| Previous Rumoca-generated C query with amortized Modelica record preload | 125 ns |

These historical results used the C backend. The current benchmark measures generated Rust and needs a fresh run for comparison. Reading and decoding the lunar record window took 916 µs. The native query with that cost included was 1.43× as fast as the warmed Julia query on this workload.

The Julia package is an MIT-licensed benchmark reference. Both readers use JPL's original kernel under NAIF's redistribution terms. [Ephemerides.jl v1.2.1 license](https://github.com/JuliaSpaceMissionDesign/Ephemerides.jl/blob/v1.2.1/LICENSE), [NAIF kernel rules](https://naif.jpl.nasa.gov/naif/rules.html), [Park et al. (2021)](https://doi.org/10.3847/1538-3881/abd414), [Acton (1996)](https://doi.org/10.1016/0032-0633%2895%2900107-7)
