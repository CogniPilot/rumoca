# Command-Line Interface

From the repository root with `rumoca` on your path, try
`rumoca sim examples/models/SympyDecay.mo --model SympyDecay --t-end 10 --dt 0.01 -o decay.csv`.
Open `decay.csv` and look for `time,x`. With `x(0) = 1` and decay rate
0.5 per second, `x(10)` should be close to `exp(-5) ≈ 0.006738`. Here
`--dt` requests an output grid. With the default `auto` setting on this
model, the solver chooses its internal steps.
For two more checks, [simulate a switched circuit and a neural ODE](https://github.com/CogniPilot/rumoca/blob/main/examples/codegen/README.md#try-a-circuit-and-a-neural-ode).

These are common commands. Use `rumoca --help` for the full list and
`rumoca build-info` to record the build used for an experiment.

```text
rumoca <COMMAND>

Commands:
  compile      Compile a Modelica file
  sim          Compile and simulate a model/scenario (subcommands: check, init, bench)
  fmt          Format Modelica files
  lint         Lint Modelica files
  completions  Print shell completion scripts
  targets      List built-in code generation targets and their capabilities
  cache        Inspect or prune the shared Rumoca cache
```

A global `--cache-dir <DIR>` overrides the on-disk cache root for any
subcommand.

## `rumoca sim`

Direct model run:

```bash
rumoca sim path/to/Model.mo --model Package.Model --t-end 10
```

Scenario run:

```bash
rumoca sim -c path/to/rumoca-scenario.toml
```

| Option | Meaning |
|---|---|
| `-c, --config <CONFIG>` | Run a simulation scenario such as `examples/simulation/rumoca-scenario.sympy_decay.toml` |
| `-m, --model <MODEL>` | Main model/class to compile (auto-inferred when omitted) |
| `--source-root <PATH>` | Specify a file or directory. Repeat for more roots. `MODELICAPATH` entries follow these roots |
| `--solver <SOLVER>` | `auto`, `bdf`, `rk-like`, `velimplicit`, or `fixed-step` — see [Solvers and Accuracy](../simulation/solvers.md) |
| `--t-end <T_END>` | Batch end time. Direct runs start at the model's `experiment(StartTime)` and default to its `experiment(StopTime)`, else one time unit after the start; batch scenarios use `[sim].t_end`; interactive runs are user-terminated |
| `--dt <DT>` | Optional fixed output interval; chosen automatically if omitted |
| `-o, --output <OUTPUT>` | HTML report (default `<MODEL>_results.html`), CSV trace or MAT file when a model matrix is available |
| `--input <NAME=VALUE>` | Initial value of a model input for `--serve-stdio` (repeatable; refused in a batch run) |
| `--serve-stdio` | Serve one session over stdin/stdout as JSON lines instead of running a batch simulation; see [Driving a Session over stdio](../simulation/stdio-session.md) |
| `--inspect <MODE>` | Inspect structure, values or derivatives. See `rumoca sim --help` for linearization, objective gradients and trajectory sensitivities |
| `--at <NAME=VALUE,...@T>` | Evaluation point for `--inspect eval\|jacobian` |

For the solvers in your build, look under **Possible values** for
`--solver` in `rumoca sim --help`. Start with `auto` if unsure.

A scenario resolves relative `source_roots` from the directory containing
the TOML file. Passing `--source-root` replaces that list. Relative paths
on the command line start in your working directory.

`sim check` validates the simulation configuration. It does not prove
that the model compiles or integrates successfully. For a batch run, omit
unused I/O tables. Even an empty `[signals]` table selects the scheduled
runner, which expects `[input]`.

| Subcommand | Purpose |
|---|---|
| `rumoca sim check -c rumoca-scenario.toml` | Validate a simulation scenario without running it |
| `rumoca sim init` | Print an editable scenario template to standard output |
| `rumoca sim bench` | Benchmark compile, preparation, and hot simulation throughput |

The starter includes active input, HTTP and WebSocket settings alongside
the comments. Replace the model and scene placeholders before running it.
For a first batch run, try `rumoca sim -c examples/simulation/rumoca-scenario.sympy_decay.toml`
from the repository root.

The native CLI reads interactive viewer settings from `[transport.http]`.
If that table is present, supply `port` even when the scene file is set.

## `rumoca compile`

To check a derivative before exporting code, run
`rumoca compile examples/models/SympyDecay.mo --model SympyDecay --inspect jacobian --at x=3@0 --format json`.
At time zero with `x = 3` the rate `-k*x` changes by −0.5 per unit of
state and −3 per unit of rate constant. Look for those entries in
`state_jacobian.matrix` and `parameter_jacobian.matrix`.

For inspection and code generation, choose the flag that matches the output.

- **`--emit`** accepts `ast-json`, `flat-json`, `dae-json` and `solve-json`.
  Only `flat-mo` and `dae-mo` have Modelica output. `ast-json` parses
  the input file alone and ignores `--model` and `--source-root`.
  `--emit provenance-json` records how the compiler resolved each
  class-typed component instance. The record includes its
  instantiated and declared class, the class's file and bases, whether a
  redeclaration changed it, its declaration's modifiers and its parameters.
- **`--target <id|dir|file.jinja>`** runs code generation: a built-in target
  id (see `rumoca targets`), a directory containing `target.toml`, or a raw
  Jinja template.
- **`--phase <ast|flat|dae|solve>`** picks which IR a *raw* `.jinja`
  template receives (default `dae`). Ignored for built-in and directory
  targets, which declare their own IR.

The patterns below assume you supply `Model.mo` and, for the last
command, `my.jinja`. For runnable files see
[Custom Targets](../codegen/custom-targets.md).

```bash
rumoca compile Model.mo --emit dae-mo                 # DAE as Modelica, to stdout
rumoca compile Model.mo --emit solve-json -o out.json # solver IR as JSON
rumoca compile Model.mo --target c-ode -o out/      # checked Solve target
rumoca compile Model.mo --target my.jinja --phase flat
```

`compile` shares `--model`, `--source-root`, `--inspect`, and `--at` with
`sim`, and adds `-v/--verbose` for friendly per-phase progress lines.

## `rumoca fmt` and `rumoca lint`

See [Formatter and Linter](./fmt-lint.md).

## `rumoca targets`

Prints the built-in code generation targets with their consumed IR stage,
generation mode, deployment class, readiness level, and per-feature support
columns, including native/scalar tensor support such as `matmul`, `linsolve`,
`elem`, and `stencil`. See [Targets and Templates](../codegen/targets.md).

## `rumoca cache`

Compilation artifacts are cached under the platform cache directory.

```bash
rumoca cache status          # size and entry counts
rumoca cache prune           # remove oldest cache files until under a size limit
```

Both accept `--root` (or the global `--cache-dir`) to operate on a
non-default location. Sizes are disk space: each entry's allocated blocks
plus one block for its access marker.

The cache also limits itself. Writes check its size at most once every 10
minutes; once it holds more than 10 GiB, the following writes each trim one
of its shards, removing the least recently used entries, until it is back
near 8 GiB. No single write walks the whole cache.

## `rumoca completions`

```bash
rumoca completions bash   # or zsh, fish, ...
```

## Environment

- `MODELICAPATH` — `:`-separated library roots, appended after explicit
  `--source-root` flags.

Use CLI flags and scenario keys for reproducible settings. In build
recipes, `RUMOCA` typically names the executable a script or macro runs.
