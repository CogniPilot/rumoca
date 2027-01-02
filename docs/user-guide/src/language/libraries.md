# Using Modelica Libraries

Real models build on libraries — most importantly the
[Modelica Standard Library](https://github.com/modelica/ModelicaStandardLibrary)
(MSL). This chapter explains how Rumoca finds library code.

## Source Roots

A *source root* is a file or directory added to the compiler's search path.
When a model references `Modelica.Blocks.Continuous.PID`, Rumoca resolves
the name through the source roots you configured.

The [coffee model](../getting-started/first-model.md) needs no library.
For a model with dependencies, pass `--source-root` once per extra file
or directory. The following is a template. Substitute your file, class
and installed library paths. Omit the last flag if you have no helper file.

```bash
rumoca sim my_model.mo \
  --model MyPackage.MyModel \
  --source-root target/msl/ModelicaStandardLibrary-4.1.0 \
  --source-root helper.mo
```

In a `rumoca-scenario.toml` scenario, use the top-level `source_roots` key with paths
relative to the scenario file. Put this line before any table header.

```toml
source_roots = ["../modelica_libraries"]
```

For workspace-wide editor, playground, and docs examples, use
`rumoca-workspace.toml` (see [VS Code Extension](../tools/vscode.md)).

## MODELICAPATH

Rumoca also honors the standard `MODELICAPATH` environment variable.
Entries (`:`-separated) are appended after explicit `--source-root` flags,
so system-wide library installs resolve without per-command flags.

## Pinned Dependencies for the Repository Examples

The examples in the Rumoca repository use pinned library versions declared
in `examples/modelica_dependencies.toml`. Fetch them once:

```bash
cargo xtask repo modelica-deps ensure
```

This step needs network access unless the dependencies are already
available. Check `examples/rumoca-workspace.toml` for the expected paths
under `target/`. For a local MSL checkout, include the directory
containing the package directories and `Complex.mo`. The repository
pin expects `Modelica 4.1.0/package.mo` below that root. Also make
`ModelicaServices` available if your model depends on it.

## Library-Backed Scenarios

The library-backed scenarios live with the other batch runs under
`examples/simulation/`, but they belong conceptually here because the main
thing they demonstrate is package/source-root resolution.

### KalmanFilter

A constant-velocity target tracked from position measurements by a linear
Kalman filter from `Rumoca.Estimation.LinearKalman`. The filter runs in a
clocked partition: it predicts every 0.1 s and takes a position measurement
every tenth step. The covariance trace grows with each predict and drops at
each measurement, settling into a repeating sawtooth.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.kalman_filter.toml
```

### PIDMSL

Compare the state `x` with the controller output `pid.y`. The PID block
responds to the error `1 - x`.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.pidmsl.toml
```

### SwitchedRLC_MSL

Compare `capacitor.v` with `V` in the [standalone circuit](../simulation/running.md#switchedrlc)
after the voltage step at 0.5 s. Both voltages are in volts.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.switched_rlc_msl.toml
```

For a local book build, run `cargo xtask repo modelica-deps ensure` before
building if you want these blocks to compile against the pinned libraries.

## Packages and `within`

Library code is organized as Modelica packages, either as a single `.mo`
file or as a directory tree with `package.mo` files. The `within` clause at
the top of a library file records which package the file belongs to. When you
add a library directory, check that the name following `within` matches
the enclosing package. Finding the source is the first step. Compiling a
model also depends on the [language features](./support-status.md) it uses.

## Practical Tips

- Record the library version and source roots alongside the scenario.
- To separate parsing from resolution, try `rumoca compile examples/models/PIDMSL.mo --emit ast-json`
  from the repository root. This can succeed without MSL. To simulate it,
  supply the library root too.
- If a name does not resolve, check
  [Troubleshooting](../troubleshooting.md) — the usual cause is a missing or
  wrong source root.
