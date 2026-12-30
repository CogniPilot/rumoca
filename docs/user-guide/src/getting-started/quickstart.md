# Quick Start

This page assumes `rumoca` is on your `PATH`
([Installation](./installation.md)). If you are working from a source
checkout, replace `rumoca` with `cargo run -p rumoca --release --`.

## Simulate a Model Directly

Save this as `Ball.mo`:

```modelica
model Ball
  Real x(start=10);
  Real v(start=1);
  parameter Real g = 9.81;
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    reinit(v, -0.8*pre(v));
  end when;
end Ball;
```

Then run:

```bash
rumoca sim Ball.mo --t-end 10
```

Rumoca compiles the model, simulates to `t = 10 s`, and writes an HTML report
(`Ball_results.html` by default) with interactive plots of every variable.
The model name is inferred from the file; pass `--model` to pick a specific
class.

Useful options:

```bash
rumoca sim Ball.mo --model Ball --t-end 10 --solver rk-like --dt 0.01 -o ball.html
```

Use `--source-root` for packages that are not in the same source tree:

```bash
rumoca sim my_model.mo \
  --model MyPackage.MyModel \
  --source-root target/msl/ModelicaStandardLibrary-4.1.0
```

## Export a matrix

Use `realFFT` alone to compute amplitudes and phases. It prepares no export
matrix and writes no file.

To publish a spectrum, call `realFFTwriteToFile` as a separate statement at
a sample or terminal event. Rumoca keeps the latest matrix in memory under
the label supplied by the model. The label grants no access to host files.
Leave the Boolean return value unassigned. The default MAT format is v4.
You can specify `format="6"` or `format="7"` in the call. Rumoca encodes
this array only when you request an export.

To save the final spectrum, choose a new file on the command line.

```bash
rumoca sim Spectrum.mo -o analysis.mat
```

For an explicit `Modelica.Utilities.Streams.writeRealMatrix` call in a
`when initial()` algorithm, you can assign the result to a Boolean.
Pass a fixed Real matrix parameter and a local output label. The Boolean
becomes true once the simulation holds the encoded MAT v4, v6 or v7
buffer. To add another matrix to a v4 buffer, use the same label and
`append=true` in the same branch. A matching matrix name replaces that
record. The other records remain available.

When the model publishes several labels, select one to export its complete
buffer in the requested format.

```bash
rumoca sim Spectrum.mo --matrix current.mat -o analysis-current.mat
```

MAT export fails if the destination exists or the selected matrix was never
produced. Use `-o trace.csv` for the time series.

## Run a Scenario

The preferred repeatable workflow is a colocated `rumoca-scenario.toml` scenario file
that records the model, solver, plots, and viewer settings in one place:

```bash
rumoca sim -c examples/simulation/rumoca-scenario.ball.toml
```

Interactive examples use the same command shape:

```bash
rumoca sim -c examples/interactive/quadrotor/rumoca-scenario.acro.toml
```

Generate a commented starter scenario and validate it without running:

```bash
rumoca sim init > rumoca-scenario.toml
rumoca sim check -c rumoca-scenario.toml
```

See [Scenario Files](../simulation/scenario-tomls.md) for the full format.

## Compile or Generate Code

List the built-in code generation targets:

```bash
rumoca targets
```

Render a target:

```bash
rumoca compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target c-ode \
  --output /tmp/decay_c_ode
```

Dump an intermediate representation of the compiler instead:

```bash
rumoca compile Ball.mo --emit dae-mo     # the DAE as Modelica source
rumoca compile Ball.mo --emit solve-json # the solver IR as JSON
```

## Next Steps

- Build a model from scratch in [Your First Model](./first-model.md).
- Learn the scenario format in
  [Scenario Files](../simulation/scenario-tomls.md).
- Explore the full [CLI reference](../tools/cli.md).
