# Quick Start

Start with a ball thrown upward. In a few commands you can inspect the
equations, see the first bounce and check a value against pencil-and-paper
physics. You need only the [Rumoca CLI](./installation.md) on your `PATH`
and a writable directory. No Modelica libraries or Python packages are
required. From a source checkout, you can replace `rumoca` with
`cargo run -p rumoca --release --`.

## Simulate a Model Directly

Save the following text as `Ball.mo`. The height `x` is in metres, the
upward velocity `v` in metres per second and gravity `g` in m/s².
`der(x)` means the time derivative of height. At impact, `reinit` reverses
the incoming velocity and keeps 80% of its magnitude.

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

Run `rumoca compile Ball.mo --model Ball --emit flat-mo` and look for
`der(x) = v` and the `when` clause. Then simulate in the same directory.
The default run for this file ends at 1 s, before impact. Use the
longer interval below to see the bounce.

```bash
rumoca sim Ball.mo --t-end 10
```

Open `Ball_results.html` in a browser. The position curve turns upward
when the velocity jumps from about −14.04 to +11.23 m/s, near 1.53 s.
If the file defines several models, use `--model Ball` to select this one.

For a numerical check, run
`rumoca sim Ball.mo --model Ball --t-end 3 --dt 0.1 -o ball.csv`.
Before impact, `x(t) = 10 + t − 9.81 t²/2`. The row at one second should
read approximately `1,6.095,-8.81` under `time,x,v`. Around the impact
you may see extra rows for the two sides of the jump. Read the time
column instead of inferring time from the row number.

For a more closely sampled HTML plot with an explicit solver, run

```bash
rumoca sim Ball.mo --model Ball --t-end 10 --solver rk-like --dt 0.01 -o ball.html
```

You have a working model and a numerical check. Continue with
[Your First Model](./first-model.md) to predict how a parameter change
affects a measurement. To reuse the ball, skip to
[Run a Scenario](#run-a-scenario) or [inspect its equations](#inspect-the-ball-equations).

## Add a library when you need one

The next command is a template for a different project. Replace the file
and model name with your own and supply an installed
[Modelica Standard Library](../language/libraries.md) directory.

```bash
rumoca sim my_model.mo \
  --model MyPackage.MyModel \
  --source-root target/msl/ModelicaStandardLibrary-4.1.0
```

## Export a matrix

A time trace such as `ball.csv` needs no matrix export. A MAT file
requires the model to publish a matrix.

<details>
<summary>Optional export for a separate spectrum model</summary>

The commands below assume you already have a `Spectrum.mo` file that
publishes the indicated matrices.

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

</details>

## Run a Scenario

For a repeatable batch run, copy the [minimal scenario](../simulation/scenario-tomls.md#a-minimal-batch-scenario)
into `rumoca-scenario.toml` beside your model. Set `file = "Ball.mo"`.
Run `rumoca sim -c rumoca-scenario.toml` and open `Ball_results.html`.

<details>
<summary>Run the saved repository example</summary>

Run this from the repository root to simulate for ten seconds using the
saved plot settings.

```bash
rumoca sim -c examples/simulation/rumoca-scenario.ball.toml
```

</details>

Interactive examples use the same command shape and need their own
assets and viewer setup. You can skip them for this tutorial.

```bash
rumoca sim -c examples/interactive/quadrotor/rumoca-scenario.acro.toml
```

For a template with interactive settings, use a fresh directory. The
redirection below overwrites an existing scenario. The generated file
contains active sample settings and references a different model.
`sim check` validates the configuration without running it.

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

From the repository root, render a smooth decay model to C. Use a fresh
output directory in place of the example path if needed.

```bash
rumoca compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target c-ode \
  --output /tmp/decay_c_ode
```

### Inspect the ball equations

In the directory containing `Ball.mo`, choose the view you need.

| View | Command |
|---|---|
| Readable equations and the impact rule | `rumoca compile Ball.mo --model Ball --emit flat-mo` |
| Differential-algebraic equations (DAE) with events | `rumoca compile Ball.mo --model Ball --emit dae-json` |
| Solver representation | `rumoca compile Ball.mo --model Ball --emit solve-json` |

The JSON commands print to standard output. Append `-o ball.json` to
save the selected representation.

<details>
<summary>Optional diagnostic. Why does the Modelica DAE exporter reject Ball?</summary>

Run these commands separately. **Expect the first to fail** with
`unsupported-feature:events` because this exporter cannot represent the
impact. The second prints JSON. You can still simulate Ball directly.

```bash
rumoca compile Ball.mo --emit dae-mo     # the DAE as Modelica source
rumoca compile Ball.mo --emit solve-json # the solver IR as JSON
```

</details>

## Next Steps

- Build a model from scratch in [Your First Model](./first-model.md).
- Learn the scenario format in
  [Scenario Files](../simulation/scenario-tomls.md).
- Explore the full [CLI reference](../tools/cli.md).
