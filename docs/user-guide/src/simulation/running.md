# Running Simulations

For the optional Lab survey and `rumoca sim hardware`, see
[Choose hardware settings](./hardware.md).

Start with a direct run to check the equations. Save the settings in a
scenario when you need to repeat a run or share it.

## Direct Runs

Save [the quick start model](../getting-started/quickstart.md) as
`Ball.mo`. From the directory containing the file, run the following.

```bash
rumoca sim Ball.mo --model Ball --t-end 10 --solver rk-like
```

Open `Ball_results.html` and look for the first velocity jump near
1.533 s. Append `-o ball.csv` to get columns `time,x,v` instead.
Use `--dt 0.01` to request output every 0.01 s. The solver can take
other steps in between, and events can add rows close together.
Use the time column when aligning traces.

Direct runs start at the model's finite `experiment(StartTime)`, or zero.
`--t-end` sets an **absolute** end time. Without it, Rumoca uses a finite
`StopTime` at or after the start, otherwise one second after the start.
For example, with `StartTime = 2` and no stop time, a run ends at 3 s.
Use `--t-end 2` in that case to get only the initialized sample.

## Scenario Runs

Copy the [minimal batch scenario](./scenario-tomls.md#a-minimal-batch-scenario)
into `rumoca-scenario.toml` next to `Ball.mo` and set `file = "Ball.mo"`.
Run `rumoca sim -c rumoca-scenario.toml` to regenerate the HTML report.

<details>
<summary>Run the repository scenario from a checkout</summary>

From the repository root, the command below selects the bundled
ten-second configuration and plot settings. If an older batch scenario
has an empty `[signals]` table, the native CLI can select the scheduled
runner and report `Config missing [input] section`. Remove that empty
table for a batch-only run, or use the minimal batch file above.

```bash
rumoca sim -c examples/simulation/rumoca-scenario.ball.toml
```

</details>

## Repository Simulation Scenarios

Run these commands from the root of a Rumoca source checkout. Paths in
each scenario refer to files relative to the scenario's directory.

### SympyDecay

Try a one-state model before exploring larger systems. From the repository
root, run `rumoca sim examples/models/SympyDecay.mo --model SympyDecay --t-end 2 --dt 0.25 -o decay.csv`.
The decay rate is 0.5 per second, so the solution from one is
`x(t) = exp(-0.5 t)`. Look for `x` near 0.36788 in the last row.
The scenario below runs the same equation for 10 s, so the last
value is closer to 0.006738. Compare values at the same time.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.sympy_decay.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.sympy_decay.toml
```

### Ball

For a three-second trace, run
`rumoca sim examples/models/Ball.mo --model Ball --t-end 3 --dt 0.1 -o ball.csv`.
The [event equations](../language/events.md) explain the velocity jump.
For a ten-second report and its saved plot settings, run the scenario below.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.ball.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.ball.toml
```

To see how the impact time depends on the initial conditions, run
[Sensitivities through a bounce](bouncing-ball.md).

### SwitchedRLC

A voltage step at 0.5 s drives a series inductor and a parallel resistor
and capacitor. Compare the voltage `V` with the source `Vs`, and check
that the branch currents sum to `i_L`.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.switched_rlc.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.switched_rlc.toml
```

### NeuralODETensor

A tensor-shaped Neural ODE with matrix-vector network layers and a phase
portrait plot:

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_ode_tensor.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_ode_tensor.toml
```

See [Neural ODEs](../language/neural-odes.md) for the model structure and
parameter-count formula.

### NeuralPredatorPrey

A Lotka-Volterra-style Neural ODE whose tensor network predicts per-capita
growth rates for prey and predator populations:

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_predator_prey.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_predator_prey.toml
```

### NeuralLatentOscillator

Allow more time for this example than for the two-state spiral.
Eight continuous states feed a three-channel decoder. The model supplies
19,339 coefficients at its default width. Simulation evaluates the network
with those values held fixed.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_latent_oscillator.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_latent_oscillator.toml
```

### NeuralODEBackprop

A native backpropagation training demonstration. The model makes weights into
states, computes mini-batch vector-field loss, and integrates gradient-descent
updates directly:

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_ode_backprop.toml
```

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_ode_backprop.toml
```

## Driving a Session from Another Process

`rumoca sim --serve-stdio` steps a session under external control, one JSON
message per line. See [Driving a Session over stdio](./stdio-session.md).

## What a Run Produces

- **Batch runs** write an HTML report by default. Use `-o trace.csv` for
  a time series. [MAT export](../getting-started/quickstart.md#export-a-matrix)
  requires the model to publish a matrix.
- **Interactive runs** can include a viewer or external inputs. See
  [Interactive Simulation](./interactive.md) for the setup.

## Benchmarking

`rumoca sim bench` measures compile time, preparation time, and hot
simulation throughput separately — useful when you care about iteration
speed on a large model or are comparing solver settings:

```bash
rumoca sim bench Ball.mo --model Ball
rumoca sim bench -c rumoca-scenario.toml
```

## Caching

Rumoca can reuse cached compilation artifacts. The inputs, settings and
compiler version can affect reuse. Check `rumoca cache status` before
comparing timings. Use `--cache-dir` to isolate an experiment and
`rumoca cache prune` to trim the cache.
