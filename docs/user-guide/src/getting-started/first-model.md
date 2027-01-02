# Your First Model

Start with a prediction you can check by hand. The examples are editable
in the online guide. To reproduce the plots locally, save each model in a
file with its name and the `.mo` extension and use the
[installed CLI](./installation.md). Both models are self-contained.

## A Cooling Cup of Coffee

Treat a well-mixed drink as one temperature `T`. The room stays at
`T_amb`. Under Newton's law of cooling, the larger the temperature
difference, the faster the drink cools. The parameter `tau` sets the time
scale in seconds. If you tried the README's `Decay` model, the same
law applies here. The fraction of the initial temperature difference
remaining is `(T - T_amb) / (90 - T_amb)`. Its decay rate is `1/tau` per second.

```modelica,interactive
model Coffee "Newton's law of cooling"
  parameter Real T_amb = 20.0 "Ambient temperature [degC]";
  parameter Real tau = 300.0 "Cooling time constant [s]";
  Real T(start = 90.0) "Coffee temperature [degC]";
equation
  der(T) = (T_amb - T) / tau;
  annotation(experiment(StopTime = 1800.0));
end Coffee;
```

Press **Simulate** or run `rumoca sim Coffee.mo --dt 300 -o coffee.csv`.
The columns are `time` in seconds and `T` in °C. With this example's initial
temperature the exact solution is `T(t) = 20 + 70 exp(−t/300)`.

| Time | Expected temperature |
|---|---|
| 0 s | 90 °C |
| 300 s | 45.75 °C |
| 1800 s | 20.17 °C |

After one time constant, about 37% of the initial temperature difference
remains. Double `tau` to 600 s and rerun. The drink should reach the same
45.75 °C at 600 s. **Restore `tau = 300.0` before continuing** so the
checks below and in [Solvers and Accuracy](../simulation/solvers.md)
use the original model.

- `model Coffee` names the class. Quoted descriptions explain the quantities.
- A `parameter Real` can change between runs and stays constant during each run.
- `T` is a state in this model. The example uses 90 °C as its starting
  value. For a required initial condition, write `Real T(start=90, fixed=true)`.
  For an ordinary continuous Real, `start` alone gives an initial guess.
- The equation for `der(T)` relates the rate of change to the temperature
  difference. Reversing its two sides expresses the same relation.
- `StopTime` sets the end of this direct run. Try `--t-end 600` to stop
  sooner. A batch scenario sets its own horizon in `[sim]`.

### How much does the prediction change?

If `rumoca sim --help` lists `trajectory-sensitivity`, run
`rumoca sim Coffee.mo --t-end 600 --dt 300 --inspect trajectory-sensitivity --wrt tau -o cooling.csv`.
The column `d(T)/d(tau)` describes how the predicted temperature changes
at a fixed observation time as you vary the cooling time constant.

At the start this derivative is zero because the initial temperature is
independent of `tau`. At 300 s the derivative is about **0.08584 °C/s**.
Increasing `tau` by one second leaves the drink about 0.086 °C warmer
at that same instant.

To check this estimate, repeat the original simulation with `tau = 299`
and `tau = 301`, using a different CSV filename each time. Subtract
the two temperatures at 300 s (larger `tau` minus smaller) and divide
by 2 s. Restore `tau = 300.0` afterwards.

## Adding a Second State

For a hanging mass, take downward as positive. Position `x` measures
extension from the spring's natural length in metres. Its derivative `v`
is velocity in m/s. Gravity accelerates the mass downward at 9.81 m/s²,
while damping opposes motion.

```modelica,interactive
model HangingMass
  parameter Real m = 0.5 "Mass [kg]";
  parameter Real k = 20.0 "Spring constant [N/m]";
  parameter Real c = 0.5 "Damping [N.s/m]";
  parameter Real g = 9.81;
  Real x(start = 0.0) "Displacement below natural length [m]";
  Real v(start = 0.0);
  Real f_spring "Spring force [N]";
equation
  f_spring = -k * x;
  der(x) = v;
  m * der(v) = f_spring - c * v + m * g;
  annotation(experiment(StopTime = 5.0));
end HangingMass;
```

The spring force is algebraic. Once you know the extension, `−k x`
gives the force in newtons. Only the position and velocity need
integration. At rest `v = 0` and `k x = m g`, so the mass oscillates
around 0.24525 m. Damping reduces the amplitude. Five seconds is a
finite observation window, so expect a small residual oscillation.

## Running It Natively

Save the model as `HangingMass.mo` and run:

```bash
rumoca sim HangingMass.mo --t-end 5
```

Open `HangingMass_results.html` and compare the position and force. At
five seconds expect about 0.225 m of extension and −4.50 N of spring force.

## Recording the Run as a Scenario

Once a model has settings worth keeping — solver, plots, output paths —
record them in a `rumoca-scenario.toml` scenario next to the model:

```toml
[rumoca]
version = "1"
task = "simulate"

[model]
file = "HangingMass.mo"
name = "HangingMass"

[sim]
t_end = 5.0
solver = "auto"
output = "hanging_mass.html"
```

```bash
rumoca sim -c rumoca-scenario.toml
```

The scenario writes `hanging_mass.html`. The same model file now drives
both runs. Continue with one of these chapters.

- [Modeling with Equations](../language/overview.md) explains the language
  concepts systematically.
- [Events and Discrete Behavior](../language/events.md) adds switching,
  impacts, and sampled control.
- [Scenario Files](../simulation/scenario-tomls.md) explains how to save
  settings and choose the plots for a run.
