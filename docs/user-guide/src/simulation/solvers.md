# Solvers and Accuracy

Start with the [coffee example](../getting-started/first-model.md).
Run `rumoca sim Coffee.mo --solver auto --t-end 300 --dt 1 -o coffee.csv`.
After one time constant, the temperature should be about 45.75 °C
(`20 + 70/exp(1)`). Repeat with `--solver bdf` and another filename.
Compare temperatures at the same times.

## Choosing a Solver

The native CLI accepts the following names for `--solver`. Check
`rumoca sim --help` on your installation. Available settings can differ
in other tools and some methods require particular model structures.

| Name | When to try it |
|---|---|
| `auto` | Start here when you have no preferred method. |
| `bdf` | Try an implicit method when fast and slow dynamics coexist. |
| `rk-like` | Try an explicit Runge–Kutta-style method for non-stiff systems. |
| `fixed-step` | Compare explicit Runge–Kutta runs with a prescribed step. |
| `velimplicit` | Test the opt-in fixed-step method with implicit velocity treatment. |

## Tolerances and Output Interval

Use `--dt` for output spacing in a direct run. For a fixed-step method
the step size also affects integration accuracy. Halve it and compare
the values at the original sample times.

For adaptive methods, `--atol` sets an absolute tolerance and `--rtol`
a relative one. The absolute term matters near zero. Neither tolerance
bounds the total error over the full run. Try adding
`--atol 1e-7 --rtol 1e-6` and comparing against the cooling law above.
Record both tolerances, solver and output spacing with your results.

## Experiment Annotations

Place this annotation inside a model, before its closing `end`, for example
in the [complete decay example](./running.md):

```modelica,fragment,context-experiment
annotation(experiment(
  StartTime = 0.0,
  StopTime = 30.0,
  Tolerance = 1e-6,
  Interval = 0.01,
  Solver = "rk-like"
));
```

For direct native runs, explicit solver and tolerance flags override
model settings. The [simulation window](./running.md#direct-runs) uses
`StartTime` and `StopTime` unless you override the end. Specify `--dt`
explicitly if the output grid matters. In a direct run, an annotation
with `Interval = 0.25` alone need not produce quarter-second rows.
For a batch scenario, record the horizon and solver settings in
[`[sim]`](./scenario-tomls.md#sim).

## Events and the Solver

Look at the samples on both sides of a jump. For instance, the
[ball](../language/events.md) reverses velocity at impact. A value
interpolated across that jump can be physically meaningless. When
comparing solvers, check event times as well as continuous values
away from each event.

## Try It

The Van der Pol oscillator becomes stiff as `mu` grows. Save this as
`VanDerPolStiff.mo`. Start with a short interval using
`rumoca sim VanDerPolStiff.mo --t-end 2 --dt 0.1 -o stiff.csv`.
Try `mu = 1`, then `1000`. Compare `--solver bdf` and `--solver rk-like`
over the same interval before attempting the full 3,000 s experiment.

```modelica,interactive
model VanDerPolStiff
  parameter Real mu = 1000.0 "Try 1, 5, 1000";
  Real x(start = 2.0);
  Real y(start = 0.0);
equation
  der(x) = y;
  der(y) = mu * (1 - x^2) * y - x;
  annotation(experiment(StopTime = 3000.0, Solver = "bdf"));
end VanDerPolStiff;
```
