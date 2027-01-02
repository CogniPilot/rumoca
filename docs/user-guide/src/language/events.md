# Events and Discrete Behavior

A falling ball changes velocity at impact. A sampled controller changes
its output at scheduled times. Between those events the continuous
states evolve according to differential equations.

## When Equations and reinit

A `when` equation activates at the instant its condition becomes true. The
classic example is the bouncing ball, which reverses its velocity at impact.
This version of the [quick start](../getting-started/quickstart.md)
gives the restitution coefficient its own parameter `e`. Reducing `e`
lowers the rebound height. For example, with `e = 0.8`, the ball leaves
the ground with 64% of the kinetic energy it had just before impact.

```modelica,interactive
model Ball
  Real x(start = 10) "Height [m]";
  Real v(start = 1) "Velocity [m/s]";
  parameter Real g = 9.81;
  parameter Real e = 0.8 "Coefficient of restitution";
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    reinit(v, -e * pre(v));
  end when;
  annotation(experiment(StopTime = 10.0));
end Ball;
```

- `when x < 0 then ... end when` — fires once at the crossing instant, not
  continuously while the condition holds.
- `pre(v)` — the value of `v` immediately *before* the event.
- `reinit(v, ...)` — restarts the state `v` from a new value.

Upward is positive. Before the first bounce the height in metres is
`10 + t − 4.905 t²`. Its positive root is about 1.5334 s. The incoming
velocity is about −14.04 m/s and the outgoing velocity is about
+11.23 m/s. Multiplying speed by `e = 0.8` leaves `e² = 0.64` of the
kinetic energy. This idealization has no rolling or resting-contact model.

[Sensitivities through a bounce](../simulation/bouncing-ball.md) shows how a
small change in launch velocity shifts the impact time and changes the
velocity measured after impact.

## Sampled (Clocked-Style) Control

`sample(start, period)` fires periodically, which is the standard way to model
a digital controller around a continuous plant:

```modelica,interactive
model SampledControl "Continuous plant with a sampled P controller"
  parameter Real kp = 2.0 "Proportional gain";
  parameter Real Ts = 0.2 "Sample period [s]";
  parameter Real r = 1.0 "Reference";
  Real x(start = 0.0) "Plant state";
  discrete Real u(start = 0.0) "Held control signal";
equation
  der(x) = -x + u;
  when sample(0, Ts) then
    u = kp * (r - pre(x));
  end when;
  annotation(experiment(StopTime = 6.0));
end SampledControl;
```

`u` is `discrete`: it changes only when the `when` fires and is held constant
(zero-order hold) in between. Try shortening `Ts` toward continuous control,
or increasing `kp` and comparing successive samples. At equilibrium
`x = u = 2(1 − x)`, so both signals tend to 2/3 at the default gain.
The remaining tracking error is expected with proportional feedback.

## Hysteresis with elsewhen

`elsewhen` chains mutually exclusive switching conditions. A thermostat with
a hysteresis band:

```modelica,interactive
model Thermostat "Bang-bang temperature control with hysteresis"
  parameter Real T_set = 21.0 "Setpoint [degC]";
  parameter Real band = 1.0 "Hysteresis half-width [degC]";
  parameter Real T_amb = 5.0 "Outside temperature [degC]";
  parameter Real tau = 600.0 "Thermal time constant [s]";
  parameter Real heat = 0.05 "Heater authority [degC/s]";
  Real T(start = 15.0) "Room temperature [degC]";
  Boolean on(start = true) "Heater state";
equation
  der(T) = (T_amb - T) / tau + (if on then heat else 0.0);
  when T > T_set + band then
    on = false;
  elsewhen T < T_set - band then
    on = true;
  end when;
  annotation(experiment(StopTime = 7200.0, Solver = "rk-like"));
end Thermostat;
```

The heater turns off above 22 °C and back on below 20 °C.
Inside the band, its state depends on which threshold it crossed last.
The example requests the explicit `rk-like` solver. Compare the switching
times if you [change methods](../simulation/solvers.md).

## Conditional Expressions vs Events

An `if` expression selects a value. Only the selected arm is evaluated,
and the arms must have compatible types. For example,
`noEvent(if x >= 0 then sqrt(x) else 0.0)` avoids the negative square root.
The guard supplies the domain check. `noEvent` suppresses event generation
for the enclosed relations. Use it only when locating a crossing is
unnecessary. `smooth` declares a degree of differentiability.

## Things to Keep In Mind

- `when` bodies relate *discrete* values; use `reinit` to restart continuous
  states.
- `pre(x)` is only meaningful for discrete-valued variables or at event
  instants.
- Compare event times and values on both sides of a jump. Sampling more
  frequently can help you see a transition without proving its accuracy.
