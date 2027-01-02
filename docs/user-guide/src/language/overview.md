# Modeling with Equations

Start with the [cooling model](../getting-started/first-model.md).
The same equation can describe a measured trajectory or predict a new one.
The [Modelica Language Specification](https://specification.modelica.org/)
defines the language. See [support status](./support-status.md) for current limits.

## Equations, Not Assignments

The equation `m * der(v) = f` relates mass, acceleration and force. A known
force and positive mass determine acceleration. A prescribed acceleration
and known mass determine the required force. The surrounding equations and
known inputs determine which quantity to solve for.

In an `algorithm` section, `:=` assigns a value and statement order matters.
In an `equation` section, `=` states a relation. Count scalar equations and
unknowns after expanding components and connections. Matching counts are
necessary for balance, but two copies of the same equation can still leave
an unknown undetermined.

## Variability

Variability describes when a quantity can change. Input and output prefixes
separately describe the direction of information across an interface.

| Declaration | Meaning |
|---|---|
| `constant Real c = 2.0` | Known during translation. Use an Integer for a numeric array extent |
| `parameter Real k = 1.0` | Fixed during a run. Structural values can require recompilation |
| `discrete Real u` | Changes only at events, holds its value between them |
| `Real x` | Continuous-time variable |
| `input Real f` / `output Real y` | Boundary signals. A host can supply an input and read an output |

## States and Initial Values

In a simple ODE, a variable such as `x` in `der(x) = -x` is a state.
A solver needs a consistent initial state. This declaration supplies a
starting guess for an ordinary continuous Real.

```modelica,fragment,context-state
Real x(start = 1.0);
```

To require `x = 1` at initialization, use `Real x(start=1, fixed=true)`
or supply an equivalent `initial equation`. Avoid specifying the same
condition twice. In a constrained system the compiler may choose other
independent states. A quantity such as the spring force in
[HangingMass](../getting-started/first-model.md#adding-a-second-state)
comes from the algebraic equations.

## A Worked Example

The Van der Pol oscillator shows a nonlinear two-state system. The `mu`
parameter controls how strongly nonlinear (and numerically stiff) it is —
edit it and re-run:

```modelica,interactive
model VanDerPol "Van der Pol oscillator"
  parameter Real mu = 5.0 "Nonlinearity / stiffness";
  Real x(start = 2.0);
  Real y(start = 0.0);
equation
  der(x) = y;
  der(y) = mu * (1 - x^2) * y - x;
  annotation(experiment(StopTime = 30.0));
end VanDerPol;
```

The same equation style handles coupled systems. Here two masses exchange
energy through a weak coupling spring:

```modelica,interactive
model CoupledOscillators
  parameter Real m = 1.0;
  parameter Real k = 10.0 "Outer springs";
  parameter Real kc = 1.0 "Coupling spring";
  Real x1(start = 1.0);
  Real v1(start = 0.0);
  Real x2(start = 0.0);
  Real v2(start = 0.0);
equation
  der(x1) = v1;
  m * der(v1) = -k * x1 - kc * (x1 - x2);
  der(x2) = v2;
  m * der(v2) = -k * x2 - kc * (x2 - x1);
  annotation(experiment(StopTime = 30.0));
end CoupledOscillators;
```

And nonlinear equations do not need to be mechanical. This predator-prey
model has two interacting states and closed orbits:

```modelica,interactive
model LotkaVolterra
  parameter Real alpha = 1.1 "Prey growth";
  parameter Real beta = 0.4 "Predation";
  parameter Real delta = 0.1 "Predator efficiency";
  parameter Real gamma = 0.4 "Predator death";
  Real prey(start = 10.0);
  Real predator(start = 10.0);
equation
  der(prey) = alpha * prey - beta * prey * predator;
  der(predator) = delta * prey * predator - gamma * predator;
  annotation(experiment(StopTime = 50.0));
end LotkaVolterra;
```

## Structure: Models, Packages, Extends

Modelica organizes code in classes:

- `model` / `block` / `class` — components with equations.
- `package` — a namespace holding other classes, usually one per library.
- `record` — pure data structures.
- `function` — algorithmic code callable from equations.
- `connector` — interface definitions used by `connect(...)`.

Classes compose by *instantiation* (declaring a component of another class)
and *inheritance* (`extends`). A modification such as `area = 2.0` customizes one instance.

Here is a minimal ideal tank and its hydraulic connector. Unconnected ports
have zero flow. Connected ports have equal head, and their flows sum to zero:

```modelica
connector TankPort
  Real head "Hydraulic head";
  flow Real q "Volume flow into the component";
end TankPort;

model Tank
  parameter Real area = 1.0;
  Real h(start = 1.0) "Liquid head";
  TankPort inlet;
  TankPort outlet;
equation
  inlet.head = h;
  outlet.head = h;
  area * der(h) = inlet.q + outlet.q;
end Tank;
```

Save both blocks in `TwoTanks.mo` and run
`rumoca sim TwoTanks.mo --model TwoTanks -o tanks.csv`.
The direct connection forces equal heads. Both start at 1 and stay there
with zero flow. To see gradual equalization from unequal heads, you would
need a flow resistance between the tanks.

```modelica,fragment,context-tanks
model TwoTanks
  Tank tank1(area = 2.0);
  Tank tank2(area = 0.5, h(start = 1.0));
equation
  connect(tank1.outlet, tank2.inlet);
end TwoTanks;
```

`connect` generates equality equations for potential variables and sum-to-zero
equations for `flow` variables, which is how component-based physical
modeling works without manually wiring every force and current.

## What the Compiler Does With Your Equations

A simulation involves several compiler stages.

1. Rumoca parses the source and resolves names.
2. It instantiates components with their modifications and checks types.
3. It flattens the class hierarchy and `connect` sets into one equation system.
4. It sorts and analyzes the system structurally (matching equations to
   unknowns, finding simultaneous blocks, tearing algebraic loops).
5. It hands the prepared system to a numerical solver.

Inspect selected stages with `rumoca compile TwoTanks.mo --model TwoTanks --emit flat-mo` or
replace `--emit flat-mo` with `--inspect structure` — see
[Inspecting and Debugging Models](../simulation/inspect.md). The full
pipeline is documented for contributors in the
[Rumoca Dev Guide](https://cognipilot.github.io/rumoca/dev-guide/) book.
