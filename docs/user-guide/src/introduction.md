<p align="center">
  <img
    src="./assets/rumoca-user-guide.png"
    alt="Rumoca User Guide cover"
    style="max-width: min(100%, 300px); height: auto;"
  />
</p>

Rumoca is a Modelica compiler, simulator, and code generation toolkit written
in Rust. It takes equation-based models of physical systems and turns them
into simulations you can run from the command line, VS Code, or a browser —
or into code for other ecosystems such as Python (SymPy, JAX, CasADi), C,
Rust, and FMI.

## What is Modelica?

[Modelica](https://modelica.org) is an open, equation-based language for
modeling physical systems. Instead of writing step-by-step simulation code,
you declare the equations that govern your system and let the compiler decide
how to solve them.

The example below is a small hot-air-balloon model. It is **live**: edit the
code, press **▶ Simulate** to integrate it right here in your browser, or
**Show DAE** to see the equation system the compiler produces. The editor has
the same syntax highlighting, completion, and error checking as the Rumoca
VS Code extension, powered by the same compiler running in WebAssembly.

```modelica,interactive
model HotAirBalloon "Hot-air balloon warmed by a burner"
  parameter Real m = 320.0 "Balloon, basket, and passenger mass [kg]";
  parameter Real g = 9.81 "Gravity [m/s2]";
  parameter Real Tamb = 293.15 "Ambient air temperature [K]";
  parameter Real tau = 35.0 "Envelope cooling time constant [s]";
  parameter Real burnerHeat = 0.8 "Temperature rise from burner [K/s]";
  parameter Real liftPerKelvin = 130.0 "Buoyant lift per kelvin [N/K]";
  parameter Real drag = 240.0 "Vertical drag [N.s/m]";
  parameter Real targetHeight = 30.0 "Altitude where the burner switches off [m]";
  parameter Real fuelBurnTime = 28.0 "Fuel burn time with burner fully on [s]";
  Real h(start = 2.0) "Altitude [m]";
  Real v(start = 0.0) "Vertical speed [m/s]";
  Real T(start = 320.0) "Envelope air temperature [K]";
  Real fuel(start = 1.0) "Fuel fraction";
  Real fuelPercent "Fuel remaining [%]";
  Real burner "Burner command";
equation
  burner = if fuel > 0.0 then if h < targetHeight then 1.0 else 0.0 else 0.0;
  fuelPercent = if fuel > 0.0 then 100.0 * fuel else 0.0;
  der(fuel) = if burner > 0.0 then -1.0 / fuelBurnTime else 0.0;
  der(T) = burnerHeat * burner - (T - Tamb) / tau;
  der(h) = if h > 0.0 then v else if v > 0.0 then v else 0.0;
  m * der(v) = liftPerKelvin * (T - Tamb) - m * g - drag * v;
  annotation(experiment(StopTime = 70.0, Interval = 0.1, Solver = "rk-like"));
end HotAirBalloon;
```

```js,rumoca-viz
api.plotSeries(["h", "fuel"]);
const [{ THREE }, { createBalloonScene }] = await Promise.all([
  api.loadThree(), import(new URL("./assets/balloon/scene.js", document.baseURI)),
]);
container.classList.add("rumoca-live-surface");
const host = document.createElement("div");
host.className = "rumoca-live-surface-host";
container.appendChild(host);
const draw = await createBalloonScene(THREE, host);
const altitude = api.series("h"), fuel = api.series("fuel");
const burner = api.series("burner");
api.addAnimation(times, (i, playing) => {
  const h = Math.max(0, altitude[i]);
  const burning = burner[i] > 0;
  draw(h, burning, playing);
  return `${api.formatTick(times[i])} s · altitude ${h.toFixed(1)} m · fuel ${Math.max(0, 100 * fuel[i]).toFixed(0)}%`;
}, 8000);
```

The burner plays [Fire Loop by qubodup](https://opengameart.org/content/fire-loop) ([CC BY 3.0](https://creativecommons.org/licenses/by/3.0/)). The ambient wind is [Mild Wind Background Noise](https://opengameart.org/content/mild-wind-background-noise) by [Bashar from Skirmish.io](https://skirmish.io/bashar) ([CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/)).

Note what you did *not* have to write: no integration loop, no state vector
bookkeeping, no event logic. `der(h)` means the time derivative of `h`, and
the compiler transforms the equations into a form a numerical solver can
integrate.

## Balloon traffic challenge

Keep the envelope below **82 m** while six aircraft pass. The left camera follows the wind-driven balloon. The basket camera on the right detects orange wing silhouettes in its RGB image. Apparent wingspan estimates distance and image elevation estimates aircraft altitude. These observations drive the avoidance target and a PID commands the burner or vent. This detector is calibrated to the painted, level aircraft in this scene.

Change the requested basket altitude, or turn off automatic avoidance to fly your own altitude profile. An aircraft strike bursts the envelope. Crossing the ceiling ends the flight. **Reset** starts a new run.

```modelica,interactive
// rumoca-live-scenario: ./assets/balloon/rumoca-scenario.toml
```

## What Rumoca Gives You

| Capability | Where to read more |
|---|---|
| Compile and simulate Modelica models | [Quick Start](./getting-started/quickstart.md), [Running Simulations](./simulation/running.md) |
| Repeatable scenario files (`rumoca-scenario.toml`) for simulation and codegen | [Scenario Files](./simulation/scenario-tomls.md) |
| Interactive, human-in-the-loop simulation with browser 3D viewers | [Interactive Simulation](./simulation/interactive.md) |
| Code generation to SymPy, JAX, CasADi, C, Rust, FMI, and more | [Targets and Templates](./codegen/targets.md) |
| IDE support: diagnostics, completion, hover, run buttons | [VS Code Extension](./tools/vscode.md) |
| Formatter and linter for Modelica source | [Formatter and Linter](./tools/fmt-lint.md) |
| Full compiler in WebAssembly | [Web Playground](./tools/playground.md) |
| Structural analysis and debugging of models | [Inspecting and Debugging Models](./simulation/inspect.md) |

## The Normal Workflow

1. Write or open a Modelica model (`.mo` file).
2. Configure any external Modelica package roots, such as the Modelica
   Standard Library (MSL).
3. Run a direct command (`rumoca sim model.mo`) or a colocated `rumoca-scenario.toml`
   scenario (`rumoca sim -c rumoca-scenario.toml`).
4. Inspect results in the CLI, VS Code, the browser viewer, or generated
   target output.

## Project Status

Rumoca is in active development. It compiles and simulates a growing subset
of Modelica, validated continuously against the Modelica Standard Library,
but it is not yet a complete replacement for mature tools such as
OpenModelica or Dymola. See [Language Support
Status](./language/support-status.md) for an honest description of what works
today.

## How This Book Is Organized

- **Getting Started** installs Rumoca and walks you through your first model.
- **The Modelica Language** explains equation-based modeling and what Rumoca
  supports.
- **Tools** covers the CLI, VS Code extension, playground, formatter, and
  linter.
- **Simulation** covers direct runs, scenario files, solvers, interactive
  simulation, and debugging.
- **Code Generation** covers built-in and custom targets.

Developers who want to understand or modify the compiler itself should read
the companion [Rumoca Dev Guide](https://cognipilot.github.io/rumoca/dev-guide/)
book.
