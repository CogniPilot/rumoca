# Scenario Files (rumoca-scenario.toml)

A scenario records the class, source paths and settings for one simulation
or code generation job. Use `rumoca-scenario.toml` or a named profile such
as `rumoca-scenario.bench.toml` so tools can discover it. The `[rumoca]`
table identifies the task.

## Getting Started

Run the commands below one at a time in a fresh directory. The first
command **overwrites** the named file with a template. Before running the
others, replace its contents with the minimal example below and set the
path to your model. The check validates the configuration. It can pass
even when a referenced model is absent.

```bash
rumoca sim init > rumoca-scenario.toml    # commented starter template
rumoca sim check -c rumoca-scenario.toml  # validate without running
rumoca sim -c rumoca-scenario.toml        # run
```

## A Minimal Batch Scenario

Use the [quick start model](../getting-started/quickstart.md). Save it as
`models/Ball.mo` and this scenario as `runs/rumoca-scenario.toml` under
the same parent directory. Run the last two commands above from `runs/`.
If you keep both files together, change the file entry to `file = "Ball.mo"`.
Look for `Ball_results.html` with height and velocity plotted against time.

```toml
[rumoca]
version = "1"
task = "simulate"

[model]
file = "../models/Ball.mo"
name = "Ball"

[sim]
solver = "rk-like"
t_end = 10.0
atol = 1e-6
rtol = 1e-6

[[plot.views]]
id = "states_time"
title = "States vs Time"
type = "timeseries"
x = "time"
y = ["x", "v"]
```

Paths are resolved relative to the `rumoca-scenario.toml` file.

## Section Reference

### `[rumoca]` (required)

The marker section. `version = "1"` declares the schema version;
`task = "simulate"` runs the model, `task = "codegen"` renders a target into
an output directory.

### `[model]` (required)

```toml
[model]
file = "MyVehicle.mo"   # relative to this scenario
name = "MyVehicle"      # top-level class to compile
```

For libraries, put `source_roots` **before the first table** in the
file. Placing it below `[model]` would make it part of that table.

```toml
source_roots = ["../modelica_libraries"]
```

Check that a colleague can resolve the [library paths](../language/libraries.md)
from the scenario directory without relying on your editor settings.

### `[sim]`

```toml
[sim]
dt = 0.01          # simulation timestep [s]
t_end = 10.0       # batch/results-panel output horizon
atol = 1e-6        # optional absolute solver tolerance
rtol = 1e-6        # optional relative solver tolerance
solver = "auto"    # auto | bdf | rk-like | velimplicit | fixed-step
output = "results.html"
mode = "realtime"  # optional pacing, see below
```

For a batch report, `dt` requests output spacing in seconds. Set tolerances
separately. In a scheduled session, `mode` selects pacing.

| Mode | Behavior |
|---|---|
| `as_fast_as_possible` | Drain available inputs and run without sleeping |
| `realtime` | Zero-order-hold inputs, sleep to wall-clock `dt` |
| `lockstep` | Wait for each external packet before stepping |

The default is `lockstep` when external coupling is configured and
`realtime` standalone.

`t_end` terminates batch/results-panel simulations. Scheduled and browser-live
simulations ignore it as a stop condition and extend the solver horizon while
they run; stop those runs explicitly with their configured quit signal, the
viewer stop control, or an interrupt. Interactive-only scenarios can omit
`t_end`.

### `[[plot.views]]`

Each view adds a plot to the batch report:

```toml
[[plot.views]]
id = "states_time"
title = "States vs Time"
type = "timeseries"
x = "time"
y = ["x", "v"]
```

The `y` list selects which channels a `timeseries` view plots. Entries are
either exact channel names (any state or output/algebraic variable) or one of
the wildcards below, and the two forms can be mixed in a single list:

| Entry | Expands to |
| --- | --- |
| `*states` | Every state variable, in solver order. |
| `*outputs` | Every output/algebraic variable (all non-state channels). |
| `*all` | Every channel (states followed by outputs). |

For example, to plot all states plus one specific output:

```toml
[[plot.views]]
id = "states_and_energy"
title = "States and Energy"
type = "timeseries"
x = "time"
y = ["*states", "*outputs", "energy"]
```

Duplicates are removed and unknown names are ignored when the view is rendered,
so combining a wildcard with an explicit name that the wildcard already covers
is harmless. The same `y` selection can also be built interactively from the
results panel's channel picker (see the playground guide); saving that picker
writes the selection back to this section.

### `[transport.*]` — external viewer and coupling

HTTP and WebSocket transports serve an external browser viewer surface:

```toml
[transport.websocket]
port = 8081

[transport.http]
port  = 8080
scene = "my_scene.js"  # 3D scene, relative to this scenario
```

UDP is only needed when coupling to an external process:

```toml
[transport.udp]
listen = "0.0.0.0:4244"
send   = "127.0.0.1:4242"

[external_interface]
command = "/path/to/external-process"
```

### `[schema]`, `[receive]`, `[send]` — external interface coupling

These three sections are all-or-nothing. Provide them to couple via
FlatBuffers over UDP; omit all three for standalone mode (gamepad/keyboard
drive the model inputs directly).

```toml
[schema]
bfbs = ["/path/to/your_schema.bfbs"]

[receive]
root_type = "your.namespace.MotorOutput"

[receive.route]
"motors.m0" = { to = "model:omega_m1", scale = 1100.0 }
"armed"     = { to = "local:armed" }

[send]
root_type = "your.namespace.SimInput"

[send.route]
"gyro.x" = { key = "gyro_x" }
```

### `[locals]` — named persistent simulation state

```toml
[locals]
throttle = { type = "float", default = 0.0 }
my_flag  = { type = "bool", default = false }
```

Types are `"bool"`, `"float"`, or `"array"` (with `element` and `len`).
`default` is optional.

### `[signals]`, `[input]` — input routing

Map keyboard, gamepad, and browser inputs onto model `input` variables for
input-enabled simulations. Input routing is independent from viewer panels or
external web presentation; `[sim].mode` controls the clock and viewer/transport
sections control where the run is shown. The worked examples are the best
reference:

- `examples/interactive/quadrotor/rumoca-scenario.acro.toml`
- `examples/interactive/rover/rumoca-scenario.toml`

## Validation

Use `rumoca sim check -c rumoca-scenario.toml` after each edit.
Then run the scenario to confirm the model resolves, the configuration
can start and the report contains the requested variables. A successful
configuration check alone cannot establish these results.
