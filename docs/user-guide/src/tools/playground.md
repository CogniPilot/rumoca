# Web Playground

The playground runs Rumoca in WebAssembly. Open the project tree, edit
Modelica in Monaco, simulate and plot results, or generate code without
installing a local compiler.

```text
https://cognipilot.github.io/rumoca/
```

For a first experiment, paste the contents of
[SympyDecay.mo](https://github.com/CogniPilot/rumoca/blob/main/examples/models/SympyDecay.mo)
into a model file. Run `SympyDecay` to 1 s and plot `x`. It starts at 1 and
should reach about 0.607. Change `k` from 0.5 to 1 and run again. The
final fraction drops to about 0.368 because `x(t) = exp(-k*t)`.

## Runnable Blocks in This Book

The runnable code blocks throughout this book (look for the **▶ Simulate**
button) use the same WASM package as the playground, embedded as focused
mini editors:

- the compiler and solvers enabled in the web build,
- Monaco-based editing with Rumoca's completion, hover, and error checking,
- inline plots, DAE views, and per-example visualizations.

The first run on a page downloads the WASM compiler; afterwards it is
cached by the browser. Models honor their `experiment` annotation
(`StopTime`, `Interval`, `Tolerance`, `Solver`).

## Choosing Plot Channels

After a simulation completes, the results panel plots the channels selected by
the active view. Open the panel's visualization settings (the gear button) to
edit a `timeseries` view. Each view offers two ways to choose channels, and
they stay in sync:

- A **channel picker**: a scrollable checkbox list of every available channel,
  grouped into **States** and **Outputs** (outputs are the non-state
  algebraic variables). Toggling a checkbox adds or removes that exact channel
  from the plot.
- A free-text **Y** field for advanced entry, including the wildcards
  `*states` (all states), `*outputs` (all outputs), and `*all` (every
  channel). Wildcards can be mixed with explicit channel names.

The picker appears only once a run has produced channels; before then the Y
field still accepts names and wildcards. The same selection is stored per model
in the scenario file under `[[plot.views]]` (see
[Scenario TOMLs](../simulation/scenario-tomls.md)), so a saved view reopens with
the same channels on the next run.

## Rendering from JavaScript

With an initialized `full-web` Wasm module called `w` and the text of
`SympyDecay.mo` in `source`, call
`w.render_target_for_source(source, "SympyDecay", "jax-ode", "", "{}")`.
The empty manifest selects a built-in target. The last argument would
supply a template map encoded as JSON for a custom target. The call
returns a JavaScript object. Handle thrown errors before accessing
`result.files`. For JAX, keep the Python module and its JSON
[calling convention](../codegen/targets.md#differentiate-the-same-equation-in-python)
together. The browser generates these files. Python runs them.

## Limitations

- Large package trees can take longer to compile in the browser.
- Browser storage and worker memory limits matter for full MSL-sized
  projects.
- Native interactive examples may have more solver/backend options than the
  browser build.

For larger models or external package development, prefer the native CLI or
the VS Code extension.
