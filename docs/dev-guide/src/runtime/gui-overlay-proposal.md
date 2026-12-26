# Shared Rumoca GUI proposal

**Status** — Proposed for review.

Use Ocean World’s existing overlay as the first implementation of a shared `rumoca/sim` interface. A world describes its controls and readouts in Modelica. Rumoca checks those declarations and generates bindings and widget declarations with MiniJinja. A GUI backend displays those widgets over the viewport and handles platform interaction. Select the GUI backend, scene renderer, and simulation host independently.

## Ownership

| Layer | Owns | Example |
| --- | --- | --- |
| `Rumoca.GUI` and the scenario | Panel and control roles, stable IDs, labels or localization keys, command and observation bindings, units, limits, and availability | Ocean supplies a crew and trim panel with a rudder command and boat-speed readout |
| Rumoca compiler and export | A checked, versioned interface derived from the instantiated scenario and its public I/O | Reject a slider wired to an output, a readout with incompatible units, or two controls with the same ID |
| MiniJinja targets | Widget declarations and binding code for a particular GUI framework | Emit browser controls or a native widget tree from the same checked view |
| GUI host | Widgets, layout, styling, focus, keyboard and touch routing, localization, and accessibility | Tab reaches the rudder control and a modal dialog captures input |
| Simulation host | Time, authoritative state, command acceptance, and published snapshots | Apply a helm command at a supported step boundary and report the resulting state |
| Scene renderer | Drawing the viewport from the committed scene state | Three.js, Bevy, or Modelica WebGPU draw the world under the overlay |

Three.js can continue to use the browser overlay. Bevy can offer a distinct GUI backend. A Rumoca-native GUI should implement the same contract and can evolve independently. Existing Rumoca input bindings remain reusable. The GUI host translates device events into actions and arbitrates viewport and overlay focus. The same pattern applies to audio if added later. The model can publish events and parameters such as engine speed, while a host handles playback and spatialization.

## What the Modelica package describes

Start with panels, groups, buttons, toggles, choices, numeric controls, and text and numeric readouts. A declaration may include presentation hints such as panel order, grouping, and a preferred region. The same declaration should work on a wide display, a phone, and a native window. Detailed geometry, visual themes, navigation, text editing, and input device behavior belong to the GUI backend.

Bindings come from named public Modelica inputs and outputs or typed ECS interfaces exposed by the scenario. Use stable widget IDs for user state and stable checked binding IDs for model data. Keep display names distinct from both. Define a rudder control’s accepted range and meaning in the scenario. Format its displayed units in the overlay and validate the command again at the simulation boundary. Use a capability or declared observable for visibility or availability when it depends on the scenario.

GUI declarations are compile-time descriptions. They add no equations, event indicators, or solver states to the physics. App preferences such as graphics quality and key mappings stay in the launcher. A specialized widget such as the wind instrument can implement a named capability after the generic controls are working.

## Export and backend contract

1. **Describe and validate.** Extract the declarations, resolve each binding against the instantiated scenario’s checked exports, and validate direction, type, shape, units, bounds, and declared capabilities. Report a source diagnostic for a required binding that is missing or incompatible. For an optional control, use its declared availability behavior.
2. **Render the checked view.** Expose typed, read-only data to MiniJinja. Templates render framework-specific declarations and adapter calls. Keep name resolution, value conversion rules, command validation, and snapshot scheduling in their existing owners. Use the existing typed export boundary and pass the view directly to the template engine.
3. **Connect a host adapter.** A framework integration needs a small runtime adapter to mount and dispose of widgets, apply snapshots, and emit commands. After that adapter exists, ordinary panels and widgets should be generated from declarations and templates. A newly introduced widget behavior may require extending the shared vocabulary or implementing a runtime primitive.
4. **Version compatibility.** Version the contract and declare which control kinds and capabilities each target implements. A target reports an unsupported required widget at build or startup. Optional widgets have an explicit fallback. Keep old artifacts usable with compatible hosts.

The operating interface has two directions. A **snapshot** carries a world session ID, committed simulation time or tick, and typed observable values. A **command** carries the session ID, the binding ID, a typed value, and sequencing information. The UI may show a pending local edit and should reconcile the value with the next committed snapshot. Discrete actions such as “set course” need an acknowledgment or rejection. Continuous controls such as the rudder can coalesce consecutive updates.

The overlay reads the same committed frame as the viewport. Rendering may interpolate presentation values and ignore stale frames. It must preserve authoritative status and command acknowledgments. The same interface works with a browser worker or a remote FMI 3 Co-Simulation host. Layout, draw rate, and GUI backend selection have no effect on the solver’s time or stepping policy.

## Design risks and checks

| Risk | Design response |
| --- | --- |
| The package grows into a second GUI toolkit | Keep the first vocabulary small. Use host widgets for focus, layout, and platform behavior. Require a concrete shared use case before adding a new role. |
| A scenario loads and a control silently targets the wrong signal | Check binding identity, direction, and units at export. Keep a source location on each binding diagnostic. Validate commands at the host boundary. |
| Templates fork behavior across backends | Keep templates declarative and run one behavior fixture against all adapters. Apply command conversion and state reconciliation through the shared contract. |
| Software renders the right scene and gives incorrect input priority | Test keyboard-only operation, touch dragging, modal focus capture, viewport interaction, and returning focus after closing a panel. |
| Dashboard traffic slows physics or sends stale command values | Subscribe to declared observables and coalesce presentation updates. Test a low-frame-rate client and compare the resulting host command trace. |
| Generated code combines trusted widget structure with pack-provided text | Treat labels as data, escape them for the target, and keep arbitrary executable fragments out of the scenario GUI contract. |
| Visual parity blocks adding a framework | Require equivalent values, controls, focus behavior, and command traces. Allow each backend to follow its native layout and styling conventions. |
| A styling change forces model recompilation | Generate stable bindings and widget descriptions. Let the launcher apply layout and themes independently of solver artifacts. |

The existing browser Bevy HUD measures HTML labels and paints their text with Bevy. That provides a reference for visual comparison. For the new contract, both backends should consume the checked bindings and the same snapshots directly. [Current browser Bevy HUD](../../../../packages/sim/viewer/browser-bevy-hud.mjs)

## Migration and acceptance

1. Extract Ocean’s existing overlay shell, including navigation, dialogs, settings, responsive behavior, and input routing. Preserve the existing world entry points and interaction while moving the shell into the shared launcher.
2. Declare one Ocean panel in Modelica with a rudder control and boat-speed readout. Generate the browser bindings against the existing widgets. Use a recorded snapshot and command fixture to compare values, units, accepted ranges, and outgoing commands with the current viewer.
3. Render the same panel with the Rumoca-native backend and Bevy. Exercise one other world with the same shell to catch assumptions about boats, race state, or available actions. Verify unsupported widget diagnostics and that disabling an optional panel leaves navigation usable.
4. Move the remaining Ocean panels after the common path passes. Keep specialized overlays behind declared capabilities and establish parity for keyboard, pointer, and touch. Measure cold load and the CPU cost of GUI updates independently of the simulation and scene renderer.

The first increment succeeds when one Modelica declaration drives the same control and readout in the browser and a second GUI backend, with identical command traces for equivalent actions. It must work with both local stepping and a host-owned session. Keep GUI choice independent of viewport renderer choice throughout.

## Related contracts

- [Simulation System Composition](../../../../spec/SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md)
- [IR pipeline and typed template views](../../../../spec/SPEC_0007_IR_PIPELINE.md)
- [Unified FMI execution](../../../../spec/SPEC_0038_UNIFIED_FMI_EXECUTION.md)
- [Bevy native host](./bevy-native-host.md)
