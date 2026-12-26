# Rumoca Sim, Rumoca Lab and the Modelica GUI

**Proposed design for review.** The [current implementation](#where-we-are) is smaller than this design.

Build one interactive simulation viewer. **Rumoca Sim** opens a prepared scenario or attaches to a running session. **Rumoca Lab** embeds that same viewer alongside a Modelica editor, compiler and debugger. A model author describes the human interface once in `Rumoca.GUI`. A shared Rust implementation turns the description and current observations into an interactive overlay on desktop and web.

A contributor should be able to add a vehicle instrument by changing a Modelica pack, run it in Lab, and send someone a simulation they can open without installing Lab. Someone controlling the same model from a notebook should be able to open just the viewport and instrument.

See [Add a vehicle readout](entity-controls.md) for a working example, panel generation and a native versus Wasm check.

## What users open

| Use case | What loads | Who advances simulated time |
| --- | --- | --- |
| Run a prepared world in Rumoca Sim | Launcher, viewer and selected runtime | Local simulation session |
| Edit and run a model in Rumoca Lab | Editor, compiler services and the Sim viewer | Lab's run session |
| Inspect a notebook, JupyterLite or VS Code session | Embedded viewport and selected panels | Calling process or worker, unless it explicitly delegates |
| Inspect a recording | Viewer and recorded snapshots | Replay cursor |
| Join a running world | Viewer, asset references and transport | Authority specified by the session |

The default Sim launcher offers a world, entity, spawn point, training and advanced settings. Suggestions rank entities by spawn tags. A missing capability explains which systems will be disconnected. A user may still inspect the placement. Sim should tell the difference between viewing a mesh and running a working system.

Lab adds project navigation, source editing, diagnostics with source locations, model inspection, run configuration and comparison of runs. Build the next session in the background. Keep the last good run available if a build fails. On a successful rebuild, make replacement explicit, invalidate old bindings and release held controls. Reuse existing compiler, language server and editor services. A text editor with completion, undo and IME support is its own application surface. It need not be expressed as hundreds of simulation widgets.

## Ownership and dependency direction

```text
Modelica packs    Rumoca.GUI    component and system declarations
       \              |                  /
           checked scenario and interface
                |                  |
      execution artifact      presentation description + assets
                |                  |
          session owner <----> rumoca-view <---- native window / web canvas
                |                  |
           rumoca-sim         Rumoca Sim or a Lab, notebook or editor pane
```

| Package | Responsibility | Excluded from the lightweight path |
| --- | --- | --- |
| `Rumoca.GUI` in Modelica | Describe controls, layout intent, themes, actions and observation bindings | Platform APIs and numerical state for layout |
| `rumoca-sim` | Keep the existing Rust simulation facade, prepared models, solver and scheduled execution APIs | No GUI dependency required for headless runs |
| `rumoca-view` | Host-independent session client, common layout, interaction and painting. Optional desktop, browser and local-runner features | An attached viewer needs no compiler, local solver, editor or game engine |
| `rumoca-lab` | Editor, compiler integration, projects, debugging and the embedded viewer | Lab depends on the viewer in one direction |
| `rumoca-bevy` | Optional engine integrations | No application dependency on this plugin |

Use **Rumoca Sim** as the product name and keep `/sim/` as the browser entry. Retain `rumoca-sim` as the existing library. Put the small standalone executable in the viewer package. Keep the generic session interfaces usable with desktop, browser and graphics features disabled. Start with modules and feature gates. A further crate boundary needs a concrete consumer and a measurable dependency benefit. Run `cargo sim` for the player, `cargo lab` for the workbench and `cargo sim-bevy` for the engine example. The host packages have independent manifests so the compiler workspace stays free of window and engine dependencies.

## Human control is part of the simulation contract

A person closes the loop by observing state and issuing commands. A saved command trace, a controller and a GUI can drive the same declared inputs. The model defines the physics, allowable actions and arbitration. The session decides who controls each input and when a command takes effect. The viewer owns pointer capture, focus, animation, local preferences and uncommitted edits.

Consider the Ocean drone. Its **Arm** action requests a state change. Until the next accepted observation confirms arming, the interface shows the request as pending. If another pilot has authority, the pilot sees the reason for rejection. Closing a settings dialog restores focus. It cannot arm the aircraft or replay an old throttle sample. Changing the theme while the simulation is paused still works.

| Direction | Data | Lifetime |
| --- | --- | --- |
| Session to viewer at open | Contract version, session generation, stable entity and binding IDs, units, frames, supported actions, assets and capabilities | Until rebuild, reset to a new generation or detach |
| Session to viewer during a run | Committed tick and simulation time, entity and link poses, observations and event acknowledgments | Immutable snapshot. Rendering can skip superseded visual samples |
| Viewer to session | Session generation, action or binding ID, typed value, sequence and requested application time when supported | One decision per discrete action. Continuous samples can coalesce between ticks |
| Viewer local | Theme, panel positions, selected camera, keyboard focus and preview edits | Per user and view. No solver work |

Use a bounded channel or shared buffers for high-rate state. An attachment receives an initial complete snapshot and the contract. Reject old generations and duplicate or out-of-order ticks. Deliver command outcomes and discrete events independently of droppable visual frames. On disconnect, release control according to the session's policy. Detaching a notebook view leaves the notebook's simulation running. Record accepted commands at their actual application ticks for replay.

## What belongs in Modelica

Keep the public vocabulary small and composable. The defaults work for a new world. A vehicle contributes content by stable ID to named places, such as the Instruments section. A mounted sensor contributes a readout if its binding is available. A layout change cannot change a connector's direction, units or physical meaning.

| Declaration | Author specifies | Shared viewer resolves |
| --- | --- | --- |
| Surface and layout | Page, dialog, group, stack, grid, anchored overlay, order, spacing, min/preferred size, wrapping, overflow and compact alternatives | Measured rectangles, clipping, scrolling, safe areas and focus order |
| Control | Button, toggle, choice, scalar control, text input or readout, label, description, valid range, default and availability | Localized text, keyboard, pointer and assistive behavior |
| Binding | Target, direction, type, shape, units, frame, command semantics and required capability | Checked lookup, conversion and permission state |
| Theme and typography | Semantic colors, text roles, font asset and fallback family, weight, size, line height, numeric alignment and focus treatment | Glyph shaping, font fallback, atlas caching and physical pixel scale |
| Instrument | Reusable map, time series, timing bars, camera feed, compass or gauge with named inputs and relevant interaction | A shared drawing primitive and an accessible text equivalent |

The existing display dialog illustrates the declaration style. This excerpt is from [GUI.mo](../../../../modelica/Rumoca/GUI.mo).

```modelica
parameter Dialog display(id="display", label="Display options", row=1);
parameter Widget scale(id="scale", label="Text size", role="selector",
  section="display", row=2, initialValue="100");
parameter Choice regular(owner="scale", value="100", label="100%");
parameter Choice large(owner="scale", value="125", label="125%");
```

The current record uses strings for roles and references. Evolve closed vocabularies to typed choices and resolve references against the instantiated model. Keep stable IDs for persistence, localization and cross-process exchange. Keep dynamic imported asset names and device choices extensible. Ordinary panels should never require adding another Rust field, HTML ID or per-backend handler.

### Build once, display many times

1. Instantiate the scenario and its declared interface. Check duplicate IDs, layout cycles, conflicting action sources, initial values, ranges, direction, shape, units, frame and required services. Report errors at the declaration and target.
2. Derive one versioned read-only description from checked Modelica metadata and the actual exported ports. Keep source identity available for Lab diagnostics. Description-only declarations add no state variables or event indicators to physics.
3. Use MiniJinja to serialize that view or generate thin bindings. Templates have no responsibility for layout decisions, policies, expression evaluation or physics. Share one serialized description across native and Wasm.
4. At attachment, check schema and capability compatibility. Refuse a missing required action with a useful diagnostic. Give optional actions an explicit fallback or disabled reason. Untrusted pack text remains data.
5. Rebuild a description and reload the viewer for a styling edit. Recompile the physical model only when executable semantics or its interface change.

See [the composition proposal](../../../../spec/SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md), [IR and checked views](../../../../spec/SPEC_0007_IR_PIPELINE.md) and [FMI execution](../../../../spec/SPEC_0038_UNIFIED_FMI_EXECUTION.md).

## How the viewer draws and interacts

Use one layout and interaction implementation in Rust, compiled natively and to Wasm. Keep the Modelica description as the authoring API. A browser canvas or native surface displays the pixels. The interface and scene have independent rendering choices. A CPU overlay can sit above a GPU scene. A headless run needs neither.

The viewer measures text, resolves the layout, routes events and constructs paint commands with clips, texture references and glyph runs. A CPU rasterizer and a GPU renderer consume the same geometry. Reuse platform and text libraries to handle devices, shaping, glyph caches and surface presentation. Keep a single coordinate and clipping convention. A device change preserves drafts, scroll position and focus. Report the active device and any fallback. On GPU loss, reacquire the surface or fall back to CPU without restarting physics.

The current experiment uses `winit` and `egui-winit` for events, `egui` for interaction and drawing primitives, `egui-wgpu` for GPU submission and a software painter with `softbuffer` for CPU presentation. This makes the prototype practical. The public package should remain usable if these dependencies change. Modelica authors never deal with a toolkit object, DOM node or shader buffer.

### Resize, fonts and accessibility

- Measure in logical pixels. Apply display density once at rasterization. Respect window insets, browser zoom, touch targets, large text and software keyboards. Reflow at content-dependent breakpoints.
- Use columns on a wide display and a single scrolling column on a phone. Keep dialog actions reachable in a short landscape window. Store panel anchors and relative positions. Clamp floating panels to the new usable region.
- Bundle a licensed primary font. Resolve fallbacks and complex text through a shaping library. Test missing glyphs, localized labels, right-to-left text and stable-width telemetry digits. Never rely on a decorative glyph alone for an action.
- Generate accessible names, roles, values, bounds and actions from the same tree used for hit testing. Use native accessibility APIs and web semantics. Painting a button onto a canvas alone gives a screen reader no button.
- Hit test the active modal, overlay and viewport in order. Track capture per pointer. Forward unconsumed events to the input layer. Release held actions on focus loss, device disconnect or cancellation. Escape closes the top modal first and returns focus to its opener.

### Frame pacing and audio

Keep the viewer responsive while a simulation is paused or working through a slow step. Redraw on interaction, changed data or animation. Cache text, layout and flat layers. Reuse image buffers, clip invisible instruments and upload dirty ranges. Submit GPU draws without a synchronous readback. Where browser policy permits, keep long solver work off the UI thread. Measure simulation advance, wall time between presentations, input latency, CPU paint time and GPU work separately.

Audio is a sibling service. A proposed `Rumoca.Audio` vocabulary describes a source, spatial anchor, clip or synthesis parameters, gain, pitch and event identity. A host mixer owns the device, permissions, decoding, spatialization and buffering. A loop follows its source's lifetime. A discrete sound plays once per session event. Suspend or dispose resources on pause, detach, unload and failed startup according to policy. Silent replay and headless runs need no device. Keep playback separate from any physical acoustic model used by a sensor.

## Execution choices

A scenario can compile as one model, use several co-simulated components or attach to a remote session. Keep acausal connections within a composed solve wherever the physical law needs it. At an FMI boundary publish explicit causal signals, document ownership, step constraints and feedthrough, and negotiate capabilities. A coordinator owns exchanges and publishes a new snapshot only after the participating steps have committed. Use ordinary FMI variables for sampled state. A simulated communications bus is a separate use case.

In a single Ocean composition, the drone's contact calculation can return the corresponding deck reaction directly. In a split run the receiving body may see that load a step later. Ocean peers can keep evaluating their own side against sampled remote poses. Do not also apply a second reaction to the same local body. Test drift under delay and packet loss separately from duplicate loads. This policy does not guarantee exact global conservation.

For multiplayer, attach to a room through the same interface as a local session. Explicitly identify the owner of each command and state. Carry the originating tick and generation. Support a central authority without assuming today's peer traffic already has one. The interface can present predicted motion while keeping actual acknowledgments distinct.

## Restoring the Ocean interface

Measure migration by user tasks. A tab with the right label proves navigation only. The legacy [Ocean page](../../../../packages/sim/viewer/index.html) contains dynamic content, hidden controls and custom canvases. Counting IDs gives a useful inventory, but no reliable completion percentage.

| Task | Required behavior and evidence |
| --- | --- |
| Start and recover | Select world, entity and a real spawn. Inspect disconnected systems, load progress, retry a failure, start training and return to the menu. |
| Operate a vehicle | Arm RDD2, release a held input while opening a modal, change camera, pause, resume and respawn. Compare commands and resulting observations. |
| Navigate | Display the correct chart image or geographic background, the current vessel, spawn markers, waypoints and route. Compare map clicks with world positions. Check pan and zoom on touch. |
| Diagnose timing | Show frame work and frame interval separately, worker lanes, phase legend, budgets and overruns. Preserve live, worst 2 s and worst 10 s, drag, freeze, resume and clear. A frozen timeline leaves the simulation running. |
| Tune the world | Check time, weather, water, camera, audio, graphics, quality, shortcuts and reset. Mark missing capabilities visibly. |
| Use special equipment | Verify instrument feeds, racing, helm, sensor and mission controls on scenarios that provide them. Capture keyboard and touch traces, screenshots and failure cases. |

Keep the current web panels available until their replacements pass. Use the same recorded run and actions against desktop and browser. Compare values, command traces, interaction state and screenshots at agreed sizes. Check that a map contains imagery and that a motor actually moves across frames. A successful launch alone cannot establish either.

## Evidence and trade-offs

This is a design review of relevant research, standards and working toolkits. It provides precedents for individual choices. Performance and usability still require measurements on Rumoca's workloads.

- **Portable intent.** Paternò, Santoro and Spano's [MARIA](https://www.w3.org/2010/02/mbui/soi/paterno-1.pdf) and the W3C [Abstract UI working group note](https://www.w3.org/TR/abstract-ui/) distinguish an interaction's purpose from its realization on a device. Keep a control's semantic role stable across a touch sheet and desktop panel. The latter document is a design precedent with no normative force for Rumoca.
- **Model binding.** [XForms](https://www.w3.org/TR/xforms11/) shows how relevance, validation and constraints can depend on model data. [Modelica graphical annotations](https://specification.modelica.org/maint/3.6/annotations.html) already describe dynamic graphics, interaction and parameter dialogs. Reuse familiar Modelica records and expressions, with a separate runtime contract for authority, session identity and acknowledgment.
- **Causality.** Czaplicki and Chong's [asynchronous functional reactive programming](https://people.seas.harvard.edu/~chong/abstracts/CzaplickiC13.html) addresses responsiveness during expensive updates. Pesin, Picard and Allignol's [Smalite semantics](https://arxiv.org/html/2508.13610v1) explores determinism for a small declarative language. Give user actions explicit ordering and capture their effect at committed ticks. Avoid introducing a second general-purpose reactive interpreter.
- **State and authority.** [Compose state ownership](https://developer.android.com/develop/ui/compose/state-hoisting), [Slint bindings](https://docs.slint.dev/latest/docs/slint/reference/language/bindings/) and [callbacks](https://docs.slint.dev/latest/docs/slint/reference/language/callbacks/) give practical ways to distinguish observed values from requests. [FMI 3.0.2](https://fmi-standard.org/docs/3.0.2/) defines when an importer may interact with an FMU. A GUI event queues a command for the owner. [NASA's crew interface guidance](https://www.nasa.gov/reference/10-0-crew-interfaces-vol-2/) motivates showing acknowledged state and feedback. This design makes no safety certification claim.
- **Visual consistency.** The [Design Tokens Community Group report](https://www.designtokens.org/TR/2025.10/format/) motivates naming appearance by use. [Vega-Lite](https://vega.github.io/vega-lite/) shows how a small visual grammar can express charts. Start with the actual chart and timeline needs. Avoid importing an entire chart language.
- **Platform behavior.** Check [reflow at 320 CSS pixels](https://www.w3.org/WAI/WCAG22/Understanding/reflow.html), [keyboard navigation](https://www.w3.org/WAI/ARIA/apg/practices/keyboard-interface/), [modal focus](https://www.w3.org/WAI/ARIA/apg/patterns/dialog-modal/) and [pointer cancellation](https://www.w3.org/TR/pointerevents3/). Evaluate [AccessKit](https://accesskit.dev/) for native accessibility. Keep web controls semantically discoverable even when drawing into a canvas.

### Alternatives and adversarial review

| Earlier idea | Counterexample | Revision and test |
| --- | --- | --- |
| Generate a GUI for each host from IDs and labels | Both hosts can say “Map” while only one provides a chart. A renderer choice can reference a missing DOM node. | Share the behavior, layout and bindings. Compare user journeys and instrument contents. |
| Put every pixel and coordinate in Modelica | A translated label, scale change or phone rotation invalidates fixed coordinates. | Describe constraints and typography. Test compact layouts, long text and 200% zoom with real font measurement. |
| Make HTML the universal description | A local webview such as [Wry](https://docs.rs/wry/latest/wry/) provides mature text and accessibility but imposes a browser integration on a native viewer and complicates in-scene surfaces. | Keep HTML available for the shell, accessibility and editor integrations. Use one portable viewer for the simulation. Reconsider embedded web controls if the accessibility path falls short. |
| Put the whole interface in a shader | [WGSL](https://www.w3.org/TR/WGSL/) specifies shader execution. A menu also needs focus, input methods, hit testing, localization and accessible state. | Generate shared geometry, drive a GPU when available and retain CPU drawing. Compare input traces and screenshots. |
| Let the last click define model state | A command can be rejected, delayed or superseded by a remote owner. | Keep preview, pending and accepted state separate. Test pause, rollback, disconnection and out-of-order messages. |
| Bundle the editor and runtime into every viewer | A notebook already owns a running model. A second solver can advance the simulation twice. | Exercise an attachment with no compiler or local stepping. Verify that repeated redraws leave the source clock unchanged. |
| Route everything through the CPU for portability | The early full-frame browser prototype was visibly slow. Instrumentation can itself force continuous redraws. | Measure idle, interactive and continuously updating cases independently. Compare CPU and GPU paths on the same device. |

## Where we are

The [Modelica library](../../../../modelica/Rumoca/GUI.mo) declares the default controls, launcher and display options. The [action template](../../../../packages/sim/gui-actions.rs.jinja) generates Rust widgets for View and Bevy. A [second template](../../../../packages/sim/gui-actions.mjs.jinja) serves the existing browser controls. The [display template](../../../../packages/sim/gui-dialog.rs.jinja) generates typed fields, themes, labels, rows, shortcuts and defaults. Native and Wasm share the Rust layout and input handlers. The display dialog supports three palettes, text size, a frame counter and CPU or GPU choice. The editor, more general typed bindings, Ocean parity, accessibility and performance each need their own verification.

### Checking the display layout

Run `cargo xtask verify gui` on Linux, Windows or macOS. The underlying command works without a window server.

```sh
cargo test --locked --manifest-path crates/rumoca-view/Cargo.toml --no-default-features --features window --lib
```

The tests render the actual form with the bundled fonts, resize a live context through eight viewport sizes at five densities and check that action hit areas remain visible at every declared text size. The CPU renderer writes four previews to `target/gui-layout/`. The operating system test matrix publishes those previews for visual review. These checks cover layout and rasterization. Window events, WebGPU, mobile browser chrome and touch input still need live browser or device checks.

## Delivery order and exit tests

1. **Prove the viewer boundary.** Move the dialog into the lightweight viewer. Feed it a second declaration with changed order, choices and text. Test Apply, Cancel, Escape, invalid settings, resizing and recovery on both devices. Inspect the dependency tree for compiler, solver and engine dependencies in attached mode.
2. **Prove a human control loop.** Connect a command and a readout to a prepared scenario. Run locally and under notebook control. Compare accepted command traces, including reset during a pending action. Test repeated attach and detach.
3. **Recover Ocean functionality.** Port chart and detailed timing first. Check the task matrix before retiring an existing panel. Reuse it on a second world and entity with different capabilities.
4. **Embed in Lab.** Edit, compile and run a model. Introduce a compile error, navigate to it, fix it and replace the session. Verify unaffected runs and correct source diagnostics.
5. **Measure release readiness.** Test Linux, macOS, Windows and browser builds, including a phone, keyboard-only and screen-reader use. Record cold start, bundle size, memory, dropped frames, idle work and p50/p95/p99 frame times. Target 60 presented frames per second on declared hardware. Measure 10× simulation throughput separately and together with rendering. Report missed targets.

### Optional engine integration

Keep Bevy compatibility as a check on clean boundaries. A host can consume the description and submit its own committed samples. For example, [LunCoSim's existing FMI importer](https://github.com/LunCoSim/lunco-sim/blob/8cbe939df45cf7c81cd98c1aacd47025bf70dfb2/crates/lunco-fmi/src/session.rs#L181-L199) would benefit from an optional unclocked scalar Float64 export of the same typed interface. Keep its worker and clock. Offer rendering and collision queries independently so a host can retain its UI and integrator. A contact provider may supply geometry to the host solver or return forces in a separately declared coupling. Never apply both responses to one body for the same contact. See the [Bevy host example](./bevy-native-host.md).
