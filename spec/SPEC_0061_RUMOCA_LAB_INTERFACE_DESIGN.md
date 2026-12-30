# SPEC_0061: Rumoca Lab Interface Design and Playback

## Status

PROPOSED

## Summary

Rumoca Lab shares one Modelica interface for browsing, launching, operating and pacing simulations while onboard instruments follow their reference designs.

## Motivation

Users switching vehicles need familiar controls and an unobstructed view.

[Ownership](#1-decide-who-owns-the-surface) · [Principles](#2-guiding-principles) · [Navigation](#3-navigation-and-information-hierarchy) · [Presentation](#4-visual-and-interaction-conventions) · [Review](#5-review-evidence) · [Evidence](#6-evidence-and-limitations) · [Playback](#7-simulation-fidelity-and-rendered-speed)

## Specification

### 1. Decide who owns the surface

Classify by **whose interface the user is operating**. Drawing a panel in 3D or in a separate window does not change its owner.

| Surface | Owner and required behavior | Review example |
|---|---|---|
| Simulator interface | `Rumoca.GUI` defines the shared navigation, visual roles and interaction conventions. Hosts implement layout, rendering, device input and accessibility. | Library, setup, pause, toolbar, physics debug settings, audio mixer, radio pane, chat and multiplayer roster. |
| Model-specific simulator panel | The entity, world or system supplies typed controls, units, observations and availability through the common GUI. Apply the same design rules here. | Sail trim, winch, vehicle lights, race setup, robot joints and a radio tuning shortcut. |
| Reproduction of onboard equipment | The model owns geometry, labels, arrangement, colors, symbology, sounds, modes and control behavior. Review against photographs, documentation and the simulated modes. Preserve these in a detached instrument view. | F-16 cockpit, HUD glass, MFD pages, caution lights, side consoles and physical radio controls. |
| Optional viewer aid | The host draws an individually selectable, clearly distinguishable aid. Place it outside the instrument artwork. | Controller hints, magnification, captions, player nameplates and force vectors. |

A simulator pane and a physical tuning knob address the same receiver and show its committed frequency. Local volume affects only the mixer. Themes and detached views preserve equipment behavior and appearance.

### 2. Guiding principles

These are Rumoca design decisions informed by §6.

| Principle | Required behavior | Acceptance check |
|---|---|---|
| 1. Keep the world visible | Reserve the center for the vehicle and sight line. Put the toolbar at an edge. Start with a compact status display and reveal detail on request. | Inspect day, night and bright sky views with the toolbar expanded and collapsed. Normal operation leaves the subject and onboard sight unobstructed. |
| 2. Organize by intent | Give each task one named home. Use a short list of groups with meaningful labels. Expand one detail group at a time. Allow shortcuts to the same action. | Locate the primary control, roster and physics tools from the expanded toolbar in at most two activations each, excluding adjustment. |
| 3. Show what matters here | Derive available actions from model and session capabilities. Explain temporary unavailability and the way to resolve it. | An empty world offers observation and eligible spawning. A manual adjustment under automation identifies its owner and provides a way to take control when allowed. |
| 4. Make state legible | Separate commands from measurements. Show units and direction, use steady numeric columns, and identify pending, stale and failed commands. | Change a setpoint while paused. Inspect target and measured response after resuming. A missing observation never reads as zero. |
| 5. Keep a predictable way back | Keep location, navigation order and Back consistent. Restore focus, scroll and filter state. Close the smallest open layer first. | Return from detail, cancel a launch and exit a submenu. Focus returns to the opener in each case. |
| 6. Support the device in hand | Provide pointer, touch, keyboard and controller operation with visible focus and current binding hints. Never require hover, dragging or a timed chord to navigate. | Complete setup, adjust a control and return to the scene without changing input devices. Disconnect the active pad during a held action. |
| 7. Separate operation from inspection | Distinguish following a player, taking control, issuing a command and changing local presentation. Confirm destructive actions with the affected subject named. | Follow a second player, inspect forces and close the pane. No actuator, authority, clock or network membership changes. |
| 8. Adapt without surprise | Preserve the same hierarchy on narrow displays, at larger text scales and in different themes. Keep important cues available without sound, motion or color. | Rescale and switch theme during an edit. Retain the edit and keep the focused target visible. |
| 9. Prove parity by task | Exercise equivalent actions on both hosts against the same session. Record the resulting state and visible feedback. | Include a failing or unavailable case. Document every gap and distinguish working behavior from a visible button. |

### 3. Navigation and information hierarchy

| Home | Contents | Behavior |
|---|---|---|
| Model browser | Entities, Worlds, Systems, Modelica reference and Shared audio | Keep the same collapsible sidebar and theme control across destinations. Preserve search, type, tags and sorting on return. |
| Discovery | List entities explicitly tagged `Controllable` in pack metadata. Exclude the `Game` tag and its items from public browsing and placement. Keep internal assets available to their owning simulation. | Apply the same selection to search, bookmarks and both host pickers without a reveal option. |
| Setup | Selected model, compatible world, spawn point, renderer and session | Show the selected vehicle or map with its configuration. Identify spawn, role and scenario before launch. Keep one primary action visible. Include attribution, Advanced and supported empty launches. |
| Controls | Primary vehicle actions, automation, model-specific groups and input bindings | Lead with the action being performed. Put fine tuning beside the corresponding live reading. |
| Players | People, autonomous participants, follow, add and permitted management actions | Show the followed subject and control owner independently. Provide a collapsible roster and a nameplate toggle where applicable. |
| Instruments | Measurements, maps, radio, physics visualization and performance | Keep selected views running after closing the drawer. Group overlays by what they explain. Offer a clear way to hide them again. |
| Settings | Camera, graphics, environment, audio, accessibility and bindings | Distinguish local preferences from shared environment commands. Preview reversible changes and provide scoped resets. |
| Menu | Session, multiplayer access, restart, leave and return to browser | Display running, paused, loading or disconnected state. Opening a pane must not silently change the simulation speed. |

Use an edge drawer with a fixed heading, one scrolling list and contextual device hints at the edge. On narrow screens use a sheet. Reserve dialogs for blocking decisions. Shortcuts retain action IDs and state.

### 4. Visual and interaction conventions

| Element | Shared design | Verification |
|---|---|---|
| Hierarchy | Use a strong page title, quiet section labels, readable sentence case and tabular figures. Use icons alongside unfamiliar actions. | Distinguish headings, readings, actions and selections in grayscale. |
| Surfaces | Use the Modelica theme roles for canvas, panel, field, line, text, muted text, accent, text on accent and highlight. Give text a stable backing over moving scenery. | Check the final composite over light and dark scenes. Maintain at least 4.5 to 1 for normal text and 3 to 1 for large text, essential graphics and focus boundaries. |
| Spacing | Use four-unit spacing. Align labels left and values right. Group quiet rows with spacing and dividers. Highlight the active row across its width. | Verify the same layout roles across themes. Readouts cannot be mistaken for buttons. |
| Touch and focus | Target at least 44 by 44 logical pixels for primary interactive regions. Supply an equivalent sized alternative for dense tools. Keep focus distinct from selection. | Measure hit regions, including the edges of the screen. Focus stays onscreen and within the active modal. |
| Input | Use arrows or D-pad to move, Enter or A to activate, Escape or B to go back. Respect remaps and platform conventions. Cancel held actions on focus loss, device removal and dialog capture. | A single input cannot both navigate and actuate the model. A slider has fine steps and named endpoints. |
| Feedback | Pair color with words, shape or position. Use brief transitions that respect reduced motion. Redraw a changing value in place. | Updating a number leaves adjacent controls, focus and scroll position stable. Repeated frames do not repeat a one-shot cue. |

### 5. Review evidence

| Check | Minimum evidence for a shared change |
|---|---|
| Breadth | A vehicle with onboard equipment, a sailing or ground vehicle, an autonomous or sensor model, and an empty world. Include multiple participants for roster changes. |
| Presentation | Compare native and browser captures at desktop and compact sizes, with large text and bright and dark scenery. Check clipping, contrast, obstruction and hit targets. |
| Interaction | Replay the same action IDs, command values and committed observations through each host. Check navigation depth, cancellation, focus restoration and input release. |
| Regression | Link each migrated task to a repeatable test or a dated capture and steps. Record unsupported combinations and missing evidence explicitly. |
| Equipment | Compare reference and rendered equipment in matching modes and views. Vary the viewer theme independently and check that instrument artwork remains unchanged. |

### 6. Evidence and limitations

| Study or guidance | Application and limits |
|---|---|
| [Ververs and Wickens, flight display experiments](https://pubmed.ncbi.nlm.nih.gov/11542276/) | Additional clutter reduced detection of changes and traffic. Protect the view and test detection as well as readability. |
| [Peacocke et al., game information displays](https://www.cas.mcmaster.ca/~carette/publications/HUDs.pdf) and [Caroux and Isbister, HUD characteristics](https://www.sciencedirect.com/science/article/pii/S1071581915001779) | Placement benefits depend on information, game and experience. Keep equipment in context and make supplemental aids optional. These studies do not establish a universal HUD layout. |
| [Miller and Remington, information navigation](https://facweb.cdm.depaul.edu/cmiller/hci2004.pdf) | Clear labels influence the usefulness of a hierarchy. Test finding a task before adding levels or imposing a fixed item count. |
| [Xbox navigation](https://docs.xbox.com/build/game-principles/accessibility/xag-deep-dives/xag-112-ui-navigation), [focus](https://learn.microsoft.com/en-us/xbox/accessibility/xbox-accessibility-guidelines/113), [contrast](https://docs.xbox.com/build/game-principles/accessibility/xag-deep-dives/xag-102-contrast) and [W3C target size](https://www.w3.org/WAI/WCAG22/Understanding/target-size-enhanced.html) | These are design and accessibility guidelines. Use them to test specific interactions. Passing these checks alone does not establish accessibility conformance. |
| [GTA VI menu captures](https://ux-news.com/gta-vi-ui-screenshots-navigation-feedback/) and [Flight Simulator 2024 interface tour](https://fselite.net/content/microsoft-flight-simulator-2024-ui-overview/) | Visual precedents for selection, contextual prompts and map-led setup. Screenshots establish appearance only. |
| [Flight Simulator 2024](https://www.flightsimulator.com/accessibility-msfs-2024/) and [Forza Motorsport](https://support.forza.net/hc/en-us/articles/46524064744851-Forza-Motorsport-Accessibility-Support) | Examples of device setup, menu and HUD text controls and contrast preferences in shipping simulators. |

### 7. Simulation fidelity and rendered speed

These draft acceptance criteria cover every supported placement and renderer
in native Bevy and the browser. Physics fidelity is a per-vehicle choice.
Playback speed applies to the whole session.

#### Controls and models

| Rule | Owner | Why |
|---|---|---|
| Offer Surrogate, Low, Medium and High independently for the player and each spawned NPC. Show the active tier, persist choices and explain required restarts before switching. | GUI | Mixed traffic needs independent settings. |
| Default to High with the reference plant and its validated solver policy. Progressively reduce physical detail or use validated numerical approximations for Medium and Low. Validate the reduced Surrogate input-to-state and output approximation against High. | Modelica vehicle | Every tier changes computation. |
| Preserve control meanings, units, clocks, visible outputs, contacts and interaction interfaces. Ship Modelica behavior, data and assets together. | Pack | The vehicle remains operable. |
| Preserve unsuffixed reference placements and saved IDs including `full`, `neural` and `surrogate`. Report unavailable products without silent substitution. | Session loader | Saved sessions stay reproducible. |
| Offer 1×, 2×, 4×, 8×, 16×, 20× and 32× plus higher rates where available. Select speed, fidelity, renderer and graphics quality independently. | GUI | Speed changes preserve physics and visuals. |
| Advance time only for completed solver work including events and contacts. Clear accumulated time on pause, restart or speed change. | `StepPacer` and solver | Prevent catch-up jumps. |
| Keep rendering, input, world updates, instruments, camera and audio active. Display requested speed, achieved rate and FPS separately. | Hosts | Show overload during acceleration. |

Placement identity in [session-pack.mjs](../packages/lab/session-pack.mjs)

```js
export function sessionKey(entry) {
  const base = placementKey(entry);
  return entry.fidelity ? base + '/' + entry.fidelity.id : base;
}
```

Completed work and wall time in [pacing.rs](../crates/rumoca-lab/src/pacing.rs)

```rust
// StepPacer
pub fn tick(&mut self, now: Duration, speed: f64) -> f64
pub fn observe(&mut self, advanced: f64, wall: f64)
```

#### Verification

| Rule | Owner | Why |
|---|---|---|
| Enumerate supported models, worlds and spawns from source packs before filtering or building. Cover every controllable vehicle and spawnable NPC in every compatible world. | Pack builder and catalog | Missing products stay visible. |
| Exercise actual systems, attachments, environment and interactions in single-player and populated worlds, mixed-fidelity traffic and supported matches including F-16 2v2. | Scenario authors | Empty scenes understate load. |
| Drive representative controls and interactions. Exercise pause, restart and speed change outside measurement. Record hardware, build, host, renderer, viewport, quality, active tiers, vehicle count, inputs and duration. | Benchmark runner | Enable reproducible comparisons. |
| Divide simulated seconds advanced between displayed frames by monotonic wall seconds between those frames. Report FPS, fresh state presentations/s, frame-time percentiles, solver time and startup separately. | Render benchmarks | Repaints cannot inflate throughput. |
| Target every rate through 32× at every tier with rendering enabled, including 20× full physics. Require at least three independent runs with two seconds warm-up and ten measured wall seconds each. | Release verification | Reduce startup and scheduling noise. |
| Require median achieved rate within 5% of requested, at least 30 FPS and 15 fresh presentations/s. Reject invalid states, stalls, unplanned resets, early termination, missing assets or disabled systems. | Release verification | Exclude incomplete runs. |
| Report absent, failed, unsupported, unmeasured and passing combinations separately. Claim full coverage only when every required row passes on the recorded configuration. | Report | Prevent selective reporting. |
| Report isolated solver speed separately, including the F-16 surrogate target of at least 100×. | Physics benchmark | Distinguish solver and presentation costs. |
| Replay identical inputs against High. Check held-out trajectories, events, rates, forces and visible deformation. Document per-model tolerances, valid operating range and worst cases before promotion. | Model tests | Position alone can hide errors. |

## References

- [Simulation system composition, proposed §5](SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md#5-shared-viewport-overlay)
- [GUI vocabulary and default layout](../modelica/Rumoca/GUI/package.mo)
- [Interface comparison follow-up (U07)](../docs/dev-guide/src/runtime/sim-todo.md#model-browser-and-common-interface)
- [Ocean Web migration checklist](../docs/dev-guide/src/runtime/ocean-gui-checklist.md)
- [Rendered placement benchmark](../packages/lab/bench-rendered.mjs)
- [Rendered match benchmark](../packages/lab/bench-match.mjs)
- [Model replay benchmark](../packages/lab/bench-models.mjs)
