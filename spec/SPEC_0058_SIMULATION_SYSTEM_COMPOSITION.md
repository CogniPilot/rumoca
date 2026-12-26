# SPEC_0058: Simulation System Composition

## Status

PROPOSED

## Summary

Compose world and entity systems through typed Modelica interfaces, then
publish the compiled composition for launchers, renderers, and engine plugins.
Keep the simulation and its timing independent of the host.

## Motivation

- Content authors need to add fields, sensors, and controllers using ordinary Modelica.
- The launcher needs to explain whether an entity has the services it requires.
- The browser, Bevy, and headless hosts need the same simulation and observable outputs.

## Specification

All rules below are proposed. The first implementation covers source assembly,
composition diagnostics, and inspection of one compiled scenario.

### 1. Ownership and composition

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Define reusable component interfaces, systems, and mathematical operations in `modelica/Rumoca`. Put world- or entity-specific Modelica implementations and adapters in their owning Modelica pack. | Library and content | Shared behavior has one implementation. |
| Scope each system instance to a world or an entity. A world-owned system may operate on an explicitly connected set of entities. | Composed Modelica model | Scope and participants are visible in source. |
| Declare participants and provider selection using Modelica instances, `connect`, and `redeclare`. Resolve the selected packs and all structural choices before compiling the scenario. | Source assembly and Modelica elaboration | The solver receives a closed model. |
| Describe public ports by semantic role, type, shape, and units and coordinate frame where applicable. Declare the interface revision, required providers, and optional bindings with explicit defaults. | Modelica interfaces and checked metadata | Compatibility can be checked before launch. |
| Use one producer per directed input, including commands. Express arbitration as a connected selector or reducer. Validate acausal interfaces under Modelica connection rules. | Composition validation | Signal ownership and physical conservation follow their own semantics. |
| Resolve conflicting providers, missing required services, and incompatible interfaces with diagnostics naming the affected instance and source. | Composition validation | Authors can fix the binding at its source. |

#### Collision participation

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Discover declared collision geometry by resolved Modelica component identity during scene assembly. Keep visual geometry independent. Preserve the owning entity, link and local shape identities through batching. | Scene assembly | A link can carry several shapes. A scenery tile can own a batch. |
| Classify a frame as static, kinematic or dynamic from its declaration. A zero instantaneous velocity does not change that classification. | Modelica body | An idle vehicle can receive an impulse. A prescribed platform moves without integrating a reaction. |
| Publish fixed geometry in world coordinates and moving geometry in owner coordinates. Use SI units, world-frame linear and angular velocities, and return force and moment at the owner origin in world axes. | Collision components | Ports and standalone frame adapters share one convention. |
| Bind a single world collision service for a composed interaction. Exclude fixed–fixed and same-frame pairs. Honor group and link exclusions. Identify which consumer applies a response when a specialized contact law is used. | World system | No self-reaction or duplicate loads. |
| Derive structural dimensions from the assembled model. Keep candidate storage separate from the number of scenery objects. A bounded interface must signal overflow and must never discard live candidates. | Scene assembly and runtime | A compact FMU can query a large environment. |
| Keep spawn suggestions separate from service requirements. Expose unbound systems before launch and allow geometry-only placement in that case. | Shared host contract | A user can inspect any model, including mounted sensors, outside its usual world. |

### 2. Execution and publication

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Solve continuous equations, event equations, and clocked partitions according to Modelica and the selected target's capabilities. Keep adapter metadata descriptive of the compiled execution. | Compiler and simulation runtime | Execution follows model semantics. |
| Exchange commands and observables at the target's supported time boundaries. A presentation host consumes a time-stamped snapshot of committed values through declared bindings. | Runtime boundary and host | Frame pacing cannot change the model. |
| Publish one versioned description of the compiled scenario with source and instance identity, system scope, actual bindings, required host capabilities, and exposed I/O. Derive it from elaborated declarations and export metadata. | Build and export | Inspectors and hosts can use the same description. |
| Keep a pack in its own top-level Modelica namespace and validate its dependency on the core. Build the standard pack and its compatible core from one monorepo revision. | Source packaging and releases | Names and dependencies resolve consistently. |
| Open a built-in Empty World without packs. Discover installed manifests from configured directories and available offers from configured catalogs. Delay asset downloads until a user selects content. | Simulator launch and asset loading | Startup and installed packs work offline. |
| Apply the same generated runtime compatibility check to local and online offers and before opening a runtime. Reuse verified asset files across installs. | Catalog, runtime loader, and cache | Compatibility follows the installed runtime. |
| Keep older installed pack revisions usable with their compatible simulator releases. Widen accepted runtime IDs only after cross-release tests pass. Keep asset reuse independent of executable compatibility. | Releases, launcher, and asset cache | Updates preserve usable installations. |
| Report each system's owner, inputs, outputs, and timing where known. Show availability and connection diagnostics before running the model. | Shared launcher and inspector | Authors can see what their scenario will run. |
| Select distinct structural compositions by loading their own compiled products. Any future in-run activation uses model-defined events over predeclared capacity and explicit entity lifetimes. | Launcher and Modelica model | Running topology remains well defined across hosts. |
| Stream and change the detail of presentation assets independently of physics. Author transitions that change simulated behavior as explicit model events or supported runtime coupling boundaries. | Asset host and simulation runtime | Camera motion leaves physical results invariant. |

### 3. Engine embedding

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Publish a model with target, platform, and interface requirements. Use the existing FMI 3 Co-Simulation route as the first portable native runtime contract. | Runtime exports and content packs | A model can move between engine integrations. |
| Define session ownership, initialization, supported step and reset behavior, command timing, and batch buffer lifetimes independently of an engine API. | Shared runtime contract | Adapters can use the same lifecycle. |
| Publish binding units, axes, pose convention, and entity identity. Convert coordinates and schedule presentation in the adapter. | Composition description and host adapter | Engine conventions stay outside the model. |
| Assign one authority to each simulated body. Define exchanges with an external solver as explicit coupling with a declared interval and state ownership. | Scenario and adapter | Each body has one state owner. |
| Exercise the contract through the existing Bevy host and a headless reference. Preserve the same model artifacts and fixture for future Unity, Unreal, and Gazebo adapters. | Interoperability tests | One scenario witnesses reuse across hosts. |

### 4. Multiplayer authority and timing

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Give each room one authoritative simulation session. The authority advances the composed Modelica world and assigns a monotonically increasing tick to each committed snapshot. | Room simulation host | Clients share one timeline for collisions, weather, and scoring. |
| Use Modelica `time` inside the composition. Associate the room tick and any time origin with the world session, and give time-dependent systems the world time through their interfaces. | Runtime boundary and world systems | Shared time works for every system and scenario. |
| Sequence, validate, and apply player commands at authoritative ticks. Define how a late or disconnected client’s controls expire. | Input transport and authoritative host | Clients can join, stall, or disconnect independently. |
| Replicate time-stamped entity state by stable ID. Interpolate remote presentation and optionally predict locally controlled entities, with reconciliation from authoritative state. A client may disable prediction and reduce rendering quality while retaining control. | Snapshot transport and client | A slow client does not slow the room. |
| Offer a thin client mode in which the host steps the FMU and the client sends controls and renders committed snapshots. | Launcher and runtime host | Devices can participate without running local physics. |
| Advance coupled world physics inside its composition. For separate FMI 3 Co-Simulation instances, negotiate capabilities and publish only at committed communication points. Require state restore and verify replay before enabling rollback. | Co-Simulation importer | Host acknowledgments reflect the time actually committed. |
| Verify one room with two colliding entities, a late join, packet loss and reordering, and a client running at 0.2× real time. Compare the authoritative replay and confirm that the slow client keeps controlling its entity. | Multiplayer integration tests | Timing and contact behavior can be checked under load. |

### 5. Shared viewport overlay

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Use Ocean World as the interaction reference for the shared viewer in Rumoca Sim and Lab. Keep it usable by an attached client without an editor, compiler or second simulation clock. | Viewer and session owner | One viewer supports standalone, authoring and externally driven sessions. |
| Supply world-specific panels from the scenario's typed command and observation bindings. The overlay consumes the same committed frame as any renderer. | Scenario and overlay | Panels work with local and host-owned simulation. |
| Describe control roles, bindings, units, limits, and action semantics in Modelica. Validate those declarations against the compiled scenario before template rendering. | GUI description and export validation | Every backend receives the same checked interface. |
| Publish one read-only view of the Modelica GUI with layout constraints, text roles, palettes, defaults and named actions. Share layout, interaction and accessible semantics across native and web viewers. | Jinja targets and viewer | Templates project data. The viewer measures text and resolves layout against its usable viewport. |
| Allow CPU or GPU overlay drawing independently of the scene renderer. Preserve focus, pending edits and the simulation session across changes. | Viewer | Device choice leaves model behavior and input ownership unchanged. |
| Keep the native Rust application independent of engine plugins. Share the session and scenario catalog with adapters such as the Bevy plugin. | Native host and engine adapters | A user can operate the simulator without linking a game engine. |
| Keep local presentation changes and preview state separate from simulation commands. Release captured controls when a dialog takes focus. | GUI host | Cancel, resize, or focus loss cannot leave an actuator held. |
| Replay the same snapshots and user actions through each GUI backend. Compare displayed values, emitted commands, and unsupported-control diagnostics. | GUI interoperability tests | Backend parity can be verified without pixel equality. |

### 6. Current source and first increment

`Rumoca.Simulation.Systems.Render` already publishes a typed aggregate of pose
outputs for explicitly connected slots. The following declarations come from
[Render.mo](../modelica/Rumoca/Simulation/Systems/Render.mo).

```modelica
parameter Integer nEntities(min=0) = 0 "Slots";
parameter Integer maxLinks(min=0) = 0 "Link-pose capacity per slot";
Core.RenderedSlot entities[nEntities](each maxLinks=maxLinks);
output Real pose[nEntities,7] "Root poses {r1,r2,r3,qw,qx,qy,qz}, one row per slot";
```

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| Begin with Empty World and Defender. Export the world, the entity adapter, the command binding, and the existing render slot in the composition description. | Source pack build and export | One small scenario exercises both scopes. |
| Check a missing provider, a duplicate command producer, and an incompatible port shape. Compare time-aligned model outputs across headless and presentation hosts using the same inputs and step policy. | Content integration tests | Tests establish wiring and host independence. |
| Use AltimeterOverHill and BallsCollide to cover a world field and a multi-entity interaction. Exercise an Ocean scenario before expanding the public contract. | Library and content tests | The contract must fit sensors and coupled physics. |

## Rationale

Scoped attachment and typed requirements bring engine-style authoring to
a compiled physical model. Composition metadata can describe and validate
the result without introducing another language for equations or scheduling.
The first increment can use existing connectors and exporters.

## References

- [Simulation pack roadmap](../docs/dev-guide/src/runtime/simulation-pack-roadmap.md)
- [Simulation system composition literature review](../docs/dev-guide/src/runtime/system-composition-review.md)
- [Rumoca Sim, Rumoca Lab and the Modelica GUI](../docs/dev-guide/src/runtime/gui-overlay-proposal.md)
- [Modelica 3.6 connectors and connections](https://specification.modelica.org/maint/3.6/connectors-and-connections.html)
- [Modelica 3.6 synchronous language elements](https://specification.modelica.org/maint/3.6/synchronous-language-elements.html)
- [FMI 3.0.2](https://fmi-standard.org/docs/3.0.2/)
- [Unity Netcode for Entities time synchronization](https://docs.unity.cn/Packages/com.unity.netcode%401.6/manual/time-synchronization.html)
- [Unity Netcode for Entities snapshots](https://docs.unity.cn/Packages/com.unity.netcode%401.6/manual/ghost-snapshots.html)
- [SSP 2.0.1](https://ssp-standard.org/docs/2.0.1/)
- [SPEC_0038 unified FMI execution](SPEC_0038_UNIFIED_FMI_EXECUTION.md)
- [SPEC_0046 scheduled discrete ownership](SPEC_0046_SCHEDULED_DISCRETE_OWNERSHIP.md)
