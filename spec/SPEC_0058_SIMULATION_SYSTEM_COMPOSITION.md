# SPEC_0058: Simulation System Composition

## Status

PROPOSED

## Summary

Compose worlds and entities through typed Modelica interfaces and publish
one host-independent description of the compiled simulation and its timing.

[Composition](#1-ownership-and-composition) · [Execution](#2-execution-and-publication) · [Embedding](#3-engine-embedding) · [Multiplayer](#4-multiplayer-authority-and-timing) · [Viewport](#5-shared-viewport-overlay) · [First increment](#6-current-source-and-first-increment)

## Specification

### 1. Ownership and composition

| Rule | Owner | Why |
|---|---|---|
| Define reusable interfaces, systems and math in `modelica/Rumoca`. Keep world-specific and entity-specific Modelica implementations and adapters in their packs. | Library and packs | Share behavior across hosts. |
| Scope each system to one entity or world. Worlds may operate on explicitly connected entities. Keep scenario assembly separate and bind world services and placed systems explicitly. | Scenario | Make participants visible. |
| Select participants and providers with Modelica instances, `connect` and `redeclare`. Resolve packs and structural choices before compilation. | Source assembly | Close the model before solving. |
| Declare public port roles, types, shapes, units, applicable coordinate frames, interface revisions, required providers and explicit defaults for optional bindings. | Interfaces | Check compatibility before launch. |
| Require a single producer per directed input including commands. Connect selectors or reducers for arbitration. Apply Modelica connection rules to acausal interfaces. | Composition validation | Preserve physical conservation. |
| Diagnose provider conflicts, missing required services and incompatible interfaces by instance and source. | Composition validation | Locate faulty bindings. |

#### Encapsulation of pack entities

| Rule | Owner | Why |
|---|---|---|
| Protect state, integrator storage, temporaries and internal instances. Expose construction parameters, constants, typed connectors, directed inputs and observations. Treat shared `outer` services as dependencies. | Entity declarations and bases, including unlisted components | Keep implementation private. |
| Give interchangeable implementations identical interfaces and select through constrained declarations. Expose model choices and structural parameters needed by scenarios. | Instantiation and composition tests | Enable substitution. |
| Connect ports or read declared observations. Forbid reading or modifying another entity's implementation through nested paths, including exported control and display bindings. | Access, pack and interface checks | Enforce encapsulation across hosts. |

#### Compile-time contracts

Only `annotation(__rumoca(ECS="…"))` opts a declaration into simulation
checks. Unrelated same-named classes retain ordinary Modelica semantics.

| Role | Required checks | Why |
|---|---|---|
| `entity`, `system` | Apply encapsulation to descendants and public bases. | Include inherited interfaces. |
| `component` | Pair concrete descendant connectors by revision and resolved type identity. Preserve published interfaces including nested records. Bump revisions on change. | Protect compatibility. |
| `world` | Declare common services on the world interface. Systems depend on it through `outer`. | Allow world substitution. |
| `library`, `pack`, `entities`, `systems`, `worlds` | Forbid library dependencies on packs and entity or system dependencies on worlds. | Prevent content coupling. |

Check resolved declarations in the compilation unit. Locate the offending
declaration and member or dependency in source. Trimmed units may omit a
connector peer. Check completeness and published revisions across the full
pack. Consult catalogs only for publication metadata.

#### Checking a source pack

| Rule | Owner | Why |
|---|---|---|
| Independently check source and catalog for every published world and adapter, including unplaced entries. Resolve roles against the scene contract. Reject missing, partial, duplicate and misclassified entries. | Pack validation | Establish publication independently of placements. |
| Verify instance choices and service availability. An unbound service may exclude a pairing. | Composition | Distinguish unavailability from missing content. |
| Keep entities and their systems reusable across worlds. Supply site geometry, routes and services through data, replaceable providers or explicit scenarios. Declare inter-pack dependencies. | Packs | Isolate site decisions. |
| Resolve references and imports by Modelica identity including inherited and protected dependencies. Ignore documentation links. | Dependency checks | Capture indirect use. |
| Before connection, pair each concrete ECS connector ending in `Port` with its corresponding `Slot` in the same package. Match positive revision, members, types, units, dimensions and structural parameters. Reverse directed signals. | Connector checks | Validate both declarations. |
| Check instantiated dimensions and acausal connections normally. Resolve inherited world services and dependencies. Keep published controls and observations compatible across fidelity tiers. Check consumed types, directions and dimensions and validate flattened instances on export. | Instantiation and export | Preserve actual bindings. |

#### Collision participation

| Rule | Owner | Why |
|---|---|---|
| Discover collision geometry by resolved component identity independently of visuals. Preserve entity, link and local shape identities through batching. | Assembly | Links may carry multiple shapes. |
| Retain declared static, kinematic or dynamic classification at zero velocity. | Modelica body | Idle vehicles can receive impulses. |
| Publish fixed geometry in world coordinates and moving geometry in owner coordinates. Use SI units throughout. Express linear and angular velocities in world axes. Return forces and moments at the owner origin in world axes. | Collision components | Share frame conventions. |
| Bind one world collision service per composed interaction. Exclude fixed–fixed and same-frame pairs. Honor link and group exclusions. Identify the response consumer for specialized contact laws. | World system | Prevent duplicate loads. |
| Derive structural dimensions from assembly. Size candidate storage independently of scenery count. Signal overflow without dropping live candidates. | Assembly and runtime | Support large environments. |
| Separate spawn suggestions from service requirements. Disclose unbound systems before launch and permit geometry-only placement. | Hosts | Allow inspection anywhere. |

### 2. Execution and publication

| Rule | Owner | Why |
|---|---|---|
| Solve continuous equations, events and clocked partitions under Modelica semantics and target capabilities. Adapter metadata describes compiled execution. | Compiler and runtime | Preserve model semantics. |
| Exchange commands and observations at supported target boundaries. Present time-stamped committed snapshots through declared bindings. | Runtime and hosts | Isolate frame pacing. |
| Derive one versioned scenario description from elaborated declarations and export metadata. Include source and instance identity, scope, actual bindings, required host capabilities and exposed I/O. | Export | Unify inspection and launch. |
| Give each pack its own top-level Modelica namespace. Validate core dependencies. Build the standard pack and compatible core from one monorepo revision. | Releases | Ensure consistent resolution. |
| Open built-in Empty World without packs. Discover manifests in configured directories and offers in configured catalogs. Download assets only after selection. | Launcher | Support offline startup and installed packs. |
| Apply one generated runtime compatibility check to local and online offers and before opening runtimes. Reuse verified assets across installs independently of executable compatibility. | Catalog, loader and cache | Avoid redundant downloads. |
| Preserve older packs with compatible releases. Require passing cross-release tests before widening runtime IDs. | Releases | Protect installations. |
| Before launch show availability, connection diagnostics and each system's owner, inputs, outputs and known timing. | Launcher and inspector | Explain composition. |
| Load distinct compiled products for structural alternatives. In-run activation requires model events, predeclared capacity and explicit lifetimes. | Launcher and model | Bound topology. |
| Stream and vary presentation detail independently of physics. Change behavior only through explicit model events or supported coupling boundaries. | Assets and runtime | Camera motion preserves physics. |

### 3. Engine embedding

| Rule | Owner | Why |
|---|---|---|
| Publish target, platform and interface requirements. Use FMI 3 Co-Simulation as the first portable native contract. | Export | Support multiple engines. |
| Specify session ownership, initialization, supported steps and resets, command timing and batch buffer lifetimes independently of engine APIs. | Shared runtime | Unify lifecycle. |
| Publish binding units, axes, pose convention and entity identity. Adapters convert coordinates and schedule presentation. | Description and adapter | Isolate engine conventions. |
| Assign one authority per body. Declare external solver coupling intervals and state ownership. | Scenario and adapter | Prevent conflicting updates. |
| Support headless hosts with independent clocks. Key mirrors by source, session generation and model ID. Coalesce only complete presentations from accepted steps. Reject stale results after reset or retirement. | Adapter and tests | Permit safe ID reuse. |
| Test Bevy and a headless reference with identical artifacts and fixture. Preserve them for Unity, Unreal and Gazebo. | Interoperability tests | Demonstrate reuse. |

### 4. Multiplayer authority and timing

| Rule | Owner | Why |
|---|---|---|
| One authoritative session per room advances the composed Modelica world. Assign monotonically increasing ticks to committed snapshots. | Room host | Share one timeline. |
| Use Modelica `time` inside the composition. Bind ticks and any time origin to the world session. Supply world time through system interfaces. | Runtime and systems | Synchronize participants. |
| Sequence, validate and apply commands at authoritative ticks. Define expiry for late and disconnected controls. | Input authority | Handle stalls. |
| Replicate time-stamped state by stable entity ID. Interpolate remote presentation. Reconcile optional local prediction against authoritative state. Allow disabling prediction and reducing quality without losing control. | Clients | Accommodate slower devices. |
| Offer thin clients that send controls and render committed snapshots while hosts step FMUs. | Launcher and host | Support remote physics. |
| Advance coupled physics within its composition. Negotiate separate FMI 3 Co-Simulation instances' capabilities. Publish only committed communication points. Require state restore and verified replay before rollback. | Importer | Respect committed time. |
| Test two colliding entities, late join, packet loss and reordering, and a 0.2× client together. Compare authoritative replay and confirm continued slow-client control. | Integration tests | Exercise timing under load. |

### 5. Shared viewport overlay

| Rule | Owner | Why |
|---|---|---|
| Apply the [shared interface proposal](SPEC_0061_RUMOCA_LAB_INTERFACE_DESIGN.md) to Lab and embedded panels. Track Ocean Web interactions as migration coverage. Support attached clients without an editor, compiler or second clock. | Viewer | Support externally driven sessions. |
| Author instruments, HUDs, panels, visuals and interaction in `Rumoca.GUI` or packs using its types. Project identical definitions to both hosts. | Modelica and generators | Share behavior. |
| Bind world panels to typed scenario commands and observations. Consume the renderer's committed frame. | Overlay | Synchronize displays. |
| Validate Modelica control roles, bindings, units, limits and action semantics against the compiled scenario before templating. | Export | Catch invalid controls. |
| Publish one read-only GUI with layout constraints, text roles, palettes, defaults and named actions. Share layout, interaction and accessibility semantics. Hosts measure text and resolve viewport layout. | Jinja targets and viewers | Adapt to available space. |
| Select CPU or GPU overlay drawing independently of scene rendering. Preserve focus, pending edits and session across changes. | Viewer | Protect input ownership. |
| Keep native Rust independent of engine plugins. Share session and scenario catalog with adapters including Bevy. | Native host | Enable standalone use. |
| Separate presentation and previews from simulation commands. Release captured controls on dialog focus, cancellation, resize and focus loss. | GUI hosts | Prevent stuck actuators. |
| Replay identical snapshots and actions across GUI backends. Compare values, emitted commands and unsupported-control diagnostics. | Interoperability tests | Verify semantic parity. |

#### Simulation build outputs

| Rule | Owner | Why |
|---|---|---|
| Track Modelica inputs, interface versions, templates, authored assets and build tools. Generate panels, display tables, evaluators, material programs and site metadata during builds. Never track outputs. | Build and version control | Keep sources authoritative. |
| Direct native and WebAssembly Cargo builds run the host compiler as a build dependency and consume private products under `OUT_DIR`. Generate browser modules before site collection or testing. | Build tools | Support clean builds. |
| Fail production builds on generation errors regardless of stale files. Check indexed paths against declared products in CI. | Build and CI | Prevent stale publication. |

#### Rendering ownership

| Rule | Owner | Why |
|---|---|---|
| Author projections, lighting, shading, effects, particle trajectories and coverage in `Rumoca.Rendering`. Configure through pack components. | Modelica | Share scene calculations. |
| Submit identical committed surface grids, wave axes, light directions, exposure and time-stamped water releases. Preserve state across renderer changes. Treat unavailable declared samples as interface errors. | Hosts | Keep views synchronized. |
| Resolve typed equations, reject unsupported operations and generate callable material functions. | Compiler and material target | Enforce model semantics. |
| Declare texture and uniform layouts, coordinate conversions, sampling, stage I/O and draw entry points. Preserve the same evaluation order across backends. | Target templates | Align shaders. |
| Handle backend bindings, vertex formats and resource allocation. Bind buffers and textures, select generated entry points and submit draws. | Adapters | Isolate device APIs. |
| Verify reproducible outputs against sources on every target. Reject handwritten host programs, inline shaders, local effects and material patching. Inventory exact historical sources, freeze them until migration and remove migrated entries. | Repository tests | Prevent drift. |
| Retain per-hull releases in world coordinates until dispersed, even through lift or turns. Publish displacement, breaking bow spray and residual foam separately. Never infer breaking from height alone. | Wake model | Preserve wake history. |
| Compare backends on identical frames above and below water with one hull lifted and low sun. | Rendering tests | Exercise difficult lighting and motion. |

### 6. Current source and first increment

First implement source assembly, composition diagnostics and inspection of one compiled scenario.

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

## References

- [Simulation system composition literature review](../docs/dev-guide/src/runtime/system-composition-review.md)
- [Rumoca Lab and the Modelica GUI](../docs/dev-guide/src/runtime/gui-overlay-proposal.md)
- [Modelica 3.6 connectors and connections](https://specification.modelica.org/maint/3.6/connectors-and-connections.html)
- [Modelica 3.6 synchronous language elements](https://specification.modelica.org/maint/3.6/synchronous-language-elements.html)
- [FMI 3.0.2](https://fmi-standard.org/docs/3.0.2/)
- [Unity Netcode for Entities time synchronization](https://docs.unity.cn/Packages/com.unity.netcode%401.6/manual/time-synchronization.html)
- [Unity Netcode for Entities snapshots](https://docs.unity.cn/Packages/com.unity.netcode%401.6/manual/ghost-snapshots.html)
- [SSP 2.0.1](https://ssp-standard.org/docs/2.0.1/)
- [SPEC_0038 unified FMI execution](SPEC_0038_UNIFIED_FMI_EXECUTION.md)
- [SPEC_0046 scheduled discrete ownership](SPEC_0046_SCHEDULED_DISCRETE_OWNERSHIP.md)
