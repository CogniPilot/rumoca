# Simulation system composition review

Rumoca should expand its **Modelica system definitions** with scoped composition,
typed dependencies, and a common inspector. Gazebo provides the closest authoring
precedent. Bevy shows how to expose access and ordering contracts. Unity makes a
strong case for baking and inspecting the result. Unreal Mass shows how to
manage representation and simulation detail at different scales. Modelica and
FMI determine what those ideas mean for a coupled physical simulation.

This review compares the official engine contracts and the modeling standards
with Rumoca's source. The performance literature offers hypotheses to measure
in Rumoca. The proposed rules are in
[SPEC_0058](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md).

## Where Rumoca stands

Rumoca already has the physical architecture needed for this design. The
domain-neutral core has an entity identity, a rendered component, and a
command port. The robotics layer adds an Earth world with replaceable air,
water, surface, and terrain functions. Its `PartialSystem` binds an entity
adapter to the enclosing world and exposes sampling sites and collision
inputs. `Render`, `Altimetry`, and `Collision` operate on parameter-sized
connector arrays. The composition is explicit in the Modelica scenario.
[Core source](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Simulation/Core/package.mo),
[Earth world and robotics ports](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Simulation/Robotics/package.mo),
[Entity adapter interface](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Simulation/Robotics/PartialSystem.mo),
[Reusable systems](https://github.com/CogniPilot/rumoca/tree/main/modelica/Rumoca/Simulation/Systems).

The main gap is discoverability. A model author can see the package and
connections. A launcher needs a simpler answer about which world, entities,
and providers a compiled product can run. For example, a field can fall back
to a sentinel that asserts if called. A declaration of required field roles
would let the launcher explain an incompatible pairing before a user gets to
that call. The declared contract needs to be checked where the compiler can
resolve it, with actual runtime validation for requirements that depend on input
values. Likewise, the existing render arrays do much of the work already.
Their export needs to carry sufficient instance and mesh-binding metadata
for either viewer to consume it with the same interpretation.
[World field sentinels](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Simulation/Robotics/package.mo),
[Render outputs](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Simulation/Systems/Render.mo).

## Gazebo Sim and scoped attachment

Gazebo Sim's Entity Component Manager holds entities and their component
data. Systems query those entities, then read or update components through the
manager. An SDF declaration can attach a system plugin to a world, model,
sensor, or actor. During configuration the system receives the parent entity.
Attachment supplies context. The system's implementation determines which
entities it queries. A model-attached plugin can use context to find its own
actuators, while a world-attached one can coordinate several models.
[Gazebo system plugins](https://gazebosim.org/api/sim/10/createsystemplugins.html),
[Entity Component Manager](https://gazebosim.org/api/sim/8/usingcomponents.html).

Gazebo still gives systems several points in a simulation step. `PreUpdate`
can prepare commands, `Update` participates in step work, and `PostUpdate`
provides read-only access to results. The post-update boundary is especially
useful for a viewer or logger. Rumoca can adopt that boundary at the target's
supported communication point, after any relevant event processing. Gazebo's
plugin lifecycle also suggests a clear place to validate each attachment.
The Rumoca equivalent of selecting a plugin is selecting and instantiating a
Modelica provider in a composition. The controller's evaluation and a
contact model's equations then follow their own model semantics.
[Gazebo lifecycle interfaces](https://gazebosim.org/api/sim/10/createsystemplugins.html).

An Empty World can supply terrain and air. A Defender adapter can consume
those fields and accept commands. An Ocean world can provide moving
water and harbor contacts. The same class can be reused across compatible
scenarios while each instance keeps a distinct owner. A sensor or actor is
an entity, so entity scope covers both without adding two more namespaces.

## Bevy and explicit dependency contracts

Bevy systems express access with their parameter types. A query can request
shared reads or mutable access, and access conflicts restrict concurrent
execution. Systems can be grouped in sets and ordered using explicit
dependencies. A compatible set of accesses permits concurrency. Any
functional ordering the application relies on needs to be expressed separately.
Bevy's app and sub-app structure can also keep presentation data in its own
ECS world. Its asset server owns asynchronous asset loading and asset
dependencies. These mechanisms give Rumoca's native host useful rendering and
I/O tools without tying the Modelica interfaces to Bevy types.
[Bevy systems](https://docs.rs/bevy/latest/bevy/ecs/system/),
[Bevy scheduling](https://docs.rs/bevy/latest/bevy/ecs/schedule/),
[Bevy SubApp](https://docs.rs/bevy/latest/bevy/app/struct.SubApp.html),
[Bevy AssetServer](https://docs.rs/bevy/latest/bevy/asset/struct.AssetServer.html).

For Rumoca, typed access means that a port exposes a value, requires a value,
or participates in an acausal connection. A directed input can have one source
and any number of readers of the published result. Manual driving and a
navigation controller can both propose commands to one explicitly connected
selector. A contact coupling can instead form part of the same equation
system. The port graph belongs in the inspector and in binding validation.
Dependency analysis for solver work still uses the complete elaborated equations.
Acyclic host jobs such as tile decode and mesh upload can use native scheduling.

## Unity Entities and an inspectable build product

Unity Entities baking generates runtime entity data from editor authoring
objects. Systems run in update groups, including default initialization,
simulation, and presentation groups. Creation and update order have distinct
controls. The Systems window exposes hierarchy, ordering, enablement, matched
entity counts, and timing. Those inspection features reduce the cost of
diagnosing an entity that appears correctly in the editor but receives no work
at runtime. [Unity baking](https://docs.unity3d.com/Packages/com.unity.entities@1.3/manual/baking-overview.html),
[Unity system groups](https://docs.unity3d.com/Packages/com.unity.entities@1.3/manual/systems-update-order.html),
[Unity Systems window](https://docs.unity3d.com/Packages/com.unity.entities@1.3/manual/editor-systems-window.html).

Rumoca already has a build boundary that can serve the same purpose. A source
pack, Modelica composition, and selected runtime target produce a launchable
artifact. Add an inspectable description at that boundary. For example, an
author selecting Defender in Empty World should see the terrain provider, the
command producer, the adapter, and the published pose. A missing provider
should identify the consumer and source location. The description should
distinguish a system present in this build from a system available in its
source pack, and report timing only where the runtime measures it. A browser
setting such as hiding a mesh can be immediate. Selecting a controller that
changes model structure can select a different compiled configuration.

## Unreal Mass and large-world representation

MassEntity stores data in fragments and groups identical compositions into
archetypes and chunks. Processors query sets of fragments and operate over
matching entities. Structural changes can be deferred through commands.
Entity configuration assets use traits to assemble reusable compositions.
MassGameplay adds representation, spawning, and level-of-detail policies.
Its representation options include detailed actors, cheaper actors, instanced
meshes, and no visible representation. The documentation also describes
simulation LOD independently of representation LOD.
[MassEntity](https://dev.epicgames.com/documentation/en-us/unreal-engine/overview-of-mass-entity-in-unreal-engine),
[MassGameplay](https://dev.epicgames.com/documentation/en-us/unreal-engine/overview-of-mass-gameplay-in-unreal-engine).

The immediate transfer is to publish batched outputs for compatible entities
and stream representations by region. For Coastal Drive, a tile may switch
between a detailed building and a skyline proxy while the Defender's terrain
query still uses the same Modelica field. The camera can cross a tile boundary
without changing contact geometry. Traffic population and reduced simulation
detail require their own authoring decision. A distant car that still affects
an interaction needs a declared model or coupling policy. Its mesh visibility
is an independent condition.

An empirical comparison of two C++20 ECS implementations found that
archetypes favored large iteration workloads and sparse sets made composition
changes cheaper in the tested cases. This is a storage result for the studied
implementations. Rumoca needs its own measurements of solver work, export
batch size, asset upload time, and changes in active population before choosing
a storage strategy. The existing parallel output arrays are a reasonable
starting point for that measurement.
[ECS runtime performance comparison](https://diglib.eg.org/items/6e291ae6-e32c-4c21-a89b-021fd9986ede).

## Modelica, FMI, and SSP

Modelica connections have physical semantics. A connection set may equate
potential variables and sum signed flow variables. A directed input has
different rules. Collision, suspension, fluid networks, and similar couplings
can be simultaneous, so topologically sorting content systems by a declared
priority would change the problem. Keep structural composition in instances,
connectors, and redeclarations. Keep the solved order in the compiler and
runtime. [Modelica connections](https://specification.modelica.org/maint/3.6/connectors-and-connections.html),
[Modelica equations](https://specification.modelica.org/maint/3.6/equations.html).

Modelica also has ordinary events and synchronous clocked equations. Clock
inference checks rate boundaries and the language provides explicit
`sample` and `hold` conversions between clocked and continuous domains.
A controller's sample interval should be declared in the model. Physical
contacts may also cause events at state-dependent times. A viewer's frame rate
can vary independently of either. Native clock support is a target capability
to verify when a scenario requests it.
[Modelica synchronous language](https://specification.modelica.org/maint/3.6/synchronous-language-elements.html),
[Otter et al., Fundamentals of Synchronous Control in Modelica](https://elib.dlr.de/78420/).

FMI distinguishes Model Exchange, Co-Simulation, and Scheduled Execution.
Co-Simulation has communication points and optional features such as Event
Mode and early return. Scheduled Execution allows an importer to activate
exported partitions in response to input clocks. The FMI capabilities declared
by the built product govern each integration, including any supported
structural-parameter reconfiguration. Start with the current Co-Simulation
path for scene composition. Consider Scheduled Execution when a concrete
multi-rate or hardware integration needs it and the target supports it.
[FMI 3.0.2](https://fmi-standard.org/docs/3.0.2/),
[Modelica Conference paper on FMI 3.0](https://2021.international.conference.modelica.org/proceedings/papers/Modelica2021session1A_paper1.pdf).

SSP already models hierarchical system structure, connector declarations,
parameter values, and data packaging for interchange. Version 2 supports
Modelica components and both causal and acausal connection semantics. Rumoca
can keep its scene-specific description small by exposing the resolved
composition and its world and presentation bindings. If users need
interchange with other tools, map the applicable topology and parameter data
to SSP. Adopted interchange features should have round-trip tests before
becoming an authoring dependency.
[SSP 2.0.1](https://ssp-standard.org/docs/2.0.1/),
[SSP 2.0 capabilities](https://modelica.org/news/2025-01-08-ssp-20-released/).

## Proposed composition

| Concern | Modelica and compiled runtime | Host |
| --- | --- | --- |
| World | Fields, environmental state, cross-entity interactions | Catalog entry and scene assets |
| Entity | Plant, sensors, controller or actuator adapter | Input device mapping and visible representation |
| Timing | Continuous solve, event settling, clocked work | Submit commands and read committed outputs at supported boundaries |
| Discovery | Build publishes resolved instance, port, and capability metadata | Launcher validates available products and inspector displays bindings |
| Streaming | Explicit model behavior for activation and simulation fidelity | Load tiles, instances, textures, and visual LOD by region |

Use the existing source manifests to locate and assemble model packages.
Shared math and reusable adapters live in `modelica/Rumoca`. An Ocean harbor
adapter lives with Ocean and declares the compatible interfaces it uses.
Each world and entity can keep display metadata in its own folder, while
categories remain browsing aids. Resolve pack versions and model bindings
at build time. A published catalog can link to products for supported targets.
An arbitrary remote native artifact has executable authority, so importing
catalog metadata and selecting an executable product are distinct operations.

For the first increment, publish system kind, owning world or entity,
instance identity, source provenance, and bound ports with type, shape,
units, and frame where applicable. Generate the physical bindings from
the composition and exported variables. Keep display metadata authored in
the content folder. Debug output should be able to name both instances when
a command binding conflicts, and name the selected target when a required
execution capability is unavailable. Define IDs for a compiled scenario and
explicitly authored persistent IDs where save data needs them. Array
positions are a transport detail.

For interactive spawning, a runtime can activate instances in a declared
capacity if the model supports that lifecycle. Specify capacity limits,
the time of activation, initialization and teardown of state, and identity
when a slot is reused. Publish the change at the same committed boundary as
the corresponding state. Scenes that require other topology can select a
newly compiled composition. For large active populations, benchmark the cost
of fixed capacity against partitioned simulations and verify the behavior
of cross-partition interactions before adding dynamic coupling.

## Embedding Rumoca in other engines

Rumoca's existing Bevy host is the reference integration. It already loads
an FMI 3 Co-Simulation FMU, binds the entity table once, reads batched poses,
and translates the model's ENU frame into Bevy coordinates. The same
architecture should let the same compiled scenario run inside a Unity
package, Unreal plugin, or Gazebo system plugin. Design and test the
boundary using Bevy and a headless client first. Adapter implementation for
other engines is a later decision. [Bevy native host](bevy-native-host.md).

### Portable runtime contract

- **Artifacts.** A compiled model and its versioned composition description
  travel together. The description names the executable target and platform,
  compatible interface versions, required capabilities, manifest-relative
  assets, and the typed inputs and outputs to bind. Use FMI 3 Co-Simulation
  for the first native interoperability path. Preserve direct Rust embedding
  for Bevy. If multiple foreign-language adapters need the same loader and
  lifecycle code, expose a small C ABI over that shared implementation. Keep
  the FMU reusable by standard FMI importers.
- **Session lifecycle.** Create, initialize, step, stop, and release a session
  using its documented lifecycle. Give each configured engine world its own
  session for a coupled scenario. Bind signals once at startup and report
  capability and interface failures with the model's names. Serialize
  operations per session and own result buffers across the FFI boundary
  explicitly. Reset or recreate the session and clear buffered inputs and
  entity mappings when a host restarts its world.
- **Time.** The adapter converts the host's elapsed time into supported
  communication intervals, buffers timestamped commands, and advances the
  session only to completed simulation times. Handle partial completion and
  event requests according to the artifact's FMI capabilities. Define pause
  and single-step on simulation time. Interpolate committed poses for display
  when appropriate. Keep worker and rendering synchronization in the adapter.
  [FMI Co-Simulation](https://fmi-standard.org/docs/3.0.2/#fmi-for-co-simulation).
- **Spatial data.** Publish model units, coordinate frame, pose convention,
  links, and entity IDs. The adapter owns basis and unit conversion for every
  imported or exported value it binds. Test orientations and angular rates
  under handedness changes as well as positions. Use the same authored GLBs
  and material parameters where the host supports them. Hosts own the draw
  calls, asset residency, and any backend shader bindings.
- **Physics authority.** Start with Rumoca owning each modeled body's state
  and the host mirroring the published pose. For the first cross-engine
  witness, give the host visual mirrors of those bodies. A later
  two-way contact or force exchange needs explicit authority, time and frame
  conversions, and tests for latency, stability, and missed contacts. A native
  physics scene is usable for other bodies in the engine.

### Adapter entry points

| Host | Proposed entry point | User-facing integration |
| --- | --- | --- |
| Bevy | Build on the existing native FMI host. An app plugin can register session input and ingest systems and publish ECS component data from snapshots. A fixed schedule or dedicated runtime worker can pace communication. [Bevy Plugin](https://docs.rs/bevy/latest/bevy/app/trait.Plugin.html), [Bevy FixedUpdate](https://docs.rs/bevy/latest/bevy/app/struct.FixedUpdate.html). | Add a plugin to an app and point it at the compiled scenario. Use the same session in headless apps. |
| Unity | A package can wrap a shared native runtime through a C ABI and C# interop. A scene component can own the session. An Entities adapter can step it in a fixed-step system group and apply snapshots to entities. [Unity native plug-ins](https://docs.unity3d.com/6000.0/Documentation/Manual/plug-ins-native.html), [Entities fixed-step group](https://docs.unity3d.com/Packages/com.unity.entities@1.3/api/Unity.Entities.FixedStepSimulationSystemGroup.html). | Assign a scenario asset and map declared inputs in the Inspector. Use regular GameObjects for the first demo and make Entities an optional integration. |
| Unreal | A project plugin can stage the runtime as a third-party library. A world subsystem can own one session per world and advance fixed communication intervals. Publish to actors first and provide Mass fragments or processors when the use case needs batches. [Unreal third-party integration](https://dev.epicgames.com/documentation/unreal-engine/integrating-thirdparty-libraries-into-unreal-engine), [Tickable World Subsystem](https://dev.epicgames.com/documentation/en-us/unreal-engine/API/Runtime/Engine/UTickableWorldSubsystem). | Enable the plugin, assign a scenario to the level, and bind controls and observations in C++ or Blueprint. |
| Gazebo Sim | An SDF system plugin can configure a world-scoped session, or a model-scoped session for an independently coupled model. Apply results through the mutable update phases, observe the completed Gazebo state through `PostUpdate`, and reset with the server. For a coupled fleet, declare the plugin once for the world. [Gazebo system plugins](https://gazebosim.org/api/sim/10/createsystemplugins.html). | Add a plugin element with a scenario URI and named entity bindings to SDF. Select authority for the models owned by Rumoca. |

The identity and clock contracts carry across all four. Their wrappers can
have engine-native editors and packaging, including preference for
platform-specific native binaries. A native module or FMU executes in the
host process and should be sourced accordingly. Editor preview, package
loading, and headless runtime tests should exercise the same interface.

Use one test fixture across the adapters. Load Empty World and Defender,
replay a timestamped steering and braking trace, and compare the raw pose
and velocity at common simulated times with a headless reference. Check
visual-space poses against known transforms, including a nonzero
translation and orientation. Run with different frame rates, pause and
single-step, reload the world, and test two independent sessions in one
process. Verify that a missing platform binary or incompatible interface
produces a startup diagnostic. Add the Unity, Unreal, and Gazebo runs
as those adapters are built. This fixture measures model portability
independently of materials or renderer parity.

## Implementation sequence and evidence

1. **Inspect a small composition.** Export the existing Empty World and
   Defender composition and show its providers, input, and pose in the shared
   launcher. Exercise the same description from a headless tool. A missing
   terrain field, duplicate command source, and incompatible port shape should
   each produce a targeted diagnostic.
2. **Check physical and host semantics.** Use AltimeterOverHill to compare
   sampled height to the terrain function and BallsCollide to exercise
   multi-entity contact. Drive Empty World with identical time-stamped commands
   and compare observations at common times across headless, Three.js, and
   Bevy. Use the same artifact and integration settings where supported.
   Record target-specific settings and numerical tolerances for other builds.
   Include a repeat with a varying frame rate and one with rendering disabled.
3. **Add a content-owned system.** Describe an Ocean harbor interaction using
   its existing adapter and render bindings. Verify the package's dependency
   resolution, field availability, and cross-entity outputs. Check an invalid
   pairing before launch. Use the result to refine the contract before
   encouraging third-party packs to depend on it.
4. **Measure large-world behavior.** Drive through multiple Coastal Drive
   streaming boundaries and record tile load latency, resident asset memory,
   simulation step time, and observable continuity. Separately exercise any
   compiled activation limits. Publish measured results before setting a scale
   target or choosing a storage and scheduling strategy.

The first decision is to adopt scoped Modelica composition and make its output
inspectable and usable through a common embedding contract. A prototype can use today's authoring and runtime entry points.
Independent scheduling, runtime composition changes, and interchange should
each have concrete callers and measured acceptance criteria.

## Pack discovery and installation

A simulator install should launch into a flat Empty World with zero installed
packs. It should have an orbit or free camera and no required entity. The
current Defender demo can be offered once its entity and compatible runtime
are available. A library-only user can download `Rumoca` for FFT and other
reusable packages. The Standard Pack bundle includes the matching library.
Coastal Drive is a world in the package. Its streamed presentation is a
published asset product.

Gazebo Fuel is a precedent for configurable online servers and a local
cache. Rumoca should use the same offer manifest for local and online
products. On startup, open Empty World and read installed manifests from
the configured pack directory. Fetch online catalog metadata asynchronously.
Show compatible installed and downloadable worlds and entities in the same
picker. A network failure leaves local content visible. A user can install
an offline bundle by extracting it into a configured local directory.
[Fuel configuration](https://gazebosim.org/api/fuel_tools/10/configuration.html),
[Fuel client cache](https://gazebosim.org/api/fuel_tools/10/classgz_1_1fuel__tools_1_1FuelClient.html).

### Compatibility and provenance

| Data | Generated by | Checked by |
| --- | --- | --- |
| Release version and Modelica `uses(Rumoca(version=...))` declaration | Monorepo release build from a tagged commit | Source assembler and Modelica package loader |
| Runtime compatibility ID | Build from the compatible core commit and runtime contract | The same catalog filter for installed and online offers |
| Resolved model, platform, interface, and compiled source identity | Build of a world and entity composition for each target | The launcher before opening the runtime |
| Asset identities and content hashes | Asset publishing build | The local cache before an installed product becomes visible |

The build supplies version information once. A released pack can be authored
against the checkout's core in the monorepo. CI builds the core, pack, and
catalog metadata together before selecting them for release. A newer app can
advertise additional supported runtime IDs when it has verified them. The
first implementation may require an exact match. Meshes, textures, and
audio can be reused whenever their content and format match, even across
compatible product releases.

Cache an installed product by its origin, ID, revision, and target.
Selecting a world and entity resolves its runtime and dependencies, then
fetches only missing files for the selected product. Verify them in a
temporary directory before making the install visible. Tile and LOD requests
can continue to fetch data as a user moves. For offline use, offer the complete
selected region so streaming can find those files in the local cache.

Verify discovery with an empty install, a local compatible pack, an online
compatible offer, mismatched local and online offers, and an unreachable
catalog. Start offline with an installed product. Confirm that partial
downloads leave an existing usable install available.
