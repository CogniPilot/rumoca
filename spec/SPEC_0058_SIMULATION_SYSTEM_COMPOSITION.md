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

### 4. Current source and first increment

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
- [Modelica 3.6 connectors and connections](https://specification.modelica.org/maint/3.6/connectors-and-connections.html)
- [Modelica 3.6 synchronous language elements](https://specification.modelica.org/maint/3.6/synchronous-language-elements.html)
- [FMI 3.0.2](https://fmi-standard.org/docs/3.0.2/)
- [SSP 2.0.1](https://ssp-standard.org/docs/2.0.1/)
- [SPEC_0038 unified FMI execution](SPEC_0038_UNIFIED_FMI_EXECUTION.md)
- [SPEC_0046 scheduled discrete ownership](SPEC_0046_SCHEDULED_DISCRETE_OWNERSHIP.md)
