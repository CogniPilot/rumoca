# Embedding in LunCo

As a LunCo lander pilot, I want to possess the lander, fly it with my existing controls and see its accepted motion in the scene. Releasing the controls should clear the same command ports. A second viewer should see the same motion without stepping the vehicle again.

This is an integration plan for [LunCoSim at 03b14912](https://github.com/LunCoSim/lunco-sim/tree/03b149124285f74730ca077383d7dcad4ffa7637). It follows the [Bevy host discussion](https://github.com/CogniPilot/rumoca/issues/1109) and [engine embedding contract](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md#3-engine-embedding). The adapter and its replay tests live in this repository. The proposed downstream wiring belongs in LunCo.

## Choose the boundary

| Component | Owner |
| --- | --- |
| Model equations, entity IDs, units, published observations and commands | The Modelica model |
| Worker sessions, command arbitration, physics schedule, scene hierarchy and world origin | LunCo |
| Accepted pose validation, session isolation, ECS mirror lifecycle and optional display transforms | `rumoca-adapter-bevy` |
| Standalone launcher, media, inputs and visualization | Rumoca Lab |

Keep the [existing Rumoca dependencies](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/Cargo.toml#L385-L399) including `rumoca-sim`. Upgrade them together to a revision containing `rumoca-adapter-bevy`. Use the same git URL and revision for the adapter. For two adjacent local checkouts, the workspace dependency is

```toml
rumoca-adapter-bevy = { path = "../rumoca/crates/rumoca-adapter-bevy", default-features = false }
```

Use `cargo tree -d` to verify that the consumer and adapter resolve one [Bevy ECS version](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/Cargo.toml#L275-L303). Test the adapter as part of each Bevy upgrade. The headless configuration exposes double-precision ECS data without a Lab dependency. The optional `app` feature schedules a plugin in `PreUpdate`. The `transform` and `camera` features are useful for a viewer that accepts Bevy's local Y-up coordinates. Keep LunCo's existing large-world origin, interpolation and USD hierarchy.

## Connect one accepted source

1. Start with a read-only mirror beside the production [lander controls scenario](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/assets/scenarios/tests/lander_controls.rhai). Retain the input writer, possession and release behavior, and Avian's authority over the existing rigid body. Omit any second simulation clock, controller or force application.
2. Inspect [accepted worker samples](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/crates/lunco-modelica-runtime/src/lib.rs#L208-L220) in [`SimulationCompletions`](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/crates/lunco-luncosim-simulation/src/lib.rs#L489-L530) after `ModelicaSet::HandleResponses`, and after `FmiCompletionSet` for FMI sources. Bind [named output slots](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/crates/lunco-modelica-runtime/src/observations.rs#L165-L182) once per layout. Rebind when the source or layout changes. A force-only model supplies no pose. For that body, sample Avian after its step or use a separate pose-producing fixture.
3. Assign a stable `SimulationSession.source` for each participant and a strictly increasing `epoch` for each new session. Map the worker's `session_id` to that epoch, retaining the association on pending work. Call `SimulationFrames::reset` on replacement and `retire` on removal. Late responses carry their original epoch. Preserve `output_time_s` in LunCo for interpolation.
4. Build one complete set of active rows per source and accepted `step_id`. Pass each through `EntityPose::from_enu_row` with position in east, north, up metres followed by quaternion `[w, x, y, z]`. Select live rows using the producer's capacity contract. A single entity may legitimately publish ID zero. Validate the entire snapshot before submitting it with `submit_for`. A failed binding leaves the previous frame intact. An empty accepted frame removes the source's mirrors.
5. Initialize `SimulationFrames` once in the Bevy world. Run `present_latest` at the chosen publication barrier and resolve mirrors by `EntityRegistry::entity(session, id)`. Keep application-owned entities outside the disposable mirror hierarchy. Only presentation snapshots may coalesce. Keep commands, contacts, co-simulation propagation, force application and room membership on the host's ordered path.

## Portable model route

FMI 3 Co-Simulation remains the portable contract. The [native sample](bevy-native-host.md) reads the Render arrays `id[n]`, `meshId[n]` and `pose[n,7]`. The inspected [LunCo importer](https://github.com/LunCoSim/lunco-sim/blob/03b149124285f74730ca077383d7dcad4ffa7637/crates/lunco-fmi/src/session.rs#L181-L199) admits unclocked scalar Float64 ports. For the first trial, map accepted Rust outputs or expose explicit scalar pose outputs. Add and test array support in the importer before passing a Render FMU directly. An ordinary Modelica model or third-party FMU needs a declared mapping for each published channel.

## Acceptance and rollback

Run the [worker replay and lifecycle tests](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-adapter-bevy/tests/snapshots.rs) with

```sh
cargo test --locked --manifest-path crates/rumoca-adapter-bevy/Cargo.toml --no-default-features
```

In LunCo, compare the same lander input trace with the mirror disabled and enabled. Require identical accepted times, command ports, forces and physical poses. Verify loss of possession, pause, reset during a pending step, entity removal and ID reuse by two sessions. Check observation rebinding after a model change. Measure overhead separately from simulation time. Until these checks pass in the full application, keep the mirror optional. Disabling it should only remove its entities and the publication system.
