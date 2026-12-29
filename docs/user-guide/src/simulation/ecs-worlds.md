# Entity-Component-System Worlds and Viewers

Use Rumoca's Modelica entity-component-system (ECS) library to assemble a world
from reusable models. The Modelica equations define how the world and its
entities evolve. A viewer can read the resulting poses, attach meshes and
cameras, and send commands back to the simulation.

## Compose a world in Modelica

| Concept | How it works in Rumoca |
| --- | --- |
| Entity | A model that extends `Rumoca.Simulation.Core.Entity` publishes a stable scenario ID and a `rendered` connector. Examples include a vehicle, a robot, or an object attached to a moving body. |
| Component | A named pair of Modelica connectors describes what data crosses a connection. `RenderedPort` publishes poses, `CommandedSlot` accepts commands, and the robotics package provides sensing and collision connectors. |
| System | A Modelica model consumes connected components and supplies equations or outputs. For example, an altimetry system samples the terrain at each connected sensor. `Rumoca.Simulation.Systems.Render` collects render data into arrays. |
| World | An enclosing model provides shared data and the field functions relevant to its environment. A scenario declares an `inner` world, and models can refer to it through `outer` when they need fields at a position and time. |

Find the reusable ECS systems together in `Rumoca.Simulation.Systems`.

| System | Connected components and output |
| --- | --- |
| `Render` | Collects `Core.RenderedSlot` poses, mesh IDs, and link poses for a viewer. |
| `Altimetry` | Uses `Robotics.SensedSlot` poses and the world's terrain field to report height above ground. |
| `Collision` | Computes pairwise sphere contacts for connected `Robotics.CollidableSlot` bodies. |

The authored worlds and spawnable entities are in `modelica/packs/RumPakStd/Worlds/` and
`modelica/packs/RumPakStd/Entities/`. Empty World is a flat test scene with still air.
The assembled library exposes these models as `RumPakStd.Worlds` and `RumPakStd.Entities`.
[Content layout and assembly](https://github.com/CogniPilot/rumoca/blob/main/modelica/packs/RumPakStd/README.md)

An authored world can also define a system for its own scene. Ocean's harbor
extends the library collision system with its own surface contacts. A world
or scenario connects those systems explicitly and declares the packages it
needs before compiling. Changing the connected systems changes the compiled
composition, so publish a runtime for each supported composition.

`Core.World` holds the data that field functions read. The
`Simulation.Robotics.EarthWorld` layer adds Earth-oriented interfaces such as
gravity, air, water, surface height, and terrain. A concrete world implements
the fields its systems need. City supplies road and sidewalk heights and
static obstacles. Ocean supplies wind and sea state, which the regatta system
samples at boats, marks, and the jetty.

Ocean uses `Rumoca.Marine.Harbor.BedGrid` for harbor soundings and
`RumPakStd.Worlds.Ocean.IslandSurface` for the island terrain and boulders.
The browser uses these samples and the same triangle diagonals for rendering,
charting, and contact diagnostics. The wave poses come from
`RumPakStd.Worlds.Ocean.ShoreBreaker`. After changing a surface, run
`cargo lab-codegen` to refresh the browser data and rebuild the affected FMUs
from the same library revision.

Modelica uses explicit `connect` equations to select which components a system
receives. The compiler knows the sizes of these connections when it builds a
scenario. A host can create or remove its own visual entities as poses arrive.
Changing the structure of a compiled Modelica scenario requires a new
composition or a model that reserves slots for objects that become active during
a run.

## Publish a scene

The Bevy sample connects two markers to one render system. One marker moves
according to the numerical input `drive`.

```modelica
{{#include ../../../../examples/bevy-world/BevyWorld.mo}}
```

In an Earth world, a pose row is `{east, north, up, qw, qx, qy, qz}`. Positions
are in metres. The scalar-first unit quaternion rotates the body's
forward-left-up axes into the east-north-up frame. `render.id[n]` identifies
each entity across frames. `render.meshId[n]` selects a visual asset, with
zero reserved for a placeholder. An articulated entity can also publish
`render.nLinks[n]` and `render.linkPose[n, maxLinks, 7]` so a viewer can draw
its links at their individual poses.
For a MultiBodyLie model, these poses come from its body frames. Visual meshes,
collision shapes, and inertia diagnostics can each attach to those frames.

The render system publishes this data for the viewer to consume. It can feed a
desktop window at display cadence while physics advances on its own time step.
A model that uses an image as a sensor also defines when the image is sampled
and when it becomes available to the controller.

## Use Modelica models in Bevy

The native Bevy sample loads an FMI 3 Co-Simulation FMU built for the host
platform. Bevy owns the application and its ECS schedule. At each
communication point, the adapter writes model inputs, advances the FMU, and
reads `id`, `meshId`, and `pose` in one batched call. It converts the ENU
poses into Bevy's Y-up frame and updates the Bevy entity associated with each
stable Modelica ID. A Bevy system can then use the transforms for meshes,
cameras, or other presentation tasks.

The sample's generic FMI adapter reads the root pose table. Reuse it for another
compatible FMU by exposing a `Rumoca.Simulation.Systems.Render` instance, supplying distinct
entity IDs, and mapping Bevy controls to the model's documented inputs and
units. The AgiBot City example takes a separate integration path for the
articulated rig. It reads link poses from the native walking runner and loads
the model's camera and action definitions. The Bevy interface test also mounts
its audio descriptors as components.

For the Linux example and FMU build instructions, see the
[Bevy Native Host](https://cognipilot.github.io/rumoca/dev-guide/runtime/bevy-native-host.html)
chapter. After building the sample FMU, run it from the repository root.

```bash
cargo run --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features native-fmi --bin rumoca-lab-bevy-world -- \
  path/to/BevyWorld-native.fmu drive 1.25
```

At 0.2 simulated seconds, the moving marker reaches `(0.25, 2, -1)` in Bevy
coordinates. The fixed marker stays at `(3, 2, -1)`.

## Author shared visuals

Define instruments and panels in `Rumoca.GUI` or the entity’s flight deck.
Put material and camera calculations in `Rumoca.Rendering` or the owning
pack. For example, `Rumoca.Rendering.CruiserFinish` computes glass and
deck colors, and `RumPakStd.Entities.AgibotA3Ultra.Visor` computes the
robot’s display in head coordinates. The graphics adapters supply the
mesh attributes, textures and camera frame.

Run `cargo lab-codegen` after editing the models. The generator creates
the browser modules and GPU programs locally. Run `cargo lab-codegen --check`
to validate the projections, detect embedded renderer code in Modelica,
and check for build outputs in Git. Run
`node packages/lab/check-viewer-provenance.mjs` to verify the imported viewer
sources and reject inline shader programs in browser adapters.

## Choose a renderer

| Renderer | What it does today |
| --- | --- |
| Three.js | Draws the interactive browser scenes in Rumoca Lab. The viewer resolves scene assets and applies the published poses to meshes. Camera controls, audio playback, and browser input live in the host. |
| Bevy | Draws a native desktop scene. The FMI sample shows the root poses as markers, and the AgiBot City sample binds an articulated rig to the walking runner. |
| Modelica (WebGPU) | Uses a Rumoca-generated fragment shader to shade live meshes. Ocean uses it for AgiBot, the boardwalk, and island meshes. The preview also uses the host to load assets and draw Ocean water, sky, and other effects. |

When the preview includes the generated shader, choose **Modelica (WebGPU
preview)** under **Settings → Graphics & performance** in Ocean, or choose
**Modelica (WebGPU)** in City's controls. The browser needs a WebGPU adapter.
Ocean also requires the compiled environment shader. Ocean's Modelica
renderer draws above and below the surface using the live incident wave field
and one depth buffer for water and scene geometry. Underwater it shades the
underside of the water, attenuates light across the water column, and lights
geometry with the Piccard's survey lamps. The full Three.js optical effects
and sensor passes are still separate.

Select a renderer without reloading the world or resetting the camera.
Previews with the Bevy WebAssembly bundle also offer **Bevy** in the **HUD**
selector. It draws the vehicle status and handles pause, camera, and respawn
actions through the same host as the browser HUD. The map and settings
remain shared browser panels. The HUD and renderer can be selected
independently.

### Preview render methods

The Lab session loads the Three.js library and its WebGL materials when you
select Three.js. Modelica raster, Modelica ray tracing and Bevy can start
without either download. Camera controls, lighting inputs and the simulation
frame stay shared when you change the renderer.

The Ocean preview exposes **Rendering method** when **Modelica (WebGPU)**
is selected and the preview server has a compiled ray shader. **Rasterization**
is the default. The ray-tracing preview uses the visible scene triangles for
primary visibility, layered transparency, sun shadows, and one water reflection ray.
It uses a bounded triangle snapshot and simplified optical materials. Both WebGPU
methods use the same Modelica ocean reflection weights. The WebGPU canvas
records the simulation time used to render its completed frame. Changing the
method keeps the current world and camera. High traces at the native viewport
resolution. Medium and Low trace at 70% and 45% of that size on each axis.

Compile `Rumoca.Rendering.RayTriangle` with the callable WGSL target and give
the generated file to `serve-ocean-preview.mjs --modelica-ray-shader`.
The generated ray shader includes the solar refraction and focusing equations
from `Rumoca.Rendering.RayCaustics`.
For the Empty World and Defender preview, compile
`Rumoca.Rendering.ViewportVertex` with the same target and pass
`--modelica-vertex-shader`. Selecting Modelica there loads the real Defender
asset and renders the ECS poses without loading Three.js. Changing the
renderer on that preview reloads the page.

### Run a renderer independently

`Rumoca.Rendering.Software.Frame` renders an articulated body and a ground
plane from a committed ECS frame. Export a standalone FMI 3 source FMU from
the repository root with

```bash
src=modelica/Rumoca/Rendering/Software.mo
rumoca compile "$src" --source-root "$src" \
  --model Rumoca.Rendering.Software.Frame --target fmi3 --output target/frame
```

Set the `linkPose`, `radius`, `color` and `planeHeight` inputs together.
Each link pose contains east, north and up in meters followed by the
scalar-first quaternion. A zero radius hides a link. For Co-Simulation,
advance once per frame and read `rgb[height,width,3]` in linear light.
The default image is 40 × 30 pixels with seven links. The
`Rumoca.Rendering.Examples.Frame` scene feeds the same image function
directly from the Render system.

For the interactive Lab renderer, build the WebGPU shaders independently with

```bash
cargo lab-codegen --renderer-only --output target/renderer
```

The WGSL files are in `target/renderer/packages/lab/generated/shaders/`.
This build skips the Three.js stages, browser scripts, audio and asset
generation. Lab still binds the camera, mesh and texture buffers and submits
the GPU passes. The software FMU covers the reference scene only.

The offline `Rumoca.Rendering.Examples.PathFrame` model publishes a linear RGB
array and lets callers choose the sample count and bounce limit. Its sphere
scene demonstrates diffuse path transport. `TextureSample` exposes the
fixed-mip bilinear sampler and its adjoints, and `SilhouetteSample` exposes a
smooth coverage model for fitting an ellipsoid from orthographic masks.
`Examples.OccludingPanel` publishes box-filtered RGB and its derivative as a
straight foreground boundary moves across the image.

Edit a material in `modelica/Rumoca/Rendering` and run `cargo lab-codegen`.
For example, changing `ReflectedSurface.mo` updates sky reflections in the
WebGPU raster and ray passes and the native Bevy raster pass. Rumoca lowers
the equations to Solve IR. The `wgsl-function` and `material-plan` targets in
`crates/rumoca-lab-codegen/targets` emit the checked assignments as WGSL
functions. The rendering templates bind those functions to vertex inputs,
buffers, texture samples and draw entry points. Three.js uses its own WebGL
bindings in `crates/rumoca-adapter-threejs/templates`.

Pass `packages/lab/generated/shaders/surface.wgsl`
and `packages/lab/generated/shaders/OceanView.wgsl` to the preview server
with `--modelica-shader` and `--modelica-ocean-shader`, respectively.
Both rendering methods use `Rumoca.Rendering.OceanSky` for the sun disk and
clear sky and `Rumoca.Rendering.OceanReflection` for reflection weights.

The library also includes small image formation examples in
`Rumoca.Rendering`. These use primitive geometry and Modelica equations to
compute pixel values for simulated cameras and differentiable computer
vision. Interactive rendering currently produces images with no image
derivative interface. Modelica computes material shading and optical
radiance. The graphics host still handles raster coverage, depth tests,
texture lookups, and scene transforms.

For heterogeneous differentiation, the compiler can generate an image
function, a Jacobian-vector product for forward-mode AD, and a
vector-Jacobian product for reverse-mode AD before deployment. The CPU sends
joint poses to the GPU and sends pose tangents with them during a
forward-mode pass. In reverse mode, the GPU consumes pixel-loss gradients
and reduces their contributions to pose adjoints. The CPU can then propagate
those adjoints through the articulated dynamics. Silhouettes and changes in
occlusion require an explicit differentiable visibility model. This matters
when changing a joint angle moves an arm across pixel boundaries. Verify
those derivatives on small scenes with finite differences and a
forward/reverse dot-product test before connecting a full trajectory.

The AgiBot viewers share model-owned camera mounts and keyboard actions. An
orbit view follows a body anchor, while a first-person view follows the
camera's mount. This lets each host apply its own display and input loop to
the same model definitions.
