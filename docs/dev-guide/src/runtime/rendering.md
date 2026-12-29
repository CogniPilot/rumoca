# Rendering and differentiable vision

Rumoca's renderer should turn the same model and world into interactive views, calibrated sensor buffers, and image derivatives for estimation or training. `Rumoca.Rendering` contains image formation models. `Simulation.Core.RenderedPort` transports entity identity, asset references, and ENU body poses. `MultiBodyLie` supplies the body frames, visual attachments, collision geometry, and spatial inertia. The Three.js adapter lives in `packages/lab/viewer/threejs_renderer`. A different renderer should consume the same scene without inspecting the model's name or its world.

## Rendering in the ECS

`Simulation.Core.Systems.Render` collects the entities exposing `RenderedPort`. Each simulation snapshot supplies their entity and asset IDs, root transforms, and ordered link transforms. The renderer consumes that snapshot and owns GPU resources, visibility, and image outputs. A desktop view can interpolate between snapshots for smooth motion. A simulated robot camera can sample an identified simulation instant and deliver the same observation to a controller or a learning algorithm. Keep the snapshot immutable while any of its views are drawing.

The backend exposes its available outputs and formats explicitly. Scene snapshots can serve multiple cameras or batched environments. Share immutable geometry and textures across them, and keep display presentation and diagnostic overlays outside the sensor images used for learning.

An entity can also publish views and command descriptors. A view references a body and an attachment in that body's coordinates. An orbit view supplies a point to orbit, and a mounted view supplies a pose and field of view. The viewport applies these definitions to the same body transforms used for rendering. Simulation cameras can reuse a mount with their own intrinsics and sampling clock.

The input system maps keyboards, gamepads, or on-screen controls to command intents on the selected entity. The entity defines the available commands and their semantics. Where numerical setpoints enter a Modelica model, the bridge targets its `CommandedSlot` and preserves its units, bounds, and update rate. An action such as starting a walking motion uses the same intent whether triggered by a key or a controller. The AgiBot scene uses this contract for its orbit, stereo camera mount, and walking commands.

## Lessons from rendering systems

| Workload | Evidence | Implication for Rumoca |
| --- | --- | --- |
| Interactive triangle rendering | WebGPU exposes programmable vertex and fragment stages, hardware depth and blending, and compute dispatch. Differentiable rasterization has also achieved high throughput by retaining hardware rasterization and composing it with interpolation, texture sampling, and antialiasing. | Generate the Modelica shading and camera code. Use the GPU's graphics pipeline for conventional visibility. Represent triangle IDs, depth, and interpolation information as explicit intermediate buffers when a later pass needs them. [WebGPU](https://www.w3.org/TR/webgpu/), [WGSL](https://www.w3.org/TR/WGSL/), [Laine et al. 2020](https://arxiv.org/abs/2011.03277) |
| Shader compilation and derivatives | Slang.D integrates differentiation into shader compilation. Dr.Jit specializes primal and derivative operations, tracks their dependencies, and removes work that cannot affect requested outputs. | Lower typed Modelica kernels to the same compiler representation as other executable equations. Select forward products or reverse products for requested inputs. Reuse layout and algebraic optimization passes and preserve the opportunity to prune unused channels before printing shader code. [Bangaru et al. 2023](https://research.nvidia.com/labs/rtr/publication/bangaru2023slangd/), [Jakob et al. 2022](https://rgl.epfl.ch/publications/Jakob2022DrJit) |
| Occlusion and silhouettes | Hard visibility changes which surface contributes to a pixel. Ordinary differentiation of samples along fixed rays can miss how much image area changed. Differentiable rasterization and Monte Carlo edge sampling handle that effect with different estimators. | Give visibility a named derivative contract. Validate filtered raster coverage for camera and pose fitting. When the workload needs accurate gradients through shadows, interreflection, or other secondary visibility, evaluate boundary sampling or the relevant light-transport estimator. [Laine et al. 2020](https://arxiv.org/abs/2011.03277), [Li et al. 2018](https://cseweb.ucsd.edu/~tzli/diffrt/) |
| Photometric sensors and light transport | Wavefront path tracing reduces the divergence and register pressure that can occur when a single kernel handles heterogeneous rays and materials. Path replay backpropagation reduces the memory needed to differentiate light paths. Reservoir resampling can improve equal-time direct-lighting quality in scenes with many lights. | Keep an explicit pass and buffer interface so the path tracer can use ray queues, acceleration structures, and replay. Introduce sampling methods against an equal-time image-quality or gradient-quality benchmark. [Laine et al. 2013](https://research.nvidia.com/publication/2013-07_megakernels-considered-harmful-wavefront-path-tracing-gpus), [Pharr et al.](https://pbr-book.org/4ed/Wavefront_Rendering_on_GPUs/Mapping_Path_Tracing_to_the_GPU), [Vicini et al. 2021](https://rgl.epfl.ch/publications/Vicini2021PathReplay), [Bitterli et al. 2020](https://research.nvidia.com/publication/2020-07_spatiotemporal-reservoir-resampling-real-time-ray-tracing-dynamic-direct) |

## Scene and sensor contract

- Publish immutable geometry, material, light, and sensor descriptors by stable ID. A frame publishes a timestamp, active entities, and transforms. Instances reference shared geometry through their body-local attachment transforms. Collision, visual, and inertia views use those same frames. Define coordinate frames, units, quaternion order, and asset color spaces at the interface.
- Give a camera an explicit pose, projection, intrinsics, and acquisition timestamp. Define each requested channel. Linear radiance or color, metric depth, normals, and discrete object IDs have different encodings and different derivative semantics. Display exposure and tone mapping belong in a presentation pass. A robot's observation can read its declared sensor buffer directly.
- Represent mathematical kernels in Modelica. Let the compiler specialize fixed axes, resource layouts, which channels are live, and which values receive derivatives. Use stateless shader invocations indexed by vertex, pixel, tile, or ray. The target provides resource bindings, graphics-stage entry points, workgroup sizes, and transitions. Phase codegen builds the executable layout from Solve IR and the target settings, and the shader templates print that layout.
- Keep mesh, instance, material, and camera buffers resident across frames. Update dynamic transforms by snapshot. Parallel pixel, vertex, tile, or ray indices select work from those buffers. Keep observations and their losses on the device when their consumers can run there. Keep the CPU reference available for deterministic checks.

## Placement across devices

Start with an explicit deployment choice for the camera and its image consumers. The compiler flattens and lowers the integrated Modelica model through the existing DAE and Solve IR stages. Build partitions from the dependencies and execution semantics the compiler has verified there. Keep jointly solved equations and event transactions together unless a transformation proves an equivalent schedule. A sampled camera with a complete scene input can form a separate executable partition.

Use a deployment configuration to assign partitions to hardware and name each partition's target settings. A checked deployment description records the produced and consumed values, shapes, units, precision, clocks, initialization, and ownership of each buffer. It also records the transfers and ordering needed to preserve the model's semantics. Phase codegen uses each partition's Solve IR and target settings to prepare an executable layout for its templates. The runtime allocates resources, transfers values, waits on dependencies, and launches the compiled work.

For an interactive view, publish a completed scene snapshot and let the GPU render it asynchronously. A feedback controller that reads a camera must receive the image from the sample its model specifies. Represent any delay in that model. A learner that consumes images on the same GPU can use the output buffer directly. Where derivatives are requested, the reverse computation follows the same cross-device dependencies and must retain the forward values it needs.

Profile whole executions with the placement held fixed. Record execution and transfer times, buffer memory, launch overhead, overlap, and latency on the critical path. After the scheduler has a measurable cost model, search within placements permitted by the compiler's dependency and device-capability checks. Keep measured throughput and any required conservative deadline bounds as distinct objectives.

## Current implementation

The first Modelica proof draws primitives from the ECS poses and produces an RGB buffer. The CPU frame exposes pixels as simulation outputs, which limits the useful frame size. The GPU pixel model is stateless. The existing WGSL value-function backend renders its checked Solve assignment schedule as a callable shader function. An image dispatch uses the reported input and output slots to pass scene values and pixel indices and write the result. The same dispatch pattern works at different resolutions with the same shader. Production rasterization, GPU-resident sensor buffers, and visibility derivatives each require their own implementation and verification.

## Binary glTF scene ingestion

`Rumoca.IO.GLB` reads glTF 2.0 scenes, node transforms, meshes, materials, skin joints and inverse bind matrices. Modelica uses one-based references and zero for an absent reference. Lab projects the Modelica field paths, reference targets, defaults and accessor layouts at build time. Its native and WebAssembly `SceneAsset` interfaces preserve the zero-based glTF indices. They decode strided and normalized accessors on demand. Image references stay as URIs or encoded bytes for the host codec.

### Read benchmark

The comparison uses the Rust `gltf` crate 1.4.1 with validation and support for custom attributes such as the actor's `_ANCHOR`. From `crates/rumoca-lab`, run

```sh
cargo test --lib --release --locked --no-default-features --features scene,chart-tools \
  scene::assets::benchmark -- --include-ignored --nocapture --test-threads 1
```

Each reader starts with the same in-memory GLB bytes, parses and validates metadata, retains an owned binary payload and materializes positions, normals, UV set zero, color set zero and triangle indices where present. The test first compares scene counts and all decoded values. Colors allow one `f32` epsilon for integer normalization. File I/O, texture decoding, scene instantiation and drawing are outside the timed region.

The following run used Rust 1.100.0 in release mode on a Ryzen 9 5950X. Each entry is the median time per read across nine batches, alternating which reader runs first. The inputs are the original files under `modelica/packs/RumPakStd` and the Indianapolis tile under `modelica/packs/RumPakCities`. The benchmark source lists the exact paths.

| Input | Vertices | Reads per batch | Lab (ms) | gltf (ms) |
| --- | ---: | ---: | ---: | ---: |
| hobie-rigged.glb | 80,064 | 2 | 3.536 | 4.216 |
| Momentum/Person.glb | 27,061 | 2 | 3.500 | 3.378 |
| indy--1--1-far.glb | 3,188 | 32 | 0.402 | 0.264 |
| Humpback.glb, normalized 8-bit colors | 4,123 | 27 | 0.253 | 0.299 |
| PilothouseSloop.glb, normalized 16-bit colors | 2,488 | 11 | 0.545 | 0.343 |
