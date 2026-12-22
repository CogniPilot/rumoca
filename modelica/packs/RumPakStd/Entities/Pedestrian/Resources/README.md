# Kinematic people

Use `Walker` for a character driven by east and north velocity. The world supplies terrain or floor height. Each tick sweeps the character footprint against obstacles and nearby actors. Distance travelled advances the gait. Use `Rider` for a passenger. Connect the parent's rendered port to `mount` and set a seat offset in the hull frame. A sailing crew member can blend from sitting to hiking out by varying `hike` from zero to one.

```modelica
RumPakStd.Entities.Pedestrian.Walker keeper(appearance(seed=88, outfit=2, heightCm=178));
RumPakStd.Entities.Pedestrian.Rider passenger(appearance(seed=88, outfit=2, heightCm=178));
```

`Appearance` controls body proportions, height, skin and eye colours, hairstyle, wardrobe and garment ease. It also accepts the MHR arrays `identity[45]` and `expression[72]`. Zero for a categorical choice selects a variation from the seed. Walkers and riders share the same appearance definition. `Momentum.SurfaceSample` evaluates the shape basis and garment fit in metres. `Momentum.jointAngles` supplies the procedural standing, walking, riding and hiking poses. The example uses the LOD4 skin and a four-weight skeleton. Hair follows the head.

## Assets in Modelica

`Resources/Momentum/body.npz` contains the original NumPy arrays for the neutral mesh, triangle indices, joint hierarchy, bind transforms and skinning. `shape_vectors.npy` retains the upstream channel order and centimetre units. Read a member with `Rumoca.Parsing.ZIP.readMember` and decode it with `Rumoca.Parsing.NumPy`. For the neutral mesh in metres use `RumPakStd.Entities.Pedestrian.Momentum.restPositions()`.

The dressed mesh, hair and textures are in `Resources/Visualization/Momentum/Person.glb`. The stage command adds the shape basis in vertex-major order for the browser. The raw resources are shared across characters. `RumPakStd.Tests.ActorAssetTests` compares every rest vertex with the GLB and checks the weights. The original rigid-link figure remains available to link-based viewers. [Asset sources, licenses and rebuild inputs](Momentum/NOTICE.md)

## Try the City example

Compile `RumPakStd.Worlds.City.PedestrianWalk` and `RumPakStd.Entities.Pedestrian.Momentum.SurfaceSample` with the `fmi-ls-wasm` target. Transpile each FMU with `packages/sim/build-runtime.mjs`. From the repository root run `node packages/sim/stage-actor-preview.mjs PEDESTRIAN_RUNTIME OUTPUT_DIRECTORY SURFACE_RUNTIME`, serve the output over HTTP and open `pedestrian.html`.

Open `pedestrian.html?create=1` to start directly in the creator, or choose **Spawn actor** to configure a character, preview poses or copy the Modelica declaration. W/S walks forward and backward, A/D turns and Q/E sidesteps. Drag to look around. V switches to first person. Other library examples include `Worlds.Ocean.Scenarios.KeeperWalk`, `HobieCrew` and `SeaRayPassenger`. Boat seat offsets are approximate.
