# City

The scene contains a 126-metre avenue, a 90-metre cross street, and four blocks with continuous street-facing frontage. The four-lane road and junction tiles share the same curb and sidewalk cross-section. `Layout.mo` sets the road extents. The Modelica world models dry road elevations and a configurable ambient wind with gusts. The origin is the center of the intersection. The mapping from Modelica ENU to glTF is east, up, negative north.

[Open the GLB](Visualization/City.glb) · [Scene manifest](Visualization/manifest.json)

## Credits

The asphalt, curbs, road markings, buildings, room images, tree guards, and street hardware use the free Standard edition of Quaternius Downtown City MegaKit. The street trees and shrubs use the free Standard edition of Stylized Nature MegaKit. Both packs are CC0. Rumoca supplies the layout, signals, signs, streetlights, paving, fire escape, and browser shading. The assembler removes the City vertex wear masks used by the pack's engine shaders and packages the textures as WebP. [Downtown City MegaKit](https://quaternius.com/packs/downtowncitymegakit.html) · [Stylized Nature MegaKit](https://quaternius.com/packs/stylizednaturemegakit.html) · [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/)

Character Studio's City view applies parallax to the pack's window images. A shader traces from the pane to the virtual walls, ceiling, floor, or back of the room and samples the image at that depth. The window material varies the room brightness and reflects more sky at grazing angles. The tree shader bends the upper trunks and foliage while keeping the roots planted. [Interior Mapping paper](https://www.proun-game.com/Oogst3D/CODING/InteriorMapping/InteriorMapping.pdf)

[Fixtures.mo](../Fixtures.mo) defines the signal masts, streetlights, signs and fire escape. The glTF adapters assemble the street hardware in
[`street-fixtures.mjs`](../../../../../../packages/lab/authoring/Worlds/City/street-fixtures.mjs). The City GLB includes warm, downward-facing street
lamps using glTF punctual lights. City keeps them off during the day.
Coastal Drive enables them at dusk through its world manifest. Each world
instantiates `RumPakStd.Systems.TrafficLights` for the central junction and
publishes the live signal aspects to its viewer. [glTF punctual lights](https://raw.githubusercontent.com/KhronosGroup/glTF/main/extensions/2.0/Khronos/KHR_lights_punctual/README.md)
[NYC DOT street lighting drawings](https://www.nyc.gov/html/dot/downloads/pdf/nycdot-street-lighting-standard-drawings.pdf)

## Rebuild the scene

Run these commands from the repository root with Node.js 22 or newer and DejaVu Sans available through Fontconfig. The assembler runs `rumoca-lab-codegen --authoring-only` to compile the Modelica dimensions and fixtures. It uses Cargo when the executable is absent from `PATH`. Set `standard` and `nature` to the extracted City and Nature Standard archives.

```sh
tools_dir=$(mktemp -d)
city_resources=modelica/packs/RumPakStd/Worlds/City/Resources
npm install --prefix "$tools_dir" @gltf-transform/core@4.5.1 @gltf-transform/extensions@4.5.1 \
  @gltf-transform/functions@4.5.1 sharp@0.35.6 three@0.160.1
NODE_PATH="$tools_dir/node_modules" node packages/lab/authoring/Worlds/City/assemble.mjs \
  "$standard/Exports/glTF (Godot)" "$city_resources/Visualization/City.glb" \
  --nature "$nature/glTF"
```

| Archive | SHA-256 |
| --- | --- |
| Downtown City MegaKit Standard | `5b1a945576d54cdbb4ccc9c3d52711e6d530da74c74c586407ecc28b165335da` |
| Stylized Nature MegaKit Standard | `298f6732b872e4cf7b30e6e7abf9641c7f6dc6b326df37ac089533ed7e3d58c9` |

Pass `--source "$source/Exports/glTF (Godot)"` to use the Downtown City MegaKit Source edition's storefronts, façades, and fire escape in a local rebuild.

| Optional archive | SHA-256 |
| --- | --- |
| Downtown City MegaKit Source | `dd2918cf57b214a224a14ef14aefd2a551e1df60dc84504eacfd92b19edb0504` |

To regenerate the default signal timeline, set `msl` to a Modelica Standard Library directory and use Python 3.11 or newer. The trace builder checks two complete cycles before writing the phase table.

```sh
rumoca sim modelica/packs/RumPakStd/Systems/TrafficLights.mo --model RumPakStd.Systems.TrafficLights \
  --source-root modelica/packs --source-root modelica --source-root "$msl" \
  --t-end 120 --dt 0.25 -o "$tools_dir/signal-cycle.csv"
python3 infra/modelica_models/tools/build_signal_cycle.py "$tools_dir/signal-cycle.csv" \
  "$city_resources/Visualization/signal-cycle.json"
```
## City wind study

`export-wind-surface.py` reads the actual building triangles from `Visualization/City.glb`. It samples the roof profile at one-metre spacing and closes each footprint to the ground, including small diagonal gaps between sampled columns. This produces a watertight exterior surface for the mesher while preserving the street layout and roof heights. Trees, traffic fixtures, and façade openings are outside the resolution of this case.

From an empty study directory, set `city_resources` to the absolute path of this directory. Create the input surface with Blender, then simulate `RumPakStd.Worlds.City.WindStudy` with the Rumoca, RumPakStd, and Modelica libraries loaded in OpenModelica.

```sh
mkdir -p cityWind
blender --background --python-exit-code 1 \
  --python "$city_resources/export-wind-surface.py" -- \
  "$city_resources/Visualization/City.glb" "$PWD/cityWind/buildings.stl"
```

The study calls `Rumoca.Meshing.buildSTL` and the finite-volume pressure projection, then writes an OpenFOAM `constant/polyMesh` and cell-centred `velocity.csv` under `cityWind`. The output is the initial pressure-balanced velocity at the prescribed inlet. It uses a nominal 6 × 6 × 3 m cell size and a flat ground boundary.
